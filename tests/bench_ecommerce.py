#!/usr/bin/env python3
"""Scaled multi-table SaaS e-commerce benchmark: arterial-sql vs PostgreSQL 17 (pgwire).

Reuses the 9-table normalized schema from tests/suites/pg/ecommerce_schema.sql
and compares arterial-sql (resolved via ARTERIAL_BIN or PATH, speaking pgwire v3
with ASQL_DIALECT=pg) against an ephemeral local PostgreSQL instance over TCP
loopback pgwire with fsync=on and synchronous_commit=on.

Pass --with-sqlite to also include tuned embedded Python sqlite3:
  PRAGMA journal_mode=WAL;
  PRAGMA synchronous=NORMAL;
  PRAGMA mmap_size=268435456;
  PRAGMA cache_size=-65536;
  PRAGMA foreign_keys=ON;

Workloads:
  1. revenue_rollup             - 4-table JOIN (tenants, orders, order_items, products) GROUP BY + HAVING
  2. customer_ltv_ranking       - WITH CTE + RANK() OVER + SUM() OVER
  3. cohort_funnel              - CASE WHEN + FILTER (WHERE ...) + COALESCE
  4. unpaid_invoice_reconcile   - LEFT JOIN + GROUP BY + HAVING + EXISTS
  5. double_entry_ledger_check  - GROUP BY tenant_id, SUM(delta) balance check
  6. top_products_per_tenant    - Correlated top-N products per tenant
  7. order_fulfillment_tx       - BEGIN + INSERT order + INSERT order_items + UPDATE stock + COMMIT
  8. point_lookup_tenant_status - Composite indexed lookup (orders by tenant_id, status)
"""
from __future__ import annotations

import argparse
import json
import os
import pathlib
import random
import shutil
import sqlite3
import subprocess
import sys
import tempfile
import time
from decimal import Decimal, ROUND_HALF_UP
from typing import Any, Callable

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
SCHEMA_PATH = REPO_ROOT / "tests" / "suites" / "pg" / "ecommerce_schema.sql"

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402

SEED = 20261231
BATCH_SIZE = 50
TX_BASE_ID = 1_000_000
PG_CONNECT_TIMEOUT_S = 60.0
PG_START_RETRY_TIMEOUT_S = 30.0
PG_START_RETRY_INTERVAL_S = 0.1
PG_STOP_TIMEOUT_S = 15.0

TABLE_NAMES: tuple[str, ...] = (
    "tenants",
    "users",
    "products",
    "orders",
    "order_items",
    "invoices",
    "payments",
    "ledger_entries",
    "audit_events",
)

SQLITE_TUNING_PRAGMAS: tuple[str, ...] = (
    "PRAGMA journal_mode=WAL",
    "PRAGMA synchronous=NORMAL",
    "PRAGMA mmap_size=268435456",
    "PRAGMA cache_size=-65536",
    "PRAGMA foreign_keys=ON",
)

ORDER_STATUSES: tuple[str, ...] = ("pending", "paid", "fulfilled", "cancelled", "refunded")
WORKLOAD_ORDER: tuple[str, ...] = (
    "revenue_rollup",
    "customer_ltv_ranking",
    "cohort_funnel",
    "unpaid_invoice_reconcile",
    "double_entry_ledger_check",
    "top_products_per_tenant",
    "order_fulfillment_tx",
    "point_lookup_tenant_status",
)

SQL_REVENUE_ROLLUP = (
    "SELECT t.slug, p.category, COUNT(DISTINCT o.id) AS order_cnt, "
    "SUM(oi.quantity) AS units_sold, "
    "SUM(oi.line_total) AS gross_item_revenue "
    "FROM tenants t "
    "INNER JOIN orders o ON o.tenant_id = t.id "
    "INNER JOIN order_items oi ON oi.order_id = o.id "
    "INNER JOIN products p ON p.id = oi.product_id "
    "WHERE o.status IN ('paid', 'fulfilled') "
    "GROUP BY t.slug, p.category "
    "HAVING COUNT(DISTINCT o.id) >= 3 "
    "ORDER BY gross_item_revenue DESC, t.slug, p.category "
    "LIMIT 50"
)

SQL_CUSTOMER_LTV_RANKING = (
    "WITH user_spend AS ("
    "  SELECT o.tenant_id, o.user_id, u.email, COUNT(*) AS order_cnt, "
    "  SUM(o.total_amount) AS spend "
    "  FROM orders o "
    "  INNER JOIN users u ON u.id = o.user_id "
    "  WHERE o.status IN ('paid', 'fulfilled') "
    "  GROUP BY o.tenant_id, o.user_id, u.email"
    ") "
    "SELECT tenant_id, email, order_cnt, spend, "
    "RANK() OVER (PARTITION BY tenant_id ORDER BY spend DESC, user_id ASC) AS spend_rank, "
    "SUM(spend) OVER (PARTITION BY tenant_id) AS tenant_paid_total "
    "FROM user_spend "
    "ORDER BY tenant_id, spend_rank, email "
    "LIMIT 50"
)

SQL_COHORT_FUNNEL = (
    "SELECT t.plan, "
    "COUNT(*) AS total_orders, "
    "COUNT(*) FILTER (WHERE o.status = 'pending') AS pending_cnt, "
    "COUNT(*) FILTER (WHERE o.status IN ('paid', 'fulfilled')) AS converted_cnt, "
    "COUNT(*) FILTER (WHERE o.status = 'cancelled') AS cancelled_cnt, "
    "SUM(CASE WHEN o.notes IS NULL THEN 0 ELSE 1 END) AS noted_cnt, "
    "COALESCE(SUM(CASE WHEN o.status = 'refunded' THEN o.total_amount ELSE 0.00 END), 0.00) AS refunded_amt "
    "FROM orders o "
    "INNER JOIN tenants t ON t.id = o.tenant_id "
    "GROUP BY t.plan "
    "ORDER BY t.plan"
)

SQL_UNPAID_INVOICE_RECONCILE = (
    "SELECT i.invoice_number, i.status, i.amount_due, "
    "COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS paid_amount, "
    "i.amount_due - COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS balance "
    "FROM invoices i "
    "LEFT JOIN payments p ON p.invoice_id = i.id "
    "WHERE i.status IN ('open', 'partial') "
    "AND EXISTS (SELECT 1 FROM orders o WHERE o.id = i.order_id AND o.status <> 'cancelled') "
    "GROUP BY i.id, i.invoice_number, i.status, i.amount_due "
    "HAVING i.amount_due - COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) > 0 "
    "ORDER BY balance DESC, i.invoice_number "
    "LIMIT 50"
)

SQL_DOUBLE_ENTRY_LEDGER_CHECK = (
    "SELECT tenant_id, COUNT(*) AS entry_cnt, SUM(delta) AS net_balance "
    "FROM ledger_entries "
    "GROUP BY tenant_id "
    "ORDER BY tenant_id"
)

SQL_TOP_PRODUCTS_PER_TENANT = (
    "SELECT p.tenant_id, p.sku, p.category, p.unit_price "
    "FROM products p "
    "WHERE ("
    "  SELECT COUNT(*) FROM products p2 "
    "  WHERE p2.tenant_id = p.tenant_id AND p2.unit_price > p.unit_price"
    ") < 2 "
    "ORDER BY p.tenant_id, p.unit_price DESC, p.sku"
)

SQL_ROW_COUNTS = (
    " UNION ALL ".join(
        f"SELECT '{tbl}' AS tbl, COUNT(*) AS cnt FROM {tbl}" for tbl in TABLE_NAMES
    )
    + " ORDER BY tbl"
)


def _resolve_arterial_bin() -> str:
    env_bin = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL")
    if env_bin:
        resolved = shutil.which(env_bin) or env_bin
        if os.path.isfile(resolved) and os.access(resolved, os.X_OK):
            return os.path.realpath(resolved)
        raise FileNotFoundError(f"ARTERIAL_BIN is not executable: {env_bin}")
    found = shutil.which("arterial")
    if found:
        return os.path.realpath(found)
    raise FileNotFoundError(
        "Could not find 'arterial' binary; set ARTERIAL_BIN or add it to PATH."
    )


def _resolve_pg_bin(cli_pg_bin: str | None) -> str:
    candidate = cli_pg_bin or os.environ.get("PG_BIN")
    if candidate:
        pg_bin = os.path.realpath(candidate)
    else:
        found = shutil.which("postgres") or shutil.which("initdb")
        if not found:
            raise FileNotFoundError(
                "Could not find PostgreSQL binaries; pass --pg-bin, set PG_BIN, or add postgres/initdb to PATH."
            )
        pg_bin = os.path.dirname(os.path.realpath(found))
    for tool in ("initdb", "pg_ctl"):
        tool_path = os.path.join(pg_bin, tool)
        if not (os.path.isfile(tool_path) and os.access(tool_path, os.X_OK)):
            raise FileNotFoundError(f"Required PostgreSQL binary not executable: {tool_path}")
    return pg_bin


def _build_pg_env(cli_pg_lib: str | None) -> dict[str, str]:
    env = os.environ.copy()
    env["LC_ALL"] = "C"
    pg_lib = cli_pg_lib or os.environ.get("PG_LIB")
    if pg_lib:
        existing = env.get("LD_LIBRARY_PATH", "")
        env["LD_LIBRARY_PATH"] = f"{pg_lib}:{existing}" if existing else pg_lib
    return env


def _read_log_tail(path: str, max_bytes: int = 4096) -> str:
    try:
        with open(path, "rb") as fh:
            fh.seek(0, os.SEEK_END)
            size = fh.tell()
            fh.seek(max(0, size - max_bytes), os.SEEK_SET)
            return fh.read().decode("utf-8", errors="replace").strip()
    except OSError:
        return ""


def _connect_pg_with_retry(
    host: str,
    port: int,
    timeout: float = PG_CONNECT_TIMEOUT_S,
    retry_timeout: float = PG_START_RETRY_TIMEOUT_S,
) -> pg_oracle.PgWireClient:
    deadline = time.monotonic() + retry_timeout
    last_err: Exception | None = None
    while True:
        try:
            return pg_oracle.PgWireClient(
                host,
                port,
                user=pg_oracle.PG_DEFAULT_USER,
                database=pg_oracle.PG_DEFAULT_DB,
                timeout=timeout,
            )
        except RuntimeError as exc:
            msg = str(exc)
            if "57P03" not in msg and "database system is starting up" not in msg.lower():
                raise
            last_err = exc
        except OSError as exc:
            last_err = exc
        if time.monotonic() >= deadline:
            raise RuntimeError(
                f"Timed out waiting for PostgreSQL on {host}:{port} after {retry_timeout:.1f}s: {last_err}"
            ) from last_err
        time.sleep(PG_START_RETRY_INTERVAL_S)


def _probe_arterial_version(arterial_bin: str) -> str:
    try:
        proc = subprocess.run(
            [arterial_bin, "--version"],
            capture_output=True,
            text=True,
            timeout=5,
        )
        out = (proc.stdout or proc.stderr or "").strip().splitlines()
        if proc.returncode == 0 and out:
            return out[0]
    except (OSError, subprocess.SubprocessError):
        pass
    return "unknown"


def _percentile(samples: list[float], pct: float) -> float:
    if not samples:
        return 0.0
    s = sorted(samples)
    idx = (pct / 100.0) * (len(s) - 1)
    lo = int(idx)
    hi = min(lo + 1, len(s) - 1)
    frac = idx - lo
    return s[lo] * (1.0 - frac) + s[hi] * frac


def _summarize(latencies_ms: list[float], total_wall_s: float, row_count: int) -> dict[str, Any]:
    ops = len(latencies_ms)
    ops_per_sec = (ops / total_wall_s) if total_wall_s > 0 else 0.0
    return {
        "ops": ops,
        "wall_ms": round(total_wall_s * 1000.0, 3),
        "ops_per_sec": round(ops_per_sec, 1),
        "p50_ms": round(_percentile(latencies_ms, 50.0), 4),
        "p95_ms": round(_percentile(latencies_ms, 95.0), 4),
        "rows_returned": row_count,
    }


def _money(val: Decimal | float | int | str) -> Decimal:
    return Decimal(str(val)).quantize(Decimal("0.01"), rounding=ROUND_HALF_UP)


def _sql_str(val: str | None) -> str:
    if val is None:
        return "NULL"
    return "'" + val.replace("'", "''") + "'"


def _sql_bool(val: bool) -> str:
    return "TRUE" if val else "FALSE"


def _load_schema_statements() -> list[str]:
    text = SCHEMA_PATH.read_text(encoding="utf-8")
    lines = [ln for ln in text.splitlines() if not ln.strip().startswith("--")]
    cleaned = "\n".join(lines)
    stmts: list[str] = []
    for raw in cleaned.split(";"):
        stmt = " ".join(raw.split())
        if stmt:
            stmts.append(stmt)
    return stmts


def _batch_inserts(table: str, cols: tuple[str, ...], rows: list[str]) -> list[str]:
    col_list = ", ".join(cols)
    stmts: list[str] = []
    for i in range(0, len(rows), BATCH_SIZE):
        chunk = ", ".join(rows[i : i + BATCH_SIZE])
        stmts.append(f"INSERT INTO {table} ({col_list}) VALUES {chunk}")
    return stmts


def generate_seed_data(scale: int) -> tuple[list[str], dict[str, int], dict[str, int]]:
    """Deterministically generate scaled e-commerce seed SQL and table counts.

    At scale=10:
      50 tenants, 400 users, 300 products, 1,200 orders, ~3,000 order_items,
      900 invoices, ~800 payments, ~3,200 ledger_entries, 1,500 audit_events.
    """
    rng = random.Random(SEED)
    plans = ("starter", "growth", "enterprise")
    roles = ("owner", "admin", "member", "billing")
    categories = ("compute", "storage", "addon", "support")
    methods = ("card", "ach", "wire", "credit")
    status_weights = (18, 28, 34, 12, 8)
    prices = (19.00, 49.00, 99.50, 149.00, 299.00, 499.00, 799.00)

    n_tenants = 5 * scale
    n_orders = 120 * scale
    n_invoices = 90 * scale
    n_extra_audit = 60 * scale

    tenant_rows: list[str] = []
    tenant_ids: list[int] = []
    tenant_weights: list[int] = []
    tenant_slug: dict[int, str] = {}
    base_weights = (40, 25, 18, 12, 5)
    for tid in range(1, n_tenants + 1):
        slug = f"tenant-{tid:04d}"
        name = f"Tenant {tid:04d} Corp"
        plan = plans[(tid - 1) % len(plans)]
        active = (tid % 10) != 0
        ts = f"2025-{(tid % 12) + 1:02d}-{(tid % 27) + 1:02d}T09:00:00Z"
        tenant_ids.append(tid)
        tenant_weights.append(base_weights[(tid - 1) % len(base_weights)])
        tenant_slug[tid] = slug
        tenant_rows.append(
            f"({tid}, {_sql_str(slug)}, {_sql_str(name)}, {_sql_str(plan)}, {_sql_bool(active)}, {_sql_str(ts)})"
        )

    # 8 users per tenant => 40 * scale users
    user_rows: list[str] = []
    users_by_tenant: dict[int, list[int]] = {tid: [] for tid in tenant_ids}
    uid = 0
    for tid in tenant_ids:
        for j in range(1, 9):
            uid += 1
            users_by_tenant[tid].append(uid)
            role = "owner" if j == 1 else ("billing" if j == 2 else rng.choice(roles[1:]))
            email = f"user{uid}@{tenant_slug[tid]}.example"
            full_name = f"User {uid} {tenant_slug[tid].title()}"
            active = rng.random() > 0.1
            ts = f"2025-{(uid % 12) + 1:02d}-{(uid % 27) + 1:02d}T09:00:00Z"
            user_rows.append(
                f"({uid}, {tid}, {_sql_str(email)}, {_sql_str(full_name)}, {_sql_str(role)}, {_sql_bool(active)}, {_sql_str(ts)})"
            )

    # 6 products per tenant => 30 * scale products
    product_rows: list[str] = []
    products_by_tenant: dict[int, list[tuple[int, Decimal]]] = {tid: [] for tid in tenant_ids}
    pid = 0
    for tid in tenant_ids:
        for j in range(1, 7):
            pid += 1
            sku = f"SKU-T{tid:04d}-{j:02d}"
            cat = categories[(j - 1) % len(categories)]
            price = _money(rng.choice(prices))
            # Generous initial stock so repeated fulfillment TX iterations never violate CHECK >= 0.
            stock = rng.randint(10_000, 50_000)
            name = f"{cat.title()} Tier {j} ({tenant_slug[tid]})"
            active = rng.random() > 0.08
            ts = f"2025-07-{(pid % 28) + 1:02d}T10:00:00Z"
            products_by_tenant[tid].append((pid, price))
            product_rows.append(
                f"({pid}, {tid}, {_sql_str(sku)}, {_sql_str(name)}, {_sql_str(cat)}, {price}, {stock}, {_sql_bool(active)}, {_sql_str(ts)})"
            )

    # Orders + ~2.5 order_items per order
    order_rows: list[str] = []
    item_rows: list[str] = []
    orders_meta: list[tuple[int, int, int, str, Decimal, str]] = []
    oi_id = 0
    for oid in range(1, n_orders + 1):
        tid = rng.choices(tenant_ids, weights=tenant_weights, k=1)[0]
        user_id = rng.choice(users_by_tenant[tid])
        status = rng.choices(ORDER_STATUSES, weights=status_weights, k=1)[0]
        k_items = rng.choices((1, 2, 3, 4), weights=(20, 35, 30, 15), k=1)[0]
        chosen_products = rng.sample(
            products_by_tenant[tid], k=min(k_items, len(products_by_tenant[tid]))
        )
        subtotal = Decimal("0.00")
        for prod_id, unit_price in chosen_products:
            oi_id += 1
            qty = rng.randint(1, 5)
            line_total = _money(unit_price * qty)
            subtotal += line_total
            item_rows.append(f"({oi_id}, {oid}, {prod_id}, {qty}, {unit_price}, {line_total})")
        tax = _money(subtotal * Decimal("0.08"))
        total = _money(subtotal + tax)
        month = (oid % 12) + 1
        day = (oid % 27) + 1
        ts = f"2026-{month:02d}-{day:02d}T{(oid % 20) + 1:02d}:15:00Z"
        notes = None if rng.random() > 0.3 else f"Priority note for order {oid}"
        order_num = f"ORD-{oid:06d}"
        orders_meta.append((oid, tid, user_id, status, total, ts))
        order_rows.append(
            f"({oid}, {tid}, {user_id}, {_sql_str(order_num)}, {_sql_str(status)}, {subtotal}, {tax}, {total}, {_sql_str(notes)}, {_sql_str(ts)})"
        )

    # Invoices, payments, strictly balanced double-entry ledger entries, audit_events
    invoice_rows: list[str] = []
    payment_rows: list[str] = []
    ledger_rows: list[str] = []
    audit_rows: list[str] = []

    inv_candidates = [m for m in orders_meta if m[3] != "cancelled"][:n_invoices]
    if len(inv_candidates) < n_invoices:
        seen = {m[0] for m in inv_candidates}
        inv_candidates.extend(
            [m for m in orders_meta if m[0] not in seen][: n_invoices - len(inv_candidates)]
        )

    pay_id = 0
    led_id = 0
    aud_id = 0
    for inv_id, (oid, tid, user_id, o_status, total, ts) in enumerate(inv_candidates, start=1):
        if o_status in ("paid", "fulfilled"):
            inv_status = "paid"
        elif o_status == "pending":
            inv_status = rng.choice(("open", "partial", "draft"))
        elif o_status == "refunded":
            inv_status = "void"
        else:
            inv_status = "open"
        inv_num = f"INV-{inv_id:06d}"
        due_ts = ts.replace("15:00Z", "59:00Z")
        invoice_rows.append(
            f"({inv_id}, {tid}, {oid}, {_sql_str(inv_num)}, {_sql_str(inv_status)}, {total}, {_sql_str(ts)}, {_sql_str(due_ts)})"
        )

        # Issuance double-entry pair (guarantees 2 * n_invoices entries, net zero per tenant)
        inv_grp = f"inv-{inv_id:06d}"
        led_id += 1
        ledger_rows.append(
            f"({led_id}, {tid}, {_sql_str(inv_grp)}, 'ar', {total}, 'invoice', {inv_id}, 'invoice issued', {_sql_str(ts)})"
        )
        led_id += 1
        ledger_rows.append(
            f"({led_id}, {tid}, {_sql_str(inv_grp)}, 'revenue', {-total}, 'invoice', {inv_id}, 'revenue recognized', {_sql_str(ts)})"
        )

        if inv_status == "paid":
            pay_id += 1
            method = rng.choice(methods)
            idem = f"idem-inv-{inv_id:06d}-1"
            payment_rows.append(
                f"({pay_id}, {tid}, {inv_id}, {_sql_str(idem)}, {_sql_str(method)}, 'succeeded', {total}, {_sql_str(ts)})"
            )
            grp = f"pay-{pay_id:06d}"
            led_id += 1
            ledger_rows.append(
                f"({led_id}, {tid}, {_sql_str(grp)}, 'cash', {total}, 'payment', {pay_id}, 'payment settled', {_sql_str(ts)})"
            )
            led_id += 1
            ledger_rows.append(
                f"({led_id}, {tid}, {_sql_str(grp)}, 'ar', {-total}, 'payment', {pay_id}, 'ar cleared', {_sql_str(ts)})"
            )
        elif inv_status == "partial":
            part = _money(total * Decimal("0.50"))
            pay_id += 1
            idem = f"idem-inv-{inv_id:06d}-p"
            payment_rows.append(
                f"({pay_id}, {tid}, {inv_id}, {_sql_str(idem)}, 'card', 'succeeded', {part}, {_sql_str(ts)})"
            )
            grp = f"pay-{pay_id:06d}"
            led_id += 1
            ledger_rows.append(
                f"({led_id}, {tid}, {_sql_str(grp)}, 'cash', {part}, 'payment', {pay_id}, 'partial payment', {_sql_str(ts)})"
            )
            led_id += 1
            ledger_rows.append(
                f"({led_id}, {tid}, {_sql_str(grp)}, 'ar', {-part}, 'payment', {pay_id}, 'partial ar credit', {_sql_str(ts)})"
            )
        elif inv_status == "void":
            pay_id += 1
            idem = f"idem-inv-{inv_id:06d}-r"
            payment_rows.append(
                f"({pay_id}, {tid}, {inv_id}, {_sql_str(idem)}, 'card', 'refunded', {total}, {_sql_str(ts)})"
            )
            grp = f"ref-{pay_id:06d}"
            led_id += 1
            ledger_rows.append(
                f"({led_id}, {tid}, {_sql_str(grp)}, 'refunds', {total}, 'payment', {pay_id}, 'refund issued', {_sql_str(ts)})"
            )
            led_id += 1
            ledger_rows.append(
                f"({led_id}, {tid}, {_sql_str(grp)}, 'cash', {-total}, 'payment', {pay_id}, 'cash refunded', {_sql_str(ts)})"
            )
        elif inv_status == "open" and inv_id % 2 == 0:
            pay_id += 1
            idem = f"idem-inv-{inv_id:06d}-f"
            payment_rows.append(
                f"({pay_id}, {tid}, {inv_id}, {_sql_str(idem)}, 'card', 'failed', {total}, {_sql_str(ts)})"
            )

        aud_id += 1
        actor = "NULL" if inv_id % 7 == 0 else str(user_id)
        detail = None if inv_id % 4 == 0 else f"invoice {inv_num} ({inv_status})"
        audit_rows.append(
            f"({aud_id}, {tid}, {actor}, 'invoice', {inv_id}, 'issued', {_sql_str(detail)}, {_sql_str(ts)})"
        )

    for oid, tid, user_id, o_status, _total, ts in orders_meta[:n_extra_audit]:
        aud_id += 1
        audit_rows.append(
            f"({aud_id}, {tid}, {user_id}, 'order', {oid}, 'status_set', {_sql_str(o_status)}, {_sql_str(ts)})"
        )

    stmts: list[str] = []
    stmts.extend(_batch_inserts("tenants", ("id", "slug", "name", "plan", "is_active", "created_at"), tenant_rows))
    stmts.extend(_batch_inserts("users", ("id", "tenant_id", "email", "full_name", "role", "is_active", "created_at"), user_rows))
    stmts.extend(_batch_inserts("products", ("id", "tenant_id", "sku", "name", "category", "unit_price", "stock_qty", "is_active", "created_at"), product_rows))
    stmts.extend(_batch_inserts("orders", ("id", "tenant_id", "user_id", "order_number", "status", "subtotal", "tax_amount", "total_amount", "notes", "created_at"), order_rows))
    stmts.extend(_batch_inserts("order_items", ("id", "order_id", "product_id", "quantity", "unit_price", "line_total"), item_rows))
    stmts.extend(_batch_inserts("invoices", ("id", "tenant_id", "order_id", "invoice_number", "status", "amount_due", "issued_at", "due_at"), invoice_rows))
    stmts.extend(_batch_inserts("payments", ("id", "tenant_id", "invoice_id", "idempotency_key", "method", "status", "amount", "created_at"), payment_rows))
    stmts.extend(_batch_inserts("ledger_entries", ("id", "tenant_id", "entry_group", "account_code", "delta", "reference_type", "reference_id", "memo", "created_at"), ledger_rows))
    stmts.extend(_batch_inserts("audit_events", ("id", "tenant_id", "actor_user_id", "entity_type", "entity_id", "action", "detail", "created_at"), audit_rows))

    counts = {
        "tenants": len(tenant_rows),
        "users": len(user_rows),
        "products": len(product_rows),
        "orders": len(order_rows),
        "order_items": len(item_rows),
        "invoices": len(invoice_rows),
        "payments": len(payment_rows),
        "ledger_entries": len(ledger_rows),
        "audit_events": len(audit_rows),
    }
    dims = {
        "n_tenants": len(tenant_rows),
        "n_users": len(user_rows),
        "n_products": len(product_rows),
    }
    return stmts, counts, dims


def _build_fulfillment_tx_stmts(seq: int, dims: dict[str, int]) -> tuple[str, str, str]:
    tid = (seq % dims["n_tenants"]) + 1
    user_id = ((tid - 1) * 8) + 1
    prod_id_a = ((tid - 1) * 6) + 1
    prod_id_b = ((tid - 1) * 6) + 2
    oid = TX_BASE_ID + seq
    oi_a = TX_BASE_ID + (seq * 2)
    oi_b = oi_a + 1
    order_num = f"ORD-TX-{seq:06d}"
    ins_order = (
        "INSERT INTO orders "
        "(id, tenant_id, user_id, order_number, status, subtotal, tax_amount, total_amount, notes, created_at) "
        f"VALUES ({oid}, {tid}, {user_id}, '{order_num}', 'pending', 199.00, 15.92, 214.92, 'bench tx', '2026-12-31T12:00:00Z')"
    )
    ins_items = (
        "INSERT INTO order_items (id, order_id, product_id, quantity, unit_price, line_total) VALUES "
        f"({oi_a}, {oid}, {prod_id_a}, 1, 99.50, 99.50), "
        f"({oi_b}, {oid}, {prod_id_b}, 1, 99.50, 99.50)"
    )
    upd_stock = f"UPDATE products SET stock_qty = stock_qty - 1 WHERE id IN ({prod_id_a}, {prod_id_b})"
    return ins_order, ins_items, upd_stock


def _build_point_lookup_sql(seq: int, dims: dict[str, int]) -> str:
    tid = (seq % dims["n_tenants"]) + 1
    status = ORDER_STATUSES[seq % len(ORDER_STATUSES)]
    return (
        "SELECT id, order_number, total_amount, created_at "
        f"FROM orders WHERE tenant_id = {tid} AND status = '{status}' "
        "ORDER BY id LIMIT 25"
    )


def _time_workload(
    warmup: int,
    iters: int,
    fn: Callable[[int], int],
) -> dict[str, Any]:
    last_rows = 0
    for i in range(warmup):
        last_rows = fn(i)
    latencies_ms: list[float] = []
    wall_start = time.perf_counter()
    for i in range(iters):
        t0 = time.perf_counter()
        last_rows = fn(warmup + i)
        latencies_ms.append((time.perf_counter() - t0) * 1000.0)
    wall_s = time.perf_counter() - wall_start
    return _summarize(latencies_ms, wall_s, last_rows)


def _parse_row_counts(rows: list[list[str | None]]) -> dict[str, int]:
    return {str(r[0]): int(r[1]) for r in rows if r[0] is not None and r[1] is not None}


def bench_sqlite(
    db_path: str,
    schema_stmts: list[str],
    seed_stmts: list[str],
    dims: dict[str, int],
    iters: int,
    warmup: int,
) -> tuple[dict[str, dict[str, Any]], dict[str, int], dict[str, int]]:
    conn = sqlite3.connect(db_path, isolation_level=None)
    try:
        cur = conn.cursor()
        for pragma in SQLITE_TUNING_PRAGMAS:
            cur.execute(pragma)
        for stmt in schema_stmts:
            cur.execute(stmt)
        cur.execute("BEGIN")
        for stmt in seed_stmts:
            cur.execute(stmt)
        cur.execute("COMMIT")

        seeded_counts = _parse_row_counts(
            [[str(a), str(b)] for a, b in cur.execute(SQL_ROW_COUNTS).fetchall()]
        )

        results: dict[str, dict[str, Any]] = {}

        def _read_sql(sql: str) -> Callable[[int], int]:
            def _run(_seq: int) -> int:
                return len(cur.execute(sql).fetchall())
            return _run

        def _tx_run(seq: int) -> int:
            ins_order, ins_items, upd_stock = _build_fulfillment_tx_stmts(seq, dims)
            cur.execute("BEGIN")
            cur.execute(ins_order)
            cur.execute(ins_items)
            cur.execute(upd_stock)
            cur.execute("COMMIT")
            return 3

        results["revenue_rollup"] = _time_workload(warmup, iters, _read_sql(SQL_REVENUE_ROLLUP))
        results["customer_ltv_ranking"] = _time_workload(warmup, iters, _read_sql(SQL_CUSTOMER_LTV_RANKING))
        results["cohort_funnel"] = _time_workload(warmup, iters, _read_sql(SQL_COHORT_FUNNEL))
        results["unpaid_invoice_reconcile"] = _time_workload(warmup, iters, _read_sql(SQL_UNPAID_INVOICE_RECONCILE))
        results["double_entry_ledger_check"] = _time_workload(warmup, iters, _read_sql(SQL_DOUBLE_ENTRY_LEDGER_CHECK))
        results["top_products_per_tenant"] = _time_workload(warmup, iters, _read_sql(SQL_TOP_PRODUCTS_PER_TENANT))
        results["order_fulfillment_tx"] = _time_workload(warmup, iters, _tx_run)
        results["point_lookup_tenant_status"] = _time_workload(
            warmup, iters, lambda seq: len(cur.execute(_build_point_lookup_sql(seq, dims)).fetchall())
        )

        final_counts = _parse_row_counts(
            [[str(a), str(b)] for a, b in cur.execute(SQL_ROW_COUNTS).fetchall()]
        )
        return results, seeded_counts, final_counts
    finally:
        conn.close()


def _exec_pg(
    client: pg_oracle.PgWireClient,
    sql: str,
    label: str = "arterial-sql",
) -> dict[str, Any]:
    res = client.simple_query(sql)
    if res["sqlstate"] is not None:
        raise RuntimeError(
            f"{label} error [{res['sqlstate']}] {res.get('error_message')} for SQL: {sql[:120]}"
        )
    return res


def _run_pgwire_workloads(
    client: pg_oracle.PgWireClient,
    schema_stmts: list[str],
    seed_stmts: list[str],
    dims: dict[str, int],
    iters: int,
    warmup: int,
    label: str,
) -> tuple[dict[str, dict[str, Any]], dict[str, int], dict[str, int]]:
    for stmt in schema_stmts:
        _exec_pg(client, stmt, label=label)
    _exec_pg(client, "BEGIN", label=label)
    for stmt in seed_stmts:
        _exec_pg(client, stmt, label=label)
    _exec_pg(client, "COMMIT", label=label)

    seeded_counts = _parse_row_counts(_exec_pg(client, SQL_ROW_COUNTS, label=label)["rows"])

    results: dict[str, dict[str, Any]] = {}

    def _read_sql(sql: str) -> Callable[[int], int]:
        def _run(_seq: int) -> int:
            return len(_exec_pg(client, sql, label=label)["rows"])
        return _run

    def _tx_run(seq: int) -> int:
        ins_order, ins_items, upd_stock = _build_fulfillment_tx_stmts(seq, dims)
        _exec_pg(client, "BEGIN", label=label)
        _exec_pg(client, ins_order, label=label)
        _exec_pg(client, ins_items, label=label)
        _exec_pg(client, upd_stock, label=label)
        _exec_pg(client, "COMMIT", label=label)
        return 3

    results["revenue_rollup"] = _time_workload(warmup, iters, _read_sql(SQL_REVENUE_ROLLUP))
    results["customer_ltv_ranking"] = _time_workload(warmup, iters, _read_sql(SQL_CUSTOMER_LTV_RANKING))
    results["cohort_funnel"] = _time_workload(warmup, iters, _read_sql(SQL_COHORT_FUNNEL))
    results["unpaid_invoice_reconcile"] = _time_workload(warmup, iters, _read_sql(SQL_UNPAID_INVOICE_RECONCILE))
    results["double_entry_ledger_check"] = _time_workload(warmup, iters, _read_sql(SQL_DOUBLE_ENTRY_LEDGER_CHECK))
    results["top_products_per_tenant"] = _time_workload(warmup, iters, _read_sql(SQL_TOP_PRODUCTS_PER_TENANT))
    results["order_fulfillment_tx"] = _time_workload(warmup, iters, _tx_run)
    results["point_lookup_tenant_status"] = _time_workload(
        warmup,
        iters,
        lambda seq: len(_exec_pg(client, _build_point_lookup_sql(seq, dims), label=label)["rows"]),
    )

    final_counts = _parse_row_counts(_exec_pg(client, SQL_ROW_COUNTS, label=label)["rows"])
    return results, seeded_counts, final_counts


def bench_postgres(
    pg_bin: str,
    pg_lib: str | None,
    tmpdir: str,
    schema_stmts: list[str],
    seed_stmts: list[str],
    dims: dict[str, int],
    iters: int,
    warmup: int,
) -> tuple[dict[str, dict[str, Any]], dict[str, int], dict[str, int], str, dict[str, str]]:
    initdb = os.path.join(pg_bin, "initdb")
    pg_ctl = os.path.join(pg_bin, "pg_ctl")
    pgdata = os.path.join(tmpdir, "pgdata")
    sockdir = os.path.join(tmpdir, "pgsock")
    logfile = os.path.join(tmpdir, "postgres.log")
    os.makedirs(sockdir, exist_ok=True)
    port = pg_oracle._pick_free_port(pg_oracle.PG_DEFAULT_HOST)
    env = _build_pg_env(pg_lib)
    started = False
    client: pg_oracle.PgWireClient | None = None
    try:
        init_proc = subprocess.run(
            [
                initdb,
                "-D", pgdata,
                "-U", pg_oracle.PG_DEFAULT_USER,
                "--auth=trust",
                "--encoding=UTF8",
                "--no-sync",
            ],
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
        if init_proc.returncode != 0:
            raise RuntimeError(
                f"initdb failed (rc={init_proc.returncode}): {init_proc.stderr.strip() or init_proc.stdout.strip()}"
            )

        opts = (
            f"-h {pg_oracle.PG_DEFAULT_HOST} -p {port} -k {sockdir} "
            "-c ssl=off -c fsync=on -c synchronous_commit=on"
        )
        start_proc = subprocess.run(
            [pg_ctl, "-D", pgdata, "-l", logfile, "-o", opts, "-w", "start"],
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
        if start_proc.returncode != 0:
            log_tail = _read_log_tail(logfile)
            detail = start_proc.stderr.strip() or start_proc.stdout.strip()
            if log_tail:
                detail = f"{detail}\n--- postgres.log ---\n{log_tail}"
            raise RuntimeError(f"pg_ctl start failed (rc={start_proc.returncode}): {detail}")
        started = True

        client = _connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port)
        ver_rows = _exec_pg(client, "SELECT version()", label="postgres")["rows"]
        pg_version = (ver_rows[0][0] or "unknown") if ver_rows else "unknown"
        fsync_rows = _exec_pg(client, "SHOW fsync", label="postgres")["rows"]
        sync_commit_rows = _exec_pg(client, "SHOW synchronous_commit", label="postgres")["rows"]
        pg_durability = {
            "fsync": (fsync_rows[0][0] or "unknown") if fsync_rows else "unknown",
            "synchronous_commit": (sync_commit_rows[0][0] or "unknown") if sync_commit_rows else "unknown",
        }
        if pg_durability["fsync"] != "on" or pg_durability["synchronous_commit"] != "on":
            raise RuntimeError(f"PostgreSQL durability settings mismatch: {pg_durability}")

        results, seeded_counts, final_counts = _run_pgwire_workloads(
            client, schema_stmts, seed_stmts, dims, iters, warmup, label="postgres"
        )
        return results, seeded_counts, final_counts, pg_version, pg_durability
    finally:
        if client is not None:
            client.close()
        if started or os.path.isfile(os.path.join(pgdata, "postmaster.pid")):
            stop_ok = False
            try:
                stop_proc = subprocess.run(
                    [pg_ctl, "-D", pgdata, "-m", "fast", "-w", "stop"],
                    env=env,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=PG_STOP_TIMEOUT_S,
                    check=False,
                )
                stop_ok = stop_proc.returncode == 0
            except (OSError, subprocess.TimeoutExpired):
                stop_ok = False
            if not stop_ok:
                subprocess.run(
                    [pg_ctl, "-D", pgdata, "-m", "immediate", "-w", "stop"],
                    env=env,
                    stdout=subprocess.PIPE,
                    stderr=subprocess.PIPE,
                    timeout=PG_STOP_TIMEOUT_S,
                    check=False,
                )


def bench_arterial(
    arterial_bin: str,
    repo: str,
    db_path: str,
    schema_stmts: list[str],
    seed_stmts: list[str],
    dims: dict[str, int],
    iters: int,
    warmup: int,
) -> tuple[dict[str, dict[str, Any]], dict[str, int], dict[str, int], str]:
    proc: subprocess.Popen[bytes] | None = None
    client: pg_oracle.PgWireClient | None = None
    try:
        proc, port = pg_oracle._start_arterial_server(repo, arterial_bin, db_path)
        client = _connect_pg_with_retry(
            pg_oracle.PG_DEFAULT_HOST,
            port,
            timeout=PG_CONNECT_TIMEOUT_S,
        )
        server_version = client.params.get("server_version", "unknown")
        results, seeded_counts, final_counts = _run_pgwire_workloads(
            client, schema_stmts, seed_stmts, dims, iters, warmup, label="arterial-sql"
        )
        return results, seeded_counts, final_counts, server_version
    finally:
        if client is not None:
            client.close()
        if proc is not None:
            proc.terminate()
            try:
                proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                proc.kill()
                proc.wait(timeout=5)
            if proc.stdout is not None:
                proc.stdout.close()
            if proc.stderr is not None:
                proc.stderr.close()


def _format_markdown(report: dict[str, Any]) -> str:
    meta = report["meta"]
    parity = report["parity"]
    with_sqlite = bool(meta.get("with_sqlite"))
    dur = meta["pg_durability"]
    lines: list[str] = [
        f"## E-commerce Scaled Benchmark (scale={meta['scale']}, iters={meta['iters']}, warmup={meta['warmup']})",
        "",
        f"- **arterial-sql**: `{meta['arterial_version']}` (server `{meta['arterial_server_version']}`, pgwire v3)",
        f"- **postgres**: `{meta['pg_version']}` (TCP loopback pgwire v3, fsync={dur['fsync']}, synchronous_commit={dur['synchronous_commit']})",
    ]
    if with_sqlite:
        lines.append(
            f"- **sqlite3**: `{meta['sqlite_version']}` ({', '.join(meta['sqlite_pragmas'])})"
        )
    lines.extend([
        f"- **parity**: {'PASS' if parity['ok'] else 'FAIL'}",
        "",
        "### Seeded Table Row Counts",
        "",
    ])
    if with_sqlite:
        lines.extend([
            "| Table | Expected | arterial-sql | postgres | sqlite3 | Match |",
            "| --- | ---: | ---: | ---: | ---: | :---: |",
        ])
        for tbl in TABLE_NAMES:
            exp = parity["expected_counts"][tbl]
            art_c = parity["arterial_seeded_counts"][tbl]
            pg_c = parity["postgres_seeded_counts"][tbl]
            sq_c = parity["sqlite_seeded_counts"][tbl]
            ok = "YES" if (exp == art_c == pg_c == sq_c) else "NO"
            lines.append(f"| {tbl} | {exp:,} | {art_c:,} | {pg_c:,} | {sq_c:,} | {ok} |")
    else:
        lines.extend([
            "| Table | Expected | arterial-sql | postgres | Match |",
            "| --- | ---: | ---: | ---: | :---: |",
        ])
        for tbl in TABLE_NAMES:
            exp = parity["expected_counts"][tbl]
            art_c = parity["arterial_seeded_counts"][tbl]
            pg_c = parity["postgres_seeded_counts"][tbl]
            ok = "YES" if (exp == art_c == pg_c) else "NO"
            lines.append(f"| {tbl} | {exp:,} | {art_c:,} | {pg_c:,} | {ok} |")

    lines.extend([
        "",
        "### Workload Performance",
        "",
    ])
    if with_sqlite:
        lines.extend([
            "| Workload | art p50 ms | pg p50 ms | sq p50 ms | art p95 ms | pg p95 ms | sq p95 ms | art ops/s | pg ops/s | sq ops/s | art/pg ratio (ops) | art/sq (ops) | Rows (art/pg/sq) |",
            "| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | :---: |",
        ])
        for name in WORKLOAD_ORDER:
            w = report["workloads"][name]
            art = w["arterial"]
            pg = w["postgres"]
            sq = w["sqlite"]
            pg_ratio = w["ratio_arterial_over_pg_ops"]
            sq_ratio = w["ratio_arterial_over_sqlite_ops"]
            lines.append(
                f"| {name} | {art['p50_ms']:.3f} | {pg['p50_ms']:.3f} | {sq['p50_ms']:.3f} "
                f"| {art['p95_ms']:.3f} | {pg['p95_ms']:.3f} | {sq['p95_ms']:.3f} "
                f"| {art['ops_per_sec']:,.1f} | {pg['ops_per_sec']:,.1f} | {sq['ops_per_sec']:,.1f} "
                f"| {pg_ratio:.3f}x | {sq_ratio:.3f}x "
                f"| {art['rows_returned']}/{pg['rows_returned']}/{sq['rows_returned']} |"
            )
    else:
        lines.extend([
            "| Workload | art p50 ms | pg p50 ms | art p95 ms | pg p95 ms | art ops/s | pg ops/s | art/pg ratio (ops) | Rows (art/pg) |",
            "| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | :---: |",
        ])
        for name in WORKLOAD_ORDER:
            w = report["workloads"][name]
            art = w["arterial"]
            pg = w["postgres"]
            pg_ratio = w["ratio_arterial_over_pg_ops"]
            lines.append(
                f"| {name} | {art['p50_ms']:.3f} | {pg['p50_ms']:.3f} "
                f"| {art['p95_ms']:.3f} | {pg['p95_ms']:.3f} "
                f"| {art['ops_per_sec']:,.1f} | {pg['ops_per_sec']:,.1f} "
                f"| {pg_ratio:.3f}x | {art['rows_returned']}/{pg['rows_returned']} |"
            )
    if not parity["ok"]:
        lines.extend(["", "### Parity Mismatches", ""])
        for msg in parity["mismatches"]:
            lines.append(f"- {msg}")
    return "\n".join(lines)


def main() -> int:
    ap = argparse.ArgumentParser(
        description=(
            "Scaled multi-table e-commerce benchmark: arterial-sql vs live PostgreSQL (pgwire), "
            "with optional tuned sqlite3 (--with-sqlite)."
        )
    )
    ap.add_argument("--scale", type=int, default=10, help="Dataset scale factor (default: 10)")
    ap.add_argument("--iters", type=int, default=20, help="Measured iterations per workload (default: 20)")
    ap.add_argument("--warmup", type=int, default=3, help="Warmup iterations per workload (default: 3)")
    ap.add_argument(
        "--pg-bin",
        default=None,
        help="PostgreSQL binary directory containing initdb and pg_ctl (default: $PG_BIN or PATH)",
    )
    ap.add_argument(
        "--pg-lib",
        default=None,
        help="Optional directory prepended to LD_LIBRARY_PATH for PostgreSQL (default: $PG_LIB)",
    )
    ap.add_argument(
        "--with-sqlite",
        action="store_true",
        help="Also benchmark tuned embedded sqlite3 alongside PostgreSQL",
    )
    ap.add_argument("--json", action="store_true", help="Emit JSON report instead of Markdown")
    ap.add_argument("--json-out", default=None, help="Optional path to also write JSON report")
    args = ap.parse_args()

    if args.scale < 1 or args.iters < 1 or args.warmup < 0:
        ap.error("--scale and --iters must be >= 1; --warmup must be >= 0")

    arterial_bin = _resolve_arterial_bin()
    arterial_version = _probe_arterial_version(arterial_bin)
    pg_bin = _resolve_pg_bin(args.pg_bin)
    pg_lib = args.pg_lib or os.environ.get("PG_LIB")
    schema_stmts = _load_schema_statements()
    seed_stmts, expected_counts, dims = generate_seed_data(args.scale)

    sqlite_res: dict[str, dict[str, Any]] | None = None
    sq_seeded: dict[str, int] | None = None
    sq_final: dict[str, int] | None = None

    with tempfile.TemporaryDirectory(prefix="asql_bench_ecom_") as tmpdir:
        pg_res, pg_seeded, pg_final, pg_version, pg_durability = bench_postgres(
            pg_bin,
            pg_lib,
            tmpdir,
            schema_stmts,
            seed_stmts,
            dims,
            args.iters,
            args.warmup,
        )
        if args.with_sqlite:
            sqlite_db = os.path.join(tmpdir, "ecommerce_sqlite.db")
            sqlite_res, sq_seeded, sq_final = bench_sqlite(
                sqlite_db, schema_stmts, seed_stmts, dims, args.iters, args.warmup
            )
        arterial_db = os.path.join(tmpdir, "ecommerce_arterial.db")
        arterial_res, art_seeded, art_final, server_version = bench_arterial(
            arterial_bin,
            str(REPO_ROOT),
            arterial_db,
            schema_stmts,
            seed_stmts,
            dims,
            args.iters,
            args.warmup,
        )

    mismatches: list[str] = []
    if pg_seeded != expected_counts or art_seeded != expected_counts:
        mismatches.append(
            f"seeded counts mismatch: expected={expected_counts}, postgres={pg_seeded}, arterial={art_seeded}"
        )
    if pg_final != art_final:
        mismatches.append(f"post-workload counts mismatch: postgres={pg_final}, arterial={art_final}")
    if args.with_sqlite and sq_seeded is not None and sq_final is not None:
        if sq_seeded != expected_counts:
            mismatches.append(
                f"seeded counts mismatch: expected={expected_counts}, sqlite={sq_seeded}"
            )
        if sq_final != pg_final or sq_final != art_final:
            mismatches.append(
                f"post-workload counts mismatch: sqlite={sq_final}, postgres={pg_final}, arterial={art_final}"
            )

    workloads: dict[str, Any] = {}
    for name in WORKLOAD_ORDER:
        art = arterial_res[name]
        pg = pg_res[name]
        if art["rows_returned"] != pg["rows_returned"]:
            mismatches.append(
                f"{name}: rows_returned arterial={art['rows_returned']} != postgres={pg['rows_returned']}"
            )
        pg_ratio = (art["ops_per_sec"] / pg["ops_per_sec"]) if pg["ops_per_sec"] > 0 else 0.0
        entry: dict[str, Any] = {
            "arterial": art,
            "postgres": pg,
            "ratio_arterial_over_pg_ops": round(pg_ratio, 4),
        }
        if args.with_sqlite and sqlite_res is not None:
            sq = sqlite_res[name]
            if art["rows_returned"] != sq["rows_returned"] or pg["rows_returned"] != sq["rows_returned"]:
                mismatches.append(
                    f"{name}: rows_returned arterial={art['rows_returned']}, postgres={pg['rows_returned']}, sqlite={sq['rows_returned']}"
                )
            sq_ratio = (art["ops_per_sec"] / sq["ops_per_sec"]) if sq["ops_per_sec"] > 0 else 0.0
            entry["sqlite"] = sq
            entry["ratio_arterial_over_sqlite_ops"] = round(sq_ratio, 4)
        workloads[name] = entry

    meta: dict[str, Any] = {
        "timestamp_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
        "scale": args.scale,
        "iters": args.iters,
        "warmup": args.warmup,
        "with_sqlite": args.with_sqlite,
        "arterial_version": arterial_version,
        "arterial_server_version": server_version,
        "pg_version": pg_version,
        "pg_durability": pg_durability,
    }
    parity: dict[str, Any] = {
        "ok": len(mismatches) == 0,
        "expected_counts": expected_counts,
        "arterial_seeded_counts": art_seeded,
        "postgres_seeded_counts": pg_seeded,
        "arterial_final_counts": art_final,
        "postgres_final_counts": pg_final,
        "mismatches": mismatches,
    }
    if args.with_sqlite and sq_seeded is not None and sq_final is not None:
        meta["sqlite_version"] = sqlite3.sqlite_version
        meta["sqlite_pragmas"] = list(SQLITE_TUNING_PRAGMAS)
        parity["sqlite_seeded_counts"] = sq_seeded
        parity["sqlite_final_counts"] = sq_final

    report: dict[str, Any] = {
        "meta": meta,
        "parity": parity,
        "workloads": workloads,
    }

    if args.json_out:
        out_dir = os.path.dirname(os.path.abspath(args.json_out))
        os.makedirs(out_dir, exist_ok=True)
        with open(args.json_out, "w", encoding="utf-8") as fh:
            json.dump(report, fh, indent=2)
            fh.write("\n")

    if args.json:
        print(json.dumps(report, indent=2))
    else:
        print(_format_markdown(report))
    return 0 if not mismatches else 1


if __name__ == "__main__":
    raise SystemExit(main())
