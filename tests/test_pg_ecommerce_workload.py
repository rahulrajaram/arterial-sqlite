#!/usr/bin/env python3
"""Realistic SaaS billing & e-commerce PG 17.12 parity and workload test.

Seeds a normalized 9-table schema deterministically, replays a realistic
analytics + mutation + constraint workload against arterial-sql over pgwire
(ASQL_DIALECT=pg), compares every step against tests/suites/pg/ecommerce_golden.json
generated from real PostgreSQL 17.12, and runs a concurrent mixed-activity smoke test.
"""
from __future__ import annotations

import argparse
import concurrent.futures
import json
import os
import pathlib
import random
import shutil
import subprocess
import sys
import tempfile
import unittest
from decimal import Decimal, ROUND_HALF_UP
from typing import Any

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
SCHEMA_PATH = REPO_ROOT / "tests" / "suites" / "pg" / "ecommerce_schema.sql"
GOLDEN_PATH = REPO_ROOT / "tests" / "suites" / "pg" / "ecommerce_golden.json"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402

SEED = 20261231
BATCH_SIZE = 25

# Known PG 17.12 vs arterial-sql divergences (populated strictly from real runs).
KNOWN_DIVERGENCES: dict[str, str] = {
    "revenue_rollup": (
        "NUMERIC(12,2) evaluated/formatted as binary float: trailing zeros stripped "
        "(e.g. '0.00'->'0.0', '36863.10'->'36863.1') and SUM float drift "
        "(e.g. '25871.94'->'25871.939999999995', '10587.24'->'10587.240000000002', "
        "'21582.72'->'21582.719999999998', '1395.90'->'1395.8999999999999')."
    ),
    "customer_ltv_ranking": (
        "NUMERIC(12,2) evaluated/formatted as binary float: trailing zeros stripped "
        "(e.g. '3523.50'->'3523.5', '9369.00'->'9369.0') and SUM/window float drift "
        "(e.g. '50840.46'->'50840.46000000001', '7803.54'->'7803.540000000001', "
        "'5173.20'->'5173.200000000001')."
    ),
    "cohort_funnel": (
        "NUMERIC(12,2) trailing zeros stripped: starter refunded_amt expected '0.00', got '0.0'."
    ),
    "unpaid_invoices_reconcile": (
        "NUMERIC(12,2) trailing zeros stripped: e.g. '0.00'->'0.0', '4009.50'->'4009.5', "
        "'6112.80'->'6112.8', '2840.40'->'2840.4', '1177.20'->'1177.2'."
    ),
    "double_entry_ledger_check": (
        "NUMERIC(12,2) trailing zeros stripped: net_balance expected '0.00', got '0.0' for all 5 tenants."
    ),
    "top_products_per_tenant": (
        "NUMERIC(12,2) trailing zeros stripped: e.g. '799.00'->'799.0', '63920.00'->'63920.0', "
        "'99.50'->'99.5', '995.00'->'995.0'."
    ),
    "fulfillment_insert_item": (
        "NUMERIC(12,2) trailing zeros stripped on RETURNING: line_total expected '199.00', got '199.0'."
    ),
    "constraint_fk_missing_user": (
        "FOREIGN KEY constraint not enforced on INSERT into orders.user_id=999999: "
        "expected sqlstate '23503', got None."
    ),
}

WORKLOAD_QUERIES: list[tuple[str, str]] = [
    (
        "row_counts",
        "SELECT 'tenants' AS tbl, COUNT(*) AS cnt FROM tenants "
        "UNION ALL SELECT 'users', COUNT(*) FROM users "
        "UNION ALL SELECT 'products', COUNT(*) FROM products "
        "UNION ALL SELECT 'orders', COUNT(*) FROM orders "
        "UNION ALL SELECT 'order_items', COUNT(*) FROM order_items "
        "UNION ALL SELECT 'invoices', COUNT(*) FROM invoices "
        "UNION ALL SELECT 'payments', COUNT(*) FROM payments "
        "UNION ALL SELECT 'ledger_entries', COUNT(*) FROM ledger_entries "
        "UNION ALL SELECT 'audit_events', COUNT(*) FROM audit_events "
        "ORDER BY tbl",
    ),
    (
        "revenue_rollup",
        "SELECT t.slug, o.status, COUNT(DISTINCT o.id) AS order_cnt, "
        "SUM(o.total_amount) AS gross_revenue, "
        "COALESCE(SUM(i.amount_due), 0.00) AS invoiced_total "
        "FROM tenants t "
        "INNER JOIN orders o ON o.tenant_id = t.id "
        "LEFT JOIN invoices i ON i.order_id = o.id "
        "GROUP BY t.slug, o.status "
        "HAVING COUNT(DISTINCT o.id) >= 3 "
        "ORDER BY t.slug, o.status",
    ),
    (
        "customer_ltv_ranking",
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
        "ROW_NUMBER() OVER (ORDER BY spend DESC, user_id ASC) AS global_rn, "
        "SUM(spend) OVER (PARTITION BY tenant_id) AS tenant_paid_total "
        "FROM user_spend "
        "ORDER BY tenant_id, spend_rank, email "
        "LIMIT 15",
    ),
    (
        "cohort_funnel",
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
        "ORDER BY t.plan",
    ),
    (
        "unpaid_invoices_reconcile",
        "SELECT i.invoice_number, i.status, i.amount_due, "
        "COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS paid_amount, "
        "i.amount_due - COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS balance "
        "FROM invoices i "
        "LEFT JOIN payments p ON p.invoice_id = i.id "
        "WHERE i.status IN ('open', 'partial') "
        "GROUP BY i.id, i.invoice_number, i.status, i.amount_due "
        "HAVING i.amount_due - COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) > 0 "
        "ORDER BY balance DESC, i.invoice_number "
        "LIMIT 15",
    ),
    (
        "orders_with_payments_exists",
        "SELECT COUNT(*) AS paid_order_cnt "
        "FROM orders o "
        "WHERE EXISTS ("
        "  SELECT 1 FROM invoices i "
        "  INNER JOIN payments p ON p.invoice_id = i.id "
        "  WHERE i.order_id = o.id AND p.status = 'succeeded'"
        ")",
    ),
    (
        "orders_without_invoices_not_exists",
        "SELECT COUNT(*) AS uninvoiced_cnt "
        "FROM orders o "
        "WHERE NOT EXISTS ("
        "  SELECT 1 FROM invoices i WHERE i.order_id = o.id"
        ")",
    ),
    (
        "double_entry_ledger_check",
        "SELECT t.slug, COUNT(l.id) AS entry_cnt, SUM(l.delta) AS net_balance "
        "FROM tenants t "
        "LEFT JOIN ledger_entries l ON l.tenant_id = t.id "
        "GROUP BY t.slug "
        "ORDER BY t.slug",
    ),
    (
        "top_products_per_tenant",
        "SELECT p.tenant_id, p.sku, p.category, p.unit_price, "
        "COALESCE((SELECT SUM(oi.line_total) FROM order_items oi WHERE oi.product_id = p.id), 0.00) AS product_rev "
        "FROM products p "
        "WHERE ("
        "  SELECT COUNT(*) FROM products p2 "
        "  WHERE p2.tenant_id = p.tenant_id AND p2.unit_price > p.unit_price"
        ") < 2 "
        "ORDER BY p.tenant_id, p.unit_price DESC, p.sku",
    ),
    (
        "fulfillment_insert_order",
        "INSERT INTO orders (id, tenant_id, user_id, order_number, status, subtotal, tax_amount, total_amount, notes, created_at) "
        "VALUES (9001, 1, 1, 'ORD-9001', 'pending', 199.00, 15.92, 214.92, 'fulfillment flow test', '2026-12-31T12:00:00Z') "
        "RETURNING id, order_number, status, total_amount",
    ),
    (
        "fulfillment_insert_item",
        "INSERT INTO order_items (id, order_id, product_id, quantity, unit_price, line_total) "
        "VALUES (9001, 9001, 1, 2, 99.50, 199.00) "
        "RETURNING id, order_id, quantity, line_total",
    ),
    (
        "fulfillment_update_stock",
        "UPDATE products SET stock_qty = stock_qty - 2 WHERE id = 1 "
        "RETURNING id, sku, stock_qty",
    ),
    (
        "fulfillment_insert_invoice",
        "INSERT INTO invoices (id, tenant_id, order_id, invoice_number, status, amount_due, issued_at, due_at) "
        "VALUES (9001, 1, 9001, 'INV-9001', 'open', 214.92, '2026-12-31T12:00:00Z', '2027-01-30T12:00:00Z') "
        "RETURNING id, invoice_number, status",
    ),
    (
        "fulfillment_payment_insert",
        "INSERT INTO payments (id, tenant_id, invoice_id, idempotency_key, method, status, amount, created_at) "
        "VALUES (9001, 1, 9001, 'idem-9001', 'card', 'pending', 214.92, '2026-12-31T12:01:00Z') "
        "RETURNING id, idempotency_key, status",
    ),
    (
        "fulfillment_payment_conflict_nothing",
        "INSERT INTO payments (id, tenant_id, invoice_id, idempotency_key, method, status, amount, created_at) "
        "VALUES (9002, 1, 9001, 'idem-9001', 'card', 'succeeded', 214.92, '2026-12-31T12:02:00Z') "
        "ON CONFLICT (idempotency_key) DO NOTHING",
    ),
    (
        "fulfillment_payment_conflict_update",
        "INSERT INTO payments (id, tenant_id, invoice_id, idempotency_key, method, status, amount, created_at) "
        "VALUES (9003, 1, 9001, 'idem-9001', 'card', 'succeeded', 214.92, '2026-12-31T12:03:00Z') "
        "ON CONFLICT (idempotency_key) DO UPDATE SET status = EXCLUDED.status, amount = EXCLUDED.amount "
        "RETURNING id, idempotency_key, status, amount",
    ),
    (
        "fulfillment_verify_payment",
        "SELECT id, idempotency_key, status, amount FROM payments WHERE invoice_id = 9001 ORDER BY id",
    ),
    (
        "constraint_dup_sku",
        "INSERT INTO products (id, tenant_id, sku, name, category, unit_price, stock_qty, is_active, created_at) "
        "VALUES (9901, 1, 'SKU-T1-01', 'Duplicate SKU', 'compute', 10.00, 5, TRUE, '2026-12-31T12:10:00Z')",
    ),
    (
        "constraint_dup_email",
        "INSERT INTO users (id, tenant_id, email, full_name, role, is_active, created_at) "
        "VALUES (9901, 1, 'user1@acme.example', 'Duplicate User', 'member', TRUE, '2026-12-31T12:10:00Z')",
    ),
    (
        "constraint_neg_price",
        "INSERT INTO products (id, tenant_id, sku, name, category, unit_price, stock_qty, is_active, created_at) "
        "VALUES (9902, 1, 'SKU-NEG-01', 'Negative Price', 'compute', -5.00, 5, TRUE, '2026-12-31T12:10:00Z')",
    ),
    (
        "constraint_zero_qty",
        "INSERT INTO order_items (id, order_id, product_id, quantity, unit_price, line_total) "
        "VALUES (9902, 9001, 2, 0, 10.00, 0.00)",
    ),
    (
        "constraint_null_required",
        "INSERT INTO tenants (id, slug, name, plan, is_active, created_at) "
        "VALUES (9901, 'null-name', NULL, 'starter', TRUE, '2026-12-31T12:10:00Z')",
    ),
    (
        "constraint_bad_status",
        "INSERT INTO orders (id, tenant_id, user_id, order_number, status, subtotal, tax_amount, total_amount, notes, created_at) "
        "VALUES (9902, 1, 1, 'ORD-BAD-1', 'bogus', 10.00, 0.80, 10.80, NULL, '2026-12-31T12:10:00Z')",
    ),
    (
        "constraint_fk_missing_user",
        "INSERT INTO orders (id, tenant_id, user_id, order_number, status, subtotal, tax_amount, total_amount, notes, created_at) "
        "VALUES (9903, 1, 999999, 'ORD-FK-1', 'pending', 10.00, 0.80, 10.80, NULL, '2026-12-31T12:10:00Z')",
    ),
]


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


def _generate_seed_data() -> tuple[list[str], dict[str, int]]:
    rng = random.Random(SEED)

    tenant_defs = [
        (1, "acme", "Acme Corp", "enterprise", True, "2025-01-05T09:00:00Z"),
        (2, "globex", "Globex Inc", "growth", True, "2025-02-10T10:30:00Z"),
        (3, "initech", "Initech LLC", "growth", True, "2025-03-14T11:15:00Z"),
        (4, "umbrella", "Umbrella Labs", "starter", True, "2025-05-01T08:00:00Z"),
        (5, "soylent", "Soylent Systems", "starter", False, "2025-06-20T14:45:00Z"),
    ]
    tenant_rows = [
        f"({tid}, {_sql_str(slug)}, {_sql_str(name)}, {_sql_str(plan)}, {_sql_bool(active)}, {_sql_str(ts)})"
        for tid, slug, name, plan, active, ts in tenant_defs
    ]
    tenant_weights = [40, 25, 18, 12, 5]
    tenant_ids = [t[0] for t in tenant_defs]
    tenant_slug = {t[0]: t[1] for t in tenant_defs}

    # 40 users skewed across tenants
    user_rows: list[str] = []
    users_by_tenant: dict[int, list[int]] = {tid: [] for tid in tenant_ids}
    roles = ["owner", "admin", "member", "billing"]
    uid = 0
    user_alloc = [14, 10, 7, 5, 4]
    for tid, count in zip(tenant_ids, user_alloc):
        for j in range(1, count + 1):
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

    # 30 products (6 per tenant)
    categories = ["compute", "storage", "addon", "support"]
    product_rows: list[str] = []
    products_by_tenant: dict[int, list[tuple[int, Decimal]]] = {tid: [] for tid in tenant_ids}
    pid = 0
    for tid in tenant_ids:
        for j in range(1, 7):
            pid += 1
            sku = f"SKU-T{tid}-{j:02d}"
            cat = categories[(j - 1) % len(categories)]
            price = _money(rng.choice([19.00, 49.00, 99.50, 149.00, 299.00, 499.00, 799.00]))
            stock = rng.randint(25, 500)
            name = f"{cat.title()} Tier {j} ({tenant_slug[tid]})"
            active = rng.random() > 0.08
            ts = f"2025-07-{(pid % 28) + 1:02d}T10:00:00Z"
            products_by_tenant[tid].append((pid, price))
            product_rows.append(
                f"({pid}, {tid}, {_sql_str(sku)}, {_sql_str(name)}, {_sql_str(cat)}, {price}, {stock}, {_sql_bool(active)}, {_sql_str(ts)})"
            )

    # 120 orders + ~300 order_items
    order_rows: list[str] = []
    item_rows: list[str] = []
    orders_meta: list[tuple[int, int, int, str, Decimal, str]] = []
    statuses = ["pending", "paid", "fulfilled", "cancelled", "refunded"]
    status_weights = [18, 28, 34, 12, 8]
    oi_id = 0
    for oid in range(1, 121):
        tid = rng.choices(tenant_ids, weights=tenant_weights, k=1)[0]
        user_id = rng.choice(users_by_tenant[tid])
        status = rng.choices(statuses, weights=status_weights, k=1)[0]
        k_items = rng.choices([1, 2, 3, 4], weights=[20, 35, 30, 15], k=1)[0]
        chosen_products = rng.sample(products_by_tenant[tid], k=min(k_items, len(products_by_tenant[tid])))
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
        order_num = f"ORD-{oid:04d}"
        orders_meta.append((oid, tid, user_id, status, total, ts))
        order_rows.append(
            f"({oid}, {tid}, {user_id}, {_sql_str(order_num)}, {_sql_str(status)}, {subtotal}, {tax}, {total}, {_sql_str(notes)}, {_sql_str(ts)})"
        )

    # 90 invoices (first 90 non-cancelled orders, falling back to first 90 if needed)
    invoice_rows: list[str] = []
    payment_rows: list[str] = []
    ledger_rows: list[str] = []
    audit_rows: list[str] = []

    inv_candidates = [m for m in orders_meta if m[3] != "cancelled"][:90]
    if len(inv_candidates) < 90:
        seen = {m[0] for m in inv_candidates}
        inv_candidates.extend([m for m in orders_meta if m[0] not in seen][: 90 - len(inv_candidates)])

    pay_id = 0
    led_id = 0
    aud_id = 0
    methods = ["card", "ach", "wire", "credit"]
    for inv_id, (oid, tid, user_id, o_status, total, ts) in enumerate(inv_candidates, start=1):
        if o_status in ("paid", "fulfilled"):
            inv_status = "paid"
        elif o_status == "pending":
            inv_status = rng.choice(["open", "partial", "draft"])
        elif o_status == "refunded":
            inv_status = "void"
        else:
            inv_status = "open"
        inv_num = f"INV-{inv_id:04d}"
        due_ts = ts.replace("15:00Z", "59:00Z")
        invoice_rows.append(
            f"({inv_id}, {tid}, {oid}, {_sql_str(inv_num)}, {_sql_str(inv_status)}, {total}, {_sql_str(ts)}, {_sql_str(due_ts)})"
        )

        # Payments & balanced double-entry ledger entries
        if inv_status == "paid":
            pay_id += 1
            method = rng.choice(methods)
            idem = f"idem-inv-{inv_id:04d}-1"
            payment_rows.append(
                f"({pay_id}, {tid}, {inv_id}, {_sql_str(idem)}, {_sql_str(method)}, 'succeeded', {total}, {_sql_str(ts)})"
            )
            grp = f"pay-{pay_id:04d}"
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
            idem = f"idem-inv-{inv_id:04d}-p"
            payment_rows.append(
                f"({pay_id}, {tid}, {inv_id}, {_sql_str(idem)}, 'card', 'succeeded', {part}, {_sql_str(ts)})"
            )
            grp = f"pay-{pay_id:04d}"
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
            idem = f"idem-inv-{inv_id:04d}-r"
            payment_rows.append(
                f"({pay_id}, {tid}, {inv_id}, {_sql_str(idem)}, 'card', 'refunded', {total}, {_sql_str(ts)})"
            )
            grp = f"ref-{pay_id:04d}"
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
            idem = f"idem-inv-{inv_id:04d}-f"
            payment_rows.append(
                f"({pay_id}, {tid}, {inv_id}, {_sql_str(idem)}, 'card', 'failed', {total}, {_sql_str(ts)})"
            )

        # Audit event per invoice
        aud_id += 1
        actor = "NULL" if inv_id % 7 == 0 else str(user_id)
        detail = None if inv_id % 4 == 0 else f"invoice {inv_num} ({inv_status})"
        audit_rows.append(
            f"({aud_id}, {tid}, {actor}, 'invoice', {inv_id}, 'issued', {_sql_str(detail)}, {_sql_str(ts)})"
        )

    # Extra audit events for first 60 orders to hit ~150 total audit_events
    for oid, tid, user_id, o_status, _total, ts in orders_meta[:60]:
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
    return stmts, counts


def build_session_sql() -> tuple[list[str], dict[str, int], int]:
    schema_stmts = _load_schema_statements()
    seed_stmts, counts = _generate_seed_data()
    query_stmts = [sql for _name, sql in WORKLOAD_QUERIES]
    query_offset = len(schema_stmts) + len(seed_stmts)
    return schema_stmts + seed_stmts + query_stmts, counts, query_offset


def _diff_step(exp: dict[str, Any], act: dict[str, Any]) -> list[str]:
    diffs: list[str] = []
    for field in ("columns", "rows", "sqlstate", "tx_status"):
        if act.get(field) != exp.get(field):
            diffs.append(f"{field}: expected {exp.get(field)!r}, got {act.get(field)!r}")
    return diffs


def _format_summary(
    expected_steps: list[dict[str, Any]],
    actual_steps: list[dict[str, Any]],
    query_offset: int,
) -> str:
    lines: list[str] = []
    passed = 0
    for q_idx, (name, _sql) in enumerate(WORKLOAD_QUERIES):
        step_idx = query_offset + q_idx
        exp = expected_steps[step_idx]
        act = actual_steps[step_idx]
        diffs = _diff_step(exp, act)
        if not diffs:
            passed += 1
            status = "PASS"
        elif name in KNOWN_DIVERGENCES:
            status = "XFAIL"
        else:
            status = "FAIL"
        lines.append(f"{q_idx:02d}  {status:5s}  {name}")
        if diffs:
            lines.append(f"           diff: {'; '.join(diffs)}")
    total = len(WORKLOAD_QUERIES)
    sep = "-" * 78
    return "\n".join(["", sep, f"PG 17.12 e-commerce workload parity: {passed}/{total} exact matches", sep, *lines, sep])


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestPgEcommerceWorkload(unittest.TestCase):
    expected_steps: list[dict[str, Any]] = []
    actual_steps: list[dict[str, Any]] = []
    query_offset: int = 0
    table_counts: dict[str, int] = {}
    _srv: subprocess.Popen[bytes] | None = None
    _port: int = 0
    _tmp: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        session_sql, counts, query_offset = build_session_sql()
        cls.table_counts = counts
        cls.query_offset = query_offset

        with GOLDEN_PATH.open("r", encoding="utf-8") as fh:
            golden = json.load(fh)
        cls.expected_steps = golden["steps"]

        actual_sha = pg_oracle._compute_input_sha256(session_sql)
        if golden.get("input_sha256") != actual_sha:
            raise AssertionError(
                f"input_sha256 mismatch: recorded={golden.get('input_sha256')} computed={actual_sha}"
            )

        base_tmp = os.environ.get("TMPDIR") or tempfile.gettempdir()
        cls._tmp = tempfile.mkdtemp(prefix="asql-ecom-", dir=base_tmp)
        db_path = os.path.join(cls._tmp, "ecommerce.db")
        cls._srv, cls._port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, db_path
        )
        client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            cls._port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            cls.actual_steps = [client.simple_query(sql) for sql in session_sql]
        finally:
            client.close()

        print(f"\nSeeded table row counts: {counts}")
        print(_format_summary(cls.expected_steps, cls.actual_steps, cls.query_offset))

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._srv is not None:
            cls._srv.terminate()
            try:
                cls._srv.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls._srv.kill()
            if cls._srv.stdout is not None:
                cls._srv.stdout.close()
            if cls._srv.stderr is not None:
                cls._srv.stderr.close()
            cls._srv = None
        if cls._tmp:
            shutil.rmtree(cls._tmp, ignore_errors=True)
            cls._tmp = ""

    def _assert_query_matches(self, name: str) -> None:
        q_idx = next(i for i, (n, _s) in enumerate(WORKLOAD_QUERIES) if n == name)
        step_idx = self.query_offset + q_idx
        diffs = _diff_step(self.expected_steps[step_idx], self.actual_steps[step_idx])
        self.assertEqual(diffs, [], f"{name} diverged from PG 17.12: {'; '.join(diffs)}")

    def test_ddl_and_seed_succeeded(self) -> None:
        errors = [
            (i, step["sql"][:80], step["sqlstate"], step.get("error_message"))
            for i, step in enumerate(self.actual_steps[: self.query_offset])
            if step["sqlstate"] is not None
        ]
        self.assertEqual(errors, [], f"DDL/seed errors: {errors}")

    def test_concurrent_mixed_activity(self) -> None:
        """Multiple pgwire sessions reading & writing simultaneously with zero errors."""
        def _reader(worker_id: int) -> int:
            c = pg_oracle.PgWireClient(
                pg_oracle.PG_DEFAULT_HOST,
                self._port,
                user=pg_oracle.PG_DEFAULT_USER,
                database=pg_oracle.PG_DEFAULT_DB,
            )
            try:
                for _ in range(5):
                    r1 = c.simple_query("SELECT COUNT(*) FROM audit_events")
                    if r1["sqlstate"] is not None:
                        raise AssertionError(f"reader {worker_id} audit count failed: {r1}")
                    r2 = c.simple_query("SELECT tenant_id, SUM(delta) FROM ledger_entries GROUP BY tenant_id ORDER BY tenant_id")
                    if r2["sqlstate"] is not None:
                        raise AssertionError(f"reader {worker_id} ledger sum failed: {r2}")
                return 10
            finally:
                c.close()

        def _writer(worker_id: int) -> int:
            c = pg_oracle.PgWireClient(
                pg_oracle.PG_DEFAULT_HOST,
                self._port,
                user=pg_oracle.PG_DEFAULT_USER,
                database=pg_oracle.PG_DEFAULT_DB,
            )
            try:
                written = 0
                for j in range(10):
                    eid = 20000 + worker_id * 100 + j
                    res = c.simple_query(
                        f"INSERT INTO audit_events (id, tenant_id, actor_user_id, entity_type, entity_id, action, detail, created_at) "
                        f"VALUES ({eid}, 1, 1, 'concurrent', {eid}, 'smoke', 'w{worker_id}-{j}', '2026-12-31T13:00:00Z')"
                    )
                    if res["sqlstate"] is not None:
                        raise AssertionError(f"writer {worker_id} insert {eid} failed: {res}")
                    written += 1
                return written
            finally:
                c.close()

        with concurrent.futures.ThreadPoolExecutor(max_workers=4) as pool:
            futs = [pool.submit(_reader, 1), pool.submit(_reader, 2), pool.submit(_writer, 1), pool.submit(_writer, 2)]
            results = [f.result(timeout=30) for f in futs]

        self.assertEqual(results, [10, 10, 10, 10])

        c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self._port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            res = c.simple_query("SELECT COUNT(*) FROM audit_events WHERE entity_type = 'concurrent'")
            self.assertIsNone(res["sqlstate"], res)
            self.assertEqual(res["rows"], [["20"]])
        finally:
            c.close()


def _attach_query_tests() -> None:
    for name, _sql in WORKLOAD_QUERIES:
        def _make(qname: str):
            def _test(self: TestPgEcommerceWorkload) -> None:
                self._assert_query_matches(qname)
            return _test
        fn = _make(name)
        fn.__name__ = f"test_q_{name}"
        if name in KNOWN_DIVERGENCES:
            fn = unittest.expectedFailure(fn)
        setattr(TestPgEcommerceWorkload, fn.__name__, fn)


_attach_query_tests()


def main() -> int:
    parser = argparse.ArgumentParser(description="Generate or run PG 17.12 e-commerce workload test")
    parser.add_argument("--generate", action="store_true", help="Regenerate ecommerce_golden.json from PG")
    parser.add_argument("--pg-bin", default="", help="Path to PostgreSQL bin directory")
    parser.add_argument("--out", default=str(GOLDEN_PATH), help="Output golden JSON path")
    args, rest = parser.parse_known_args()

    if args.generate:
        if not args.pg_bin:
            parser.error("--pg-bin is required with --generate")
        session_sql, counts, _offset = build_session_sql()
        print(f"Generating golden JSON with {len(session_sql)} statements; counts={counts}")
        pg_oracle.generate_golden(args.pg_bin, args.out, sql_statements=session_sql)
        return 0

    unittest.main(argv=[sys.argv[0], *rest])
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
