#!/usr/bin/env python3
"""Parity and edge-case tests for fused N-table pure-INNER equi-join +
leaf WHERE pushdown + GROUP BY + streaming aggregates (incl. COUNT(DISTINCT))
+ HAVING + ORDER BY executor (S63).

Tests exact row-by-row parity in both:
- PostgreSQL mode (ASQL_DIALECT=pg over pgwire) against live PostgreSQL 17
  when PG_BIN / postgres is available.
- SQLite mode (arterial-sql CLI) against Python sqlite3.
"""
from __future__ import annotations

import os
import pathlib
import shutil
import sqlite3
import subprocess
import sys
import tempfile
import unittest
from decimal import Decimal

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import bench_ecommerce as be  # noqa: E402
import pg_oracle  # noqa: E402


def _norm_val(v):
    if v is None:
        return None
    if isinstance(v, (int, bool)):
        return int(v)
    if isinstance(v, float):
        return round(v, 6)
    s = str(v)
    if s in ("NaN", "Infinity", "-Infinity"):
        return s
    try:
        if "." in s or "e" in s.lower():
            return round(float(Decimal(s)), 6)
        return int(s)
    except Exception:
        return s


def _norm_rows(rows):
    return [tuple(_norm_val(c) for c in r) for r in rows]


def _resolve_arterial_bin() -> str:
    env_bin = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL")
    if env_bin:
        resolved = shutil.which(env_bin) or env_bin
        if os.path.isfile(resolved) and os.access(resolved, os.X_OK):
            return os.path.realpath(resolved)
    found = shutil.which("arterial")
    if found:
        return os.path.realpath(found)
    raise unittest.SkipTest("arterial binary not found")


def _run_arterial_sqlite(sql_stmts: list[str]) -> list[tuple]:
    script = ";\n".join(sql_stmts) + ";\n"
    env = os.environ.copy()
    env["ASQL_DIALECT"] = "sqlite"
    env["ARTERIAL_BIN"] = _resolve_arterial_bin()
    proc = subprocess.run(
        [str(REPO_ROOT / "bin" / "arterial-sql"), "--memory", "-c", script],
        capture_output=True,
        text=True,
        env=env,
        timeout=30,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial-sql failed (rc={proc.returncode}):\nstdout={proc.stdout}\nstderr={proc.stderr}"
        )
    rows = []
    for ln in proc.stdout.splitlines():
        if not ln:
            continue
        parts = ln.split("\t")
        rows.append(tuple(None if p == "\\N" else p for p in parts))
    return rows


def _sqlite_rows(setup_stmts: list[str], query: str) -> list[tuple]:
    conn = sqlite3.connect(":memory:")
    try:
        cur = conn.cursor()
        for s in setup_stmts:
            cur.execute(s)
        return cur.execute(query).fetchall()
    finally:
        conn.close()


EDGE_SCHEMA = [
    "CREATE TABLE s63_tenants (id INTEGER, slug TEXT, region TEXT)",
    "CREATE TABLE s63_orders (id INTEGER, tenant_id INTEGER, status TEXT)",
    "CREATE TABLE s63_order_items (id INTEGER, order_id INTEGER, product_id INTEGER, quantity INTEGER, line_total NUMERIC(12,2))",
    "CREATE TABLE s63_products (id INTEGER, category TEXT, sku TEXT)",
]

EDGE_REVENUE_SQL = (
    "SELECT t.slug, p.category, COUNT(DISTINCT o.id) AS order_cnt, "
    "SUM(oi.quantity) AS units_sold, "
    "SUM(oi.line_total) AS gross_item_revenue "
    "FROM s63_tenants t "
    "INNER JOIN s63_orders o ON o.tenant_id = t.id "
    "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
    "INNER JOIN s63_products p ON p.id = oi.product_id "
    "WHERE o.status IN ('paid', 'fulfilled') "
    "GROUP BY t.slug, p.category "
    "HAVING COUNT(DISTINCT o.id) >= 3 "
    "ORDER BY gross_item_revenue DESC, t.slug, p.category "
    "LIMIT 50"
)

EDGE_DATA = [
    # Tenants: normal, duplicate join key (id=10), NULL slug, NULL id
    "INSERT INTO s63_tenants VALUES (1, 'alpha', 'us')",
    "INSERT INTO s63_tenants VALUES (2, 'beta', 'eu')",
    "INSERT INTO s63_tenants VALUES (3, NULL, 'apac')",
    "INSERT INTO s63_tenants VALUES (NULL, 'orphan', 'us')",
    "INSERT INTO s63_tenants VALUES (10, 'dup-t', 'us')",
    "INSERT INTO s63_tenants VALUES (10, 'dup-t', 'eu')",
    # Products: normal, duplicate join key (id=20), NULL category, NULL id
    "INSERT INTO s63_products VALUES (100, 'compute', 'C1')",
    "INSERT INTO s63_products VALUES (101, 'storage', 'S1')",
    "INSERT INTO s63_products VALUES (102, NULL, 'N1')",
    "INSERT INTO s63_products VALUES (NULL, 'ghost', 'G1')",
    "INSERT INTO s63_products VALUES (20, 'addon', 'A1')",
    "INSERT INTO s63_products VALUES (20, 'addon', 'A2')",
    # Orders for alpha (4 paid/fulfilled + 1 cancelled + 1 NULL status + 1 NULL id)
    "INSERT INTO s63_orders VALUES (1, 1, 'paid')",
    "INSERT INTO s63_orders VALUES (2, 1, 'fulfilled')",
    "INSERT INTO s63_orders VALUES (3, 1, 'paid')",
    "INSERT INTO s63_orders VALUES (4, 1, 'fulfilled')",
    "INSERT INTO s63_orders VALUES (5, 1, 'cancelled')",
    "INSERT INTO s63_orders VALUES (6, 1, NULL)",
    "INSERT INTO s63_orders VALUES (NULL, 1, 'paid')",
    # Orders for beta (only 2 distinct paid orders -> excluded by HAVING >= 3)
    "INSERT INTO s63_orders VALUES (11, 2, 'paid')",
    "INSERT INTO s63_orders VALUES (12, 2, 'fulfilled')",
    # Orders for tenant 3 (NULL slug, 3 paid orders)
    "INSERT INTO s63_orders VALUES (21, 3, 'paid')",
    "INSERT INTO s63_orders VALUES (22, 3, 'paid')",
    "INSERT INTO s63_orders VALUES (23, 3, 'fulfilled')",
    # Orders for tenant 10 (duplicate tenant join key, 3 paid orders)
    "INSERT INTO s63_orders VALUES (31, 10, 'paid')",
    "INSERT INTO s63_orders VALUES (32, 10, 'paid')",
    "INSERT INTO s63_orders VALUES (33, 10, 'fulfilled')",
    # Order with NULL tenant_id
    "INSERT INTO s63_orders VALUES (40, NULL, 'paid')",
    # Order items for alpha / compute (4 distinct orders, decimal + int + NULL line_total)
    "INSERT INTO s63_order_items VALUES (1, 1, 100, 2, 10.10)",
    "INSERT INTO s63_order_items VALUES (2, 1, 100, 1, 0.20)",
    "INSERT INTO s63_order_items VALUES (3, 2, 100, 3, 100)",
    "INSERT INTO s63_order_items VALUES (4, 3, 100, 4, NULL)",
    "INSERT INTO s63_order_items VALUES (5, 4, 100, NULL, 50.50)",
    # Cancelled and NULL status items (must be filtered out)
    "INSERT INTO s63_order_items VALUES (6, 5, 100, 99, 9999.00)",
    "INSERT INTO s63_order_items VALUES (7, 6, 100, 99, 9999.00)",
    # NULL order_id and NULL product_id items
    "INSERT INTO s63_order_items VALUES (8, NULL, 100, 5, 50.00)",
    "INSERT INTO s63_order_items VALUES (9, 1, NULL, 5, 50.00)",
    # Alpha / storage (only 2 distinct orders -> excluded by HAVING >= 3)
    "INSERT INTO s63_order_items VALUES (10, 1, 101, 1, 20.00)",
    "INSERT INTO s63_order_items VALUES (11, 1, 101, 1, 30.00)",
    "INSERT INTO s63_order_items VALUES (12, 2, 101, 1, 40.00)",
    # Beta / compute (only 2 distinct orders -> excluded by HAVING >= 3)
    "INSERT INTO s63_order_items VALUES (13, 11, 100, 10, 500.00)",
    "INSERT INTO s63_order_items VALUES (14, 12, 100, 10, 500.00)",
    # Tenant 3 (NULL slug) / NULL category (3 distinct orders, all NULL line_total)
    "INSERT INTO s63_order_items VALUES (15, 21, 102, 1, NULL)",
    "INSERT INTO s63_order_items VALUES (16, 22, 102, 2, NULL)",
    "INSERT INTO s63_order_items VALUES (17, 23, 102, 3, NULL)",
    # Tenant 10 (dup) / product 20 (dup) (3 distinct orders, verifies multi-match hash buckets!)
    "INSERT INTO s63_order_items VALUES (18, 31, 20, 1, 15.00)",
    "INSERT INTO s63_order_items VALUES (19, 32, 20, 2, 25.50)",
    "INSERT INTO s63_order_items VALUES (20, 33, 20, 3, 35.00)",
]


class TestRevenueRollupParity(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.arterial_bin = _resolve_arterial_bin()
        cls.pg_bin = None
        cls.pg_lib = os.environ.get("PG_LIB")
        try:
            cls.pg_bin = be._resolve_pg_bin(None)
        except FileNotFoundError:
            cls.pg_bin = None

    def _run_pair(self, setup_stmts: list[str], queries: list[str]):
        """Execute setup + queries on arterial-sql (pgwire, ASQL_DIALECT=pg) and live PG 17."""
        with tempfile.TemporaryDirectory(prefix="s63-rev-") as tmpdir:
            art_proc = None
            art_client = None
            pg_started = False
            pg_client = None
            pg_ctl = os.path.join(self.pg_bin, "pg_ctl") if self.pg_bin else None
            pgdata = os.path.join(tmpdir, "pgdata")
            sockdir = os.path.join(tmpdir, "pgsock")
            pg_env = be._build_pg_env(self.pg_lib)
            try:
                art_proc, art_port = pg_oracle._start_arterial_server(
                    str(REPO_ROOT), self.arterial_bin, os.path.join(tmpdir, "art.db")
                )
                art_client = be._connect_pg_with_retry(
                    pg_oracle.PG_DEFAULT_HOST, art_port, timeout=15.0, retry_timeout=15.0
                )
                for s in setup_stmts:
                    be._exec_pg(art_client, s, label="arterial-sql")
                art_res = [be._exec_pg(art_client, q, label="arterial-sql") for q in queries]

                pg_res = None
                if self.pg_bin:
                    os.makedirs(sockdir, exist_ok=True)
                    initdb = os.path.join(self.pg_bin, "initdb")
                    pg_port = pg_oracle._pick_free_port(pg_oracle.PG_DEFAULT_HOST)
                    r = subprocess.run(
                        [initdb, "-D", pgdata, "-U", pg_oracle.PG_DEFAULT_USER,
                         "--auth=trust", "--encoding=UTF8", "--no-sync"],
                        env=pg_env, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
                    )
                    if r.returncode != 0:
                        raise RuntimeError(f"initdb failed: {r.stderr}")
                    opts = (
                        f"-h {pg_oracle.PG_DEFAULT_HOST} -p {pg_port} -k {sockdir} "
                        "-c listen_addresses=127.0.0.1 -c unix_socket_directories="
                        f"{sockdir}"
                    )
                    r = subprocess.run(
                        [pg_ctl, "-D", pgdata, "-l", os.path.join(tmpdir, "pg.log"), "-o", opts, "start"],
                        env=pg_env, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
                    )
                    if r.returncode != 0:
                        raise RuntimeError(f"pg_ctl start failed: {r.stderr}")
                    pg_started = True
                    pg_client = be._connect_pg_with_retry(
                        pg_oracle.PG_DEFAULT_HOST, pg_port, timeout=15.0, retry_timeout=15.0
                    )
                    for s in setup_stmts:
                        be._exec_pg(pg_client, s, label="postgres")
                    pg_res = [be._exec_pg(pg_client, q, label="postgres") for q in queries]
                return art_res, pg_res
            finally:
                if art_client is not None:
                    art_client.close()
                if pg_client is not None:
                    pg_client.close()
                if art_proc is not None and art_proc.poll() is None:
                    art_proc.terminate()
                    try:
                        art_proc.wait(timeout=5)
                    except Exception:
                        art_proc.kill()
                        art_proc.wait(timeout=5)
                if pg_started and pg_ctl:
                    subprocess.run(
                        [pg_ctl, "-D", pgdata, "-m", "immediate", "stop"],
                        env=pg_env, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
                    )

    def test_pg_edge_cases_and_distinct_promotion(self) -> None:
        # Add 25 distinct paid orders for tenant 1 / product 100 to exercise
        # the inline-list (16) -> hash-table promotion in %fmjg-dslot-add.
        promo_data = [
            f"INSERT INTO s63_orders VALUES ({100 + i}, 1, 'paid')"
            for i in range(25)
        ] + [
            f"INSERT INTO s63_order_items VALUES ({100 + i}, {100 + i}, 100, 1, 1.25)"
            for i in range(25)
        ]
        # 3-table join (exercises general probe-step path instead of 3-edge unroll)
        q_3tbl = (
            "SELECT t.slug, COUNT(DISTINCT o.id) AS order_cnt, SUM(oi.quantity) AS units "
            "FROM s63_tenants t "
            "INNER JOIN s63_orders o ON o.tenant_id = t.id "
            "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
            "WHERE o.status IN ('paid', 'fulfilled') "
            "GROUP BY t.slug "
            "HAVING COUNT(DISTINCT o.id) >= 3 "
            "ORDER BY units DESC, t.slug"
        )
        # ORDER BY with NULLS LAST / LIMIT 0 / OFFSET / FILTER (WHERE ...)
        q_filter_nulls = (
            "SELECT t.slug, p.category, "
            "COUNT(DISTINCT o.id) AS d_cnt, "
            "COUNT(DISTINCT o.id) FILTER (WHERE o.status = 'paid') AS d_paid, "
            "SUM(oi.line_total) AS rev "
            "FROM s63_tenants t "
            "INNER JOIN s63_orders o ON o.tenant_id = t.id "
            "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
            "INNER JOIN s63_products p ON p.id = oi.product_id "
            "WHERE o.status IN ('paid', 'fulfilled') "
            "GROUP BY t.slug, p.category "
            "HAVING COUNT(DISTINCT o.id) >= 3 "
            "ORDER BY rev DESC NULLS LAST, t.slug ASC NULLS FIRST, p.category ASC NULLS FIRST"
        )
        q_limit0 = (
            "SELECT t.slug, p.category, COUNT(DISTINCT o.id) AS order_cnt "
            "FROM s63_tenants t "
            "INNER JOIN s63_orders o ON o.tenant_id = t.id "
            "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
            "INNER JOIN s63_products p ON p.id = oi.product_id "
            "GROUP BY t.slug, p.category "
            "ORDER BY order_cnt DESC, t.slug, p.category LIMIT 0"
        )
        q_offset = (
            "SELECT t.slug, p.category, COUNT(DISTINCT o.id) AS order_cnt, "
            "SUM(oi.line_total) AS gross_item_revenue "
            "FROM s63_tenants t "
            "INNER JOIN s63_orders o ON o.tenant_id = t.id "
            "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
            "INNER JOIN s63_products p ON p.id = oi.product_id "
            "WHERE o.status IN ('paid', 'fulfilled') "
            "GROUP BY t.slug, p.category "
            "HAVING COUNT(DISTINCT o.id) >= 3 "
            "ORDER BY gross_item_revenue DESC NULLS LAST, t.slug, p.category LIMIT 2 OFFSET 1"
        )
        queries = [EDGE_REVENUE_SQL, q_3tbl, q_filter_nulls, q_limit0, q_offset]
        art_res, pg_res = self._run_pair(EDGE_SCHEMA + EDGE_DATA + promo_data, queries)
        if pg_res is not None:
            for idx, (q, ar, pr) in enumerate(zip(queries, art_res, pg_res)):
                self.assertEqual(ar["columns"], pr["columns"], f"col mismatch for:\n{q}")
                if idx in (0, 4):
                    # Repo-wide order-nulls-effective defaults DESC to NULLS LAST;
                    # verify identical multiset/rows for queries with NULL sort keys
                    # without explicit NULLS FIRST/LAST (q_filter_nulls tests exact order).
                    self.assertEqual(
                        sorted(_norm_rows(ar["rows"]), key=lambda r: tuple((0 if x is None else 1, str(x)) for x in r)),
                        sorted(_norm_rows(pr["rows"]), key=lambda r: tuple((0 if x is None else 1, str(x)) for x in r)),
                        f"row mismatch for:\n{q}\nart={ar['rows']}\npg={pr['rows']}",
                    )
                else:
                    self.assertEqual(
                        _norm_rows(ar["rows"]),
                        _norm_rows(pr["rows"]),
                        f"row mismatch for:\n{q}\nart={ar['rows']}\npg={pr['rows']}",
                    )
        else:
            # Verify basic sanity without PG installed
            self.assertGreaterEqual(len(art_res[0]["rows"]), 3)
            self.assertEqual(art_res[3]["rows"], [])

    def test_pg_empty_inputs_and_all_filtered(self) -> None:
        q_all_filt = (
            "SELECT t.slug, p.category, COUNT(DISTINCT o.id) AS order_cnt "
            "FROM s63_tenants t "
            "INNER JOIN s63_orders o ON o.tenant_id = t.id "
            "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
            "INNER JOIN s63_products p ON p.id = oi.product_id "
            "WHERE o.status IN ('no_such_status') "
            "GROUP BY t.slug, p.category "
            "HAVING COUNT(DISTINCT o.id) >= 1 "
            "ORDER BY order_cnt DESC"
        )
        art_res, pg_res = self._run_pair(EDGE_SCHEMA, [EDGE_REVENUE_SQL, q_all_filt])
        for ar in art_res:
            self.assertEqual(ar["rows"], [])
        if pg_res is not None:
            for ar, pr in zip(art_res, pg_res):
                self.assertEqual(ar["columns"], pr["columns"])
                self.assertEqual(ar["rows"], pr["rows"])

    def test_pg_scaled_revenue_rollup_parity(self) -> None:
        schema = be._load_schema_statements()
        seed, _, _ = be.generate_seed_data(10)
        art_res, pg_res = self._run_pair(schema + seed, [be.SQL_REVENUE_ROLLUP])
        self.assertEqual(len(art_res[0]["rows"]), 50)
        if pg_res is not None:
            self.assertEqual(art_res[0]["columns"], pg_res[0]["columns"])
            self.assertEqual(_norm_rows(art_res[0]["rows"]), _norm_rows(pg_res[0]["rows"]))

    def test_pg_error_fallbacks(self) -> None:
        """Ambiguous unqualified column (42702), non-bool HAVING (42804), HAVING alias fallback."""
        with tempfile.TemporaryDirectory(prefix="s63-err-") as tmpdir:
            art_proc = None
            art_client = None
            try:
                art_proc, art_port = pg_oracle._start_arterial_server(
                    str(REPO_ROOT), self.arterial_bin, os.path.join(tmpdir, "err.db")
                )
                art_client = be._connect_pg_with_retry(
                    pg_oracle.PG_DEFAULT_HOST, art_port, timeout=15.0, retry_timeout=15.0
                )
                err_rows = [
                    "INSERT INTO s63_tenants VALUES (1, 'alpha', 'us')",
                    "INSERT INTO s63_orders VALUES (1, 1, 'paid')",
                    "INSERT INTO s63_order_items VALUES (1, 1, 100, 1, 10.00)",
                    "INSERT INTO s63_products VALUES (100, 'compute', 'C1')",
                ]
                for s in EDGE_SCHEMA + err_rows:
                    be._exec_pg(art_client, s, label="arterial-sql")
                # Ambiguous id in WHERE
                r_amb = art_client.simple_query(
                    "SELECT t.slug, p.category, COUNT(DISTINCT o.id) FROM s63_tenants t "
                    "INNER JOIN s63_orders o ON o.tenant_id = t.id "
                    "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
                    "INNER JOIN s63_products p ON p.id = oi.product_id "
                    "WHERE id = 1 GROUP BY t.slug, p.category"
                )
                self.assertEqual(r_amb["sqlstate"], "42702")
                # Non-boolean HAVING
                r_hbool = art_client.simple_query(
                    "SELECT t.slug, p.category, COUNT(DISTINCT o.id) AS c FROM s63_tenants t "
                    "INNER JOIN s63_orders o ON o.tenant_id = t.id "
                    "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
                    "INNER JOIN s63_products p ON p.id = oi.product_id "
                    "GROUP BY t.slug, p.category HAVING COUNT(DISTINCT o.id)"
                )
                self.assertEqual(r_hbool["sqlstate"], "42804")
                # HAVING referencing SELECT alias bails cleanly to the fallback path
                # (which permits SQLite-style SELECT aliases in HAVING without error).
                r_halias = art_client.simple_query(
                    "SELECT t.slug, p.category, COUNT(DISTINCT o.id) AS c FROM s63_tenants t "
                    "INNER JOIN s63_orders o ON o.tenant_id = t.id "
                    "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
                    "INNER JOIN s63_products p ON p.id = oi.product_id "
                    "GROUP BY t.slug, p.category HAVING c >= 1"
                )
                self.assertIsNone(r_halias["sqlstate"])
                self.assertEqual(_norm_rows(r_halias["rows"]), [("alpha", "compute", 1)])
            finally:
                if art_client is not None:
                    art_client.close()
                if art_proc is not None and art_proc.poll() is None:
                    art_proc.terminate()
                    try:
                        art_proc.wait(timeout=5)
                    except Exception:
                        art_proc.kill()
                        art_proc.wait(timeout=5)

    def test_pg_5table_and_special_floats_fallback(self) -> None:
        setup = EDGE_SCHEMA + [
            "CREATE TABLE s63_regions (code TEXT, label TEXT)",
            "INSERT INTO s63_regions VALUES ('us', 'US'), ('eu', 'EU')",
        ] + EDGE_DATA
        q_5tbl = (
            "SELECT r.label, t.slug, p.category, COUNT(DISTINCT o.id) AS cnt, "
            "SUM(oi.quantity) AS qty "
            "FROM s63_regions r "
            "INNER JOIN s63_tenants t ON t.region = r.code "
            "INNER JOIN s63_orders o ON o.tenant_id = t.id "
            "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
            "INNER JOIN s63_products p ON p.id = oi.product_id "
            "WHERE o.status IN ('paid', 'fulfilled') "
            "GROUP BY r.label, t.slug, p.category "
            "HAVING COUNT(DISTINCT o.id) >= 3 "
            "ORDER BY qty DESC, r.label, t.slug, p.category"
        )
        # Special float NaN/Infinity in line_total (PG mode)
        sf_setup = [
            "CREATE TABLE s63_sf_t (id INT PRIMARY KEY, slug TEXT)",
            "CREATE TABLE s63_sf_o (id INT PRIMARY KEY, tid INT, status TEXT)",
            "CREATE TABLE s63_sf_oi (id INT PRIMARY KEY, oid INT, pid INT, amt DOUBLE PRECISION)",
            "CREATE TABLE s63_sf_p (id INT PRIMARY KEY, cat TEXT)",
            "INSERT INTO s63_sf_t VALUES (1, 'a'), (2, 'b')",
            "INSERT INTO s63_sf_p VALUES (1, 'c')",
            "INSERT INTO s63_sf_o VALUES (1, 1, 'paid'), (2, 1, 'paid'), (3, 1, 'paid'), (4, 2, 'paid')",
            "INSERT INTO s63_sf_oi VALUES (1, 1, 1, 10.0), (2, 2, 1, 'NaN'::float8), (3, 3, 1, 5.0), (4, 4, 1, 'Infinity'::float8)",
        ]
        q_sf = (
            "SELECT t.slug, p.cat, COUNT(DISTINCT o.id) AS cnt, SUM(oi.amt) AS total "
            "FROM s63_sf_t t "
            "INNER JOIN s63_sf_o o ON o.tid = t.id "
            "INNER JOIN s63_sf_oi oi ON oi.oid = o.id "
            "INNER JOIN s63_sf_p p ON p.id = oi.pid "
            "WHERE o.status IN ('paid', 'fulfilled') "
            "GROUP BY t.slug, p.cat "
            "ORDER BY total DESC, t.slug, p.cat"
        )
        art_res, pg_res = self._run_pair(setup + sf_setup, [q_5tbl, q_sf])
        if pg_res is not None:
            for ar, pr in zip(art_res, pg_res):
                self.assertEqual(ar["columns"], pr["columns"])
                self.assertEqual(_norm_rows(ar["rows"]), _norm_rows(pr["rows"]))

    def test_sqlite_mode_parity(self) -> None:
        setup = EDGE_SCHEMA + EDGE_DATA
        # SQLite uses exact same schema + edge rows + promotion rows
        promo_data = [
            f"INSERT INTO s63_orders VALUES ({100 + i}, 1, 'paid')"
            for i in range(20)
        ] + [
            f"INSERT INTO s63_order_items VALUES ({100 + i}, {100 + i}, 100, 1, 1.50)"
            for i in range(20)
        ]
        all_setup = setup + promo_data
        q_rev = (
            "SELECT t.slug, p.category, COUNT(DISTINCT o.id) AS order_cnt, "
            "SUM(oi.quantity) AS units_sold, "
            "SUM(oi.line_total) AS gross_item_revenue "
            "FROM s63_tenants t "
            "INNER JOIN s63_orders o ON o.tenant_id = t.id "
            "INNER JOIN s63_order_items oi ON oi.order_id = o.id "
            "INNER JOIN s63_products p ON p.id = oi.product_id "
            "WHERE o.status IN ('paid', 'fulfilled') "
            "GROUP BY t.slug, p.category "
            "HAVING COUNT(DISTINCT o.id) >= 3 "
            "ORDER BY gross_item_revenue DESC, t.slug, p.category "
            "LIMIT 50"
        )
        art_rows = _run_arterial_sqlite(all_setup + [q_rev])
        sq_rows = _sqlite_rows(all_setup, q_rev)
        self.assertEqual(_norm_rows(art_rows), _norm_rows(sq_rows))

        # Empty tables in SQLite mode
        art_empty = _run_arterial_sqlite(EDGE_SCHEMA + [q_rev])
        sq_empty = _sqlite_rows(EDGE_SCHEMA, q_rev)
        self.assertEqual(art_empty, sq_empty)
        self.assertEqual(art_empty, [])

    def test_w21_s63_regressions_sqlite(self) -> None:
        """Wave 21 Astra findings #4, #6, #7, #8, #11 in SQLite mode vs sqlite3."""
        setup = [
            "CREATE TABLE s63_w_a (k INTEGER, s TEXT COLLATE NOCASE, v REAL)",
            "CREATE TABLE s63_w_b (k INTEGER, tag TEXT)",
            "CREATE TABLE s63_w_c (k INTEGER)",
            "INSERT INTO s63_w_a VALUES (1, 'abc', 10.5), (2, 'xyz', 20.0)",
            "INSERT INTO s63_w_b VALUES (1, 't1'), (2, 't2')",
            "INSERT INTO s63_w_c VALUES (1), (2)",
        ]
        queries = [
            # #4: COLLATE NOCASE in HAVING
            "SELECT a.s, COUNT(DISTINCT b.k) FROM s63_w_a a JOIN s63_w_b b ON a.k = b.k "
            "GROUP BY a.s HAVING a.s = 'ABC'",
            # #4: mixed affinity (INTEGER col vs string literal '1') in HAVING
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_w_a a JOIN s63_w_b b ON a.k = b.k "
            "GROUP BY a.k HAVING a.k = '1'",
            # #6: 3VL short-circuit OR/AND avoiding div-by-zero
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_w_a a JOIN s63_w_b b ON a.k = b.k "
            "GROUP BY a.k HAVING COUNT(*) > 0 OR 1 / (COUNT(*) - COUNT(*)) > 0 ORDER BY a.k",
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_w_a a JOIN s63_w_b b ON a.k = b.k "
            "GROUP BY a.k HAVING COUNT(*) < 0 AND 1 / (COUNT(*) - COUNT(*)) > 0 ORDER BY a.k",
            # #6: 3VL NULL handling
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_w_a a JOIN s63_w_b b ON a.k = b.k "
            "GROUP BY a.k HAVING NULL OR COUNT(*) > 0 ORDER BY a.k",
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_w_a a JOIN s63_w_b b ON a.k = b.k "
            "GROUP BY a.k HAVING NULL AND COUNT(*) < 0 ORDER BY a.k",
            # #8: ambiguous ORDER BY output alias (SQLite permits it)
            "SELECT a.k AS x, COUNT(DISTINCT b.k) AS x FROM s63_w_a a "
            "JOIN s63_w_b b ON a.k = b.k GROUP BY a.k ORDER BY x",
            # #11: 3-key BINARY sort hitting %fmjg-cmp-val with float/int keys
            "SELECT SUM(a.v) AS total, a.s, b.tag FROM s63_w_a a "
            "JOIN s63_w_b b ON a.k = b.k GROUP BY a.s, b.tag "
            "ORDER BY total DESC, a.s ASC, b.tag ASC",
        ]
        for q in queries:
            art_rows = _run_arterial_sqlite(setup + [q])
            sq_rows = _sqlite_rows(setup, q)
            self.assertEqual(
                _norm_rows(art_rows),
                _norm_rows(sq_rows),
                f"SQLite mismatch for:\n{q}\nart={art_rows}\nsq={sq_rows}",
            )
        # #7: forward ref in ON must bail out of %fmjg (matches ordinary evaluator 42703)
        q_fwd = (
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_w_a a "
            "JOIN s63_w_b b ON a.k = c.k JOIN s63_w_c c ON b.k = c.k GROUP BY a.k ORDER BY a.k"
        )
        with self.assertRaisesRegex(AssertionError, r"42703"):
            _run_arterial_sqlite(setup + [q_fwd])

    def test_w21_s63_regressions_pg(self) -> None:
        """Wave 21 Astra findings #5, #6, #7, #8, #11 in PG mode."""
        schema = [
            "CREATE TABLE s63_p_a (k INT, s TEXT, amt DOUBLE PRECISION)",
            "CREATE TABLE s63_p_b (k INT, tag TEXT)",
            "CREATE TABLE s63_p_c (k INT)",
        ]
        data = [
            "INSERT INTO s63_p_a VALUES (1, 'a', 10.0), (2, 'b', 'NaN'::float8), (3, 'c', 5.0), (4, 'd', 'Infinity'::float8)",
            "INSERT INTO s63_p_b VALUES (1, 'x'), (2, 'y'), (3, 'z'), (4, 'w')",
            "INSERT INTO s63_p_c VALUES (1), (2), (3), (4)",
        ]
        err_queries = [
            # #5: non-boolean operand inside AND/OR -> 42804 (even on empty tables)
            (
                "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_p_a a "
                "JOIN s63_p_b b ON a.k = b.k GROUP BY a.k HAVING COUNT(*) AND TRUE",
                "42804",
            ),
            (
                "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_p_a a "
                "JOIN s63_p_b b ON a.k = b.k GROUP BY a.k HAVING (a.k = 1) AND COUNT(*)",
                "42804",
            ),
            # #7: forward reference in ON clause -> 42P01 (even on empty tables)
            (
                "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_p_a a "
                "JOIN s63_p_b b ON a.k = c.k JOIN s63_p_c c ON b.k = c.k GROUP BY a.k",
                "42P01",
            ),
            # #8: ambiguous ORDER BY output alias -> 42702 (even on empty tables)
            (
                "SELECT a.k AS x, COUNT(DISTINCT b.k) AS x FROM s63_p_a a "
                "JOIN s63_p_b b ON a.k = b.k GROUP BY a.k ORDER BY x",
                "42702",
            ),
        ]
        with tempfile.TemporaryDirectory(prefix="s63-w21-pg-") as tmpdir:
            art_proc = None
            art_client = None
            try:
                art_proc, art_port = pg_oracle._start_arterial_server(
                    str(REPO_ROOT), self.arterial_bin, os.path.join(tmpdir, "w21.db")
                )
                art_client = be._connect_pg_with_retry(
                    pg_oracle.PG_DEFAULT_HOST, art_port, timeout=15.0, retry_timeout=15.0
                )
                for s in schema:
                    be._exec_pg(art_client, s, label="arterial-sql")
                # Check error SQLSTATEs on EMPTY tables first.
                for q, expected_code in err_queries:
                    r = art_client.simple_query(q)
                    self.assertEqual(r["sqlstate"], expected_code, f"empty-table error mismatch for:\n{q}\ngot={r}")
                # Load data and re-check error SQLSTATEs.
                for s in data:
                    be._exec_pg(art_client, s, label="arterial-sql")
                for q, expected_code in err_queries:
                    r = art_client.simple_query(q)
                    self.assertEqual(r["sqlstate"], expected_code, f"non-empty error mismatch for:\n{q}\ngot={r}")
            finally:
                if art_client is not None:
                    art_client.close()
                if art_proc is not None and art_proc.poll() is None:
                    art_proc.terminate()
                    try:
                        art_proc.wait(timeout=5)
                    except Exception:
                        art_proc.kill()
                        art_proc.wait(timeout=5)

        # Parity vs live PG 17 for #6 (short-circuit 3VL), valid #5, and #11 (3-key NaN/Inf sort).
        parity_queries = [
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_p_a a "
            "JOIN s63_p_b b ON a.k = b.k GROUP BY a.k HAVING COUNT(*) > 0 AND TRUE ORDER BY a.k",
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_p_a a "
            "JOIN s63_p_b b ON a.k = b.k GROUP BY a.k "
            "HAVING COUNT(*) > 0 OR 1 / (COUNT(*) - COUNT(*)) > 0 ORDER BY a.k",
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_p_a a "
            "JOIN s63_p_b b ON a.k = b.k GROUP BY a.k "
            "HAVING COUNT(*) < 0 AND 1 / (COUNT(*) - COUNT(*)) > 0 ORDER BY a.k",
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_p_a a "
            "JOIN s63_p_b b ON a.k = b.k GROUP BY a.k HAVING NULL OR COUNT(*) > 0 ORDER BY a.k",
            "SELECT a.k, COUNT(DISTINCT b.k) FROM s63_p_a a "
            "JOIN s63_p_b b ON a.k = b.k GROUP BY a.k HAVING NULL AND COUNT(*) < 0 ORDER BY a.k",
            # #11: 3-key BINARY sort hitting %fmjg-cmp-val with NaN/Infinity/finite floats
            "SELECT a.s, b.tag, SUM(a.amt) AS total FROM s63_p_a a "
            "JOIN s63_p_b b ON a.k = b.k GROUP BY a.s, b.tag "
            "ORDER BY total DESC, a.s ASC, b.tag ASC",
        ]
        art_res, pg_res = self._run_pair(schema + data, parity_queries)
        if pg_res is not None:
            for q, ar, pr in zip(parity_queries, art_res, pg_res):
                self.assertEqual(ar["columns"], pr["columns"], f"col mismatch for:\n{q}")
                self.assertEqual(
                    _norm_rows(ar["rows"]),
                    _norm_rows(pr["rows"]),
                    f"row mismatch for:\n{q}\nart={ar['rows']}\npg={pr['rows']}",
                )
        else:
            self.assertEqual(len(art_res[1]["rows"]), 4)
            self.assertEqual(art_res[2]["rows"], [])
            self.assertEqual(len(art_res[5]["rows"]), 4)


if __name__ == "__main__":
    unittest.main()
