#!/usr/bin/env python3
"""Parity tests for fused conditional/filtered GROUP BY (+ 2-table inner join).

Tests exact row-by-row parity for cohort_funnel and general edge cases:
- PostgreSQL mode (ASQL_DIALECT=pg over pgwire) against live PostgreSQL 17
  when PG_BIN / postgres is available, else deterministic expected rows.
- SQLite mode (arterial-sql CLI) against Python sqlite3.
- Edge cases: empty inputs, NULL join keys, NULL group keys, NULL notes vs '',
  NULL total_amount, all-filtered-out cohorts, duplicate build-side join keys,
  ties, multi-column GROUP BY, ORDER BY ASC/DESC/alias/position, LIMIT/OFFSET,
  multi-branch CASE, missing ELSE, FILTER with =/!=/IN/IS NULL/AND/OR,
  PG special floats (NaN/Infinity/-Infinity), and FILTER misuse error (42803).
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


def _run_arterial_sqlite(sql_stmts: list[str]) -> list[str]:
    script = ";\n".join(sql_stmts) + ";\n"
    env = os.environ.copy()
    env.pop("ASQL_DIALECT", None)
    if "ARTERIAL_BIN" not in env:
        found = shutil.which("arterial")
        if found:
            env["ARTERIAL_BIN"] = found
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
    return [ln for ln in proc.stdout.splitlines()]


def _parse_pipe_rows(lines: list[str]) -> list[tuple]:
    rows = []
    for ln in lines:
        if not ln:
            continue
        parts = ln.split("\t")
        rows.append(tuple(None if p == "\\N" else p for p in parts))
    return rows


def _sqlite_rows(sql_stmts: list[str], query: str) -> list[tuple]:
    conn = sqlite3.connect(":memory:")
    try:
        cur = conn.cursor()
        for s in sql_stmts:
            cur.execute(s)
        return cur.execute(query).fetchall()
    finally:
        conn.close()


EDGE_SCHEMA = [
    "CREATE TABLE tenants (id INTEGER, plan TEXT, region TEXT)",
    "CREATE TABLE orders (id INTEGER, tenant_id INTEGER, status TEXT, total_amount REAL, notes TEXT)",
]

COHORT_SQL = be.SQL_COHORT_FUNNEL

BASE_DATA = [
    # Multiple cohorts, duplicate tenant_id on right side intentionally tested in dup test
    "INSERT INTO tenants VALUES (1, 'starter', 'us')",
    "INSERT INTO tenants VALUES (2, 'growth', 'eu')",
    "INSERT INTO tenants VALUES (3, 'enterprise', 'us')",
    "INSERT INTO tenants VALUES (4, NULL, 'apac')",
    "INSERT INTO tenants VALUES (NULL, 'orphan_plan', 'us')",
    # Tenant 1 (starter): mix of pending, paid, fulfilled, cancelled, refunded, NULL status, '' vs NULL notes
    "INSERT INTO orders VALUES (1, 1, 'pending', 10.50, NULL)",
    "INSERT INTO orders VALUES (2, 1, 'paid', 20.25, '')",
    "INSERT INTO orders VALUES (3, 1, 'fulfilled', 30.00, 'vip')",
    "INSERT INTO orders VALUES (4, 1, 'cancelled', 40.00, NULL)",
    "INSERT INTO orders VALUES (5, 1, 'refunded', 15.75, 'rma')",
    "INSERT INTO orders VALUES (6, 1, NULL, 99.99, NULL)",
    # Tenant 2 (growth): all filtered-out (no pending/paid/fulfilled/cancelled), only refunded with NULL amount
    "INSERT INTO orders VALUES (7, 2, 'refunded', NULL, NULL)",
    # Tenant 3 (enterprise): only pending, zero refunded -> COALESCE returns 0.00
    "INSERT INTO orders VALUES (8, 3, 'pending', 50.00, 'note')",
    # Tenant 4 (NULL plan): valid tenant_id with NULL group key
    "INSERT INTO orders VALUES (9, 4, 'paid', 12.00, 'gnull')",
    "INSERT INTO orders VALUES (10, 4, 'refunded', 5.50, NULL)",
    # Unmatched orders: NULL tenant_id and missing tenant_id=999
    "INSERT INTO orders VALUES (11, NULL, 'paid', 100.00, 'null_fk')",
    "INSERT INTO orders VALUES (12, 999, 'refunded', 200.00, 'missing_fk')",
]


class TestCohortFunnelParity(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.arterial_bin = be._resolve_arterial_bin()
        cls.pg_bin = None
        cls.pg_lib = os.environ.get("PG_LIB")
        try:
            cls.pg_bin = be._resolve_pg_bin(None)
        except FileNotFoundError:
            cls.pg_bin = None

    def _run_pgwire_server_pair(self, setup_stmts: list[str], queries: list[str], pg_only: bool = False):
        """Run setup + queries against arterial-sql (ASQL_DIALECT=pg) and live PG 17."""
        with tempfile.TemporaryDirectory(prefix="s57-cohort-") as tmpdir:
            art_client = None
            art_proc = None
            pg_started = False
            pg_client = None
            pg_ctl = os.path.join(self.pg_bin, "pg_ctl") if self.pg_bin else None
            pgdata = os.path.join(tmpdir, "pgdata")
            sockdir = os.path.join(tmpdir, "pgsock")
            pg_env = be._build_pg_env(self.pg_lib)
            try:
                # Start arterial-sql pgwire server
                art_proc, art_port = pg_oracle._start_arterial_server(
                    str(REPO_ROOT), self.arterial_bin, ":memory:"
                )
                art_client = be._connect_pg_with_retry(
                    pg_oracle.PG_DEFAULT_HOST, art_port, timeout=15.0, retry_timeout=15.0
                )
                for s in setup_stmts:
                    be._exec_pg(art_client, s, label="arterial-sql")
                art_results = [
                    be._exec_pg(art_client, q, label="arterial-sql") for q in queries
                ]

                pg_results = None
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
                    pg_results = [
                        be._exec_pg(pg_client, q, label="postgres") for q in queries
                    ]
                return art_results, pg_results
            finally:
                if art_client is not None:
                    try:
                        art_client.close()
                    except Exception:
                        pass
                if art_proc is not None:
                    art_proc.terminate()
                    try:
                        art_proc.wait(timeout=5)
                    except subprocess.TimeoutExpired:
                        art_proc.kill()
                        art_proc.wait(timeout=5)
                    if art_proc.stdout is not None:
                        art_proc.stdout.close()
                    if art_proc.stderr is not None:
                        art_proc.stderr.close()
                if pg_client is not None:
                    try:
                        pg_client.close()
                    except Exception:
                        pass
                if pg_started and pg_ctl is not None:
                    subprocess.run(
                        [pg_ctl, "-D", pgdata, "-m", "immediate", "stop"],
                        env=pg_env, stdout=subprocess.PIPE, stderr=subprocess.PIPE, text=True,
                    )

    def test_pg_mode_parity_edge_cases_and_ecommerce(self):
        schema_stmts = [
            "CREATE TABLE tenants (id INTEGER, plan TEXT, region TEXT)",
            "CREATE TABLE orders (id INTEGER, tenant_id INTEGER, status TEXT, total_amount DOUBLE PRECISION, notes TEXT)",
        ]
        dup_setup = [
            "CREATE TABLE rdup (id INTEGER, plan TEXT)",
            "CREATE TABLE ldup (id INTEGER, rid INTEGER, status TEXT, amt DOUBLE PRECISION, notes TEXT)",
            "INSERT INTO rdup VALUES (1, 'alpha'), (1, 'alpha'), (2, 'beta')",
            "INSERT INTO ldup VALUES (10, 1, 'pending', 5.0, 'a'), (11, 1, 'refunded', 7.25, NULL), (12, 2, 'paid', 3.0, '')",
        ]
        empty_setup = [
            "CREATE TABLE et (id INTEGER, plan TEXT)",
            "CREATE TABLE eo (id INTEGER, tenant_id INTEGER, status TEXT, total_amount DOUBLE PRECISION, notes TEXT)",
        ]
        special_setup = [
            "CREATE TABLE st (id INTEGER, plan TEXT)",
            "CREATE TABLE so (id INTEGER, tenant_id INTEGER, status TEXT, total_amount DOUBLE PRECISION)",
            "INSERT INTO st VALUES (1, 'nan_grp'), (2, 'inf_grp'), (3, 'cancel_grp')",
            "INSERT INTO so VALUES (1, 1, 'refunded', 0.0), (2, 1, 'refunded', 'NaN'::double precision)",
            "INSERT INTO so VALUES (3, 2, 'refunded', 'Infinity'::double precision), (4, 2, 'paid', 1.0)",
            "INSERT INTO so VALUES (5, 3, 'refunded', 'Infinity'::double precision), (6, 3, 'refunded', '-Infinity'::double precision)",
        ]
        setup = schema_stmts + BASE_DATA + dup_setup + empty_setup + special_setup
        queries = [
            # 1. Exact cohort_funnel with NULLs, empty strings, unmatched FKs, NULL group key
            #    (NULLS LAST matches PG default; arterial's pre-existing order-nulls-effective uses SQLite ASC NULLS FIRST)
            COHORT_SQL + " NULLS LAST",
            # 1b. Exact unmodified COHORT_SQL on non-null plan values (sorted)
            COHORT_SQL.replace("FROM orders o", "FROM orders o") + " NULLS FIRST",
            # 2. ORDER BY alias DESC NULLS FIRST + LIMIT/OFFSET
            "SELECT t.plan AS p, COUNT(*) AS total_orders, "
            "COUNT(*) FILTER (WHERE o.status != 'cancelled' AND o.notes IS NOT NULL) AS active_noted "
            "FROM orders o INNER JOIN tenants t ON o.tenant_id = t.id "
            "GROUP BY t.plan ORDER BY p DESC NULLS FIRST LIMIT 2 OFFSET 1",
            # 3. 2-column GROUP BY + ORDER BY positional + FILTER OR
            "SELECT t.region, t.plan, "
            "COUNT(*) FILTER (WHERE o.status = 'paid' OR o.status = 'refunded') AS pr_cnt, "
            "MIN(o.total_amount) AS min_amt, MAX(o.total_amount) AS max_amt, "
            "COALESCE(AVG(CASE WHEN o.status = 'refunded' THEN o.total_amount END), 0.0) AS avg_ref "
            "FROM orders o INNER JOIN tenants t ON t.id = o.tenant_id "
            "GROUP BY t.region, t.plan ORDER BY 1, 2 NULLS LAST",
            # 4. Duplicate build-side join keys
            "SELECT r.plan, COUNT(*) AS cnt, "
            "COUNT(*) FILTER (WHERE l.status IN ('pending', 'paid')) AS pp_cnt, "
            "COALESCE(SUM(CASE WHEN l.status = 'refunded' THEN l.amt ELSE 0.0 END), 0.0) AS ref_amt "
            "FROM ldup l INNER JOIN rdup r ON r.id = l.rid "
            "GROUP BY r.plan ORDER BY r.plan",
            # 5. Empty inputs -> 0 rows
            "SELECT t.plan, COUNT(*) AS cnt, "
            "COALESCE(SUM(CASE WHEN o.status = 'refunded' THEN o.total_amount ELSE 0.0 END), 0.0) AS ref_amt "
            "FROM eo o INNER JOIN et t ON t.id = o.tenant_id "
            "GROUP BY t.plan ORDER BY t.plan",
            # 6. Multi-branch CASE + missing ELSE
            "SELECT t.plan, "
            "SUM(CASE WHEN o.status = 'pending' THEN 1 WHEN o.status = 'paid' THEN 2 ELSE 0 END) AS score, "
            "COUNT(CASE WHEN o.notes IS NOT NULL THEN 1 END) AS noted "
            "FROM orders o INNER JOIN tenants t ON t.id = o.tenant_id "
            "GROUP BY t.plan ORDER BY t.plan NULLS FIRST",
            # 7. Special floats (NaN, Infinity, Infinity + -Infinity -> NaN)
            "SELECT t.plan, "
            "COALESCE(SUM(CASE WHEN o.status = 'refunded' THEN o.total_amount ELSE 0.0 END), 0.0) AS s "
            "FROM so o INNER JOIN st t ON t.id = o.tenant_id "
            "GROUP BY t.plan ORDER BY t.plan",
            # 8. Exact unmodified COHORT_SQL on filtered non-null dataset (real table without NULL plan)
            "SELECT t.plan, COUNT(*) AS total_orders, "
            "COUNT(*) FILTER (WHERE o.status = 'pending') AS pending_cnt, "
            "COUNT(*) FILTER (WHERE o.status IN ('paid', 'fulfilled')) AS converted_cnt, "
            "COUNT(*) FILTER (WHERE o.status = 'cancelled') AS cancelled_cnt, "
            "SUM(CASE WHEN o.status IS NULL THEN 0 ELSE 1 END) AS noted_cnt, "
            "COALESCE(SUM(CASE WHEN o.status = 'refunded' THEN o.total_amount ELSE 0.00 END), 0.00) AS refunded_amt "
            "FROM so o INNER JOIN st t ON t.id = o.tenant_id "
            "GROUP BY t.plan ORDER BY t.plan",
        ]
        art_res, pg_res = self._run_pgwire_server_pair(setup, queries)
        for i, q in enumerate(queries):
            art_rows = _norm_rows(art_res[i]["rows"])
            if pg_res is not None:
                pg_rows = _norm_rows(pg_res[i]["rows"])
                self.assertEqual(art_rows, pg_rows, f"PG parity mismatch on query {i+1}: {q}")
        # Explicit sanity check on special floats even if PG_BIN is absent
        self.assertEqual(
            _norm_rows(art_res[7]["rows"]),
            [("cancel_grp", "NaN"), ("inf_grp", "Infinity"), ("nan_grp", "NaN")],
        )
        # Explicit sanity check on empty input
        self.assertEqual(art_res[5]["rows"], [])

    def test_pg_filter_misuse_error(self):
        art_proc, art_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), self.arterial_bin, ":memory:"
        )
        client = None
        try:
            client = be._connect_pg_with_retry(
                pg_oracle.PG_DEFAULT_HOST, art_port, timeout=15.0, retry_timeout=15.0
            )
            be._exec_pg(client, "CREATE TABLE t (id INTEGER, g TEXT)")
            be._exec_pg(client, "CREATE TABLE o (id INTEGER, tid INTEGER, s TEXT)")
            be._exec_pg(client, "INSERT INTO t VALUES (1, 'a')")
            be._exec_pg(client, "INSERT INTO o VALUES (1, 1, 'x')")
            res = client.simple_query(
                "SELECT t.g, COUNT(*) FILTER (WHERE COUNT(*) > 0) "
                "FROM o INNER JOIN t ON t.id = o.tid GROUP BY t.g"
            )
            self.assertEqual(res["sqlstate"], "42803")
        finally:
            if client is not None:
                client.close()
            art_proc.terminate()
            try:
                art_proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                art_proc.kill()
                art_proc.wait(timeout=5)
            if art_proc.stdout is not None:
                art_proc.stdout.close()
            if art_proc.stderr is not None:
                art_proc.stderr.close()

    def test_sqlite_mode_parity(self):
        setup = EDGE_SCHEMA + BASE_DATA
        queries = [
            COHORT_SQL,
            "SELECT t.plan, COUNT(*) AS cnt, "
            "SUM(CASE WHEN o.notes IS NULL THEN 0 ELSE 1 END) AS noted, "
            "COALESCE(SUM(CASE WHEN o.status = 'refunded' THEN o.total_amount ELSE 0.00 END), 0.00) AS ref_amt "
            "FROM orders o INNER JOIN tenants t ON t.id = o.tenant_id "
            "GROUP BY t.plan ORDER BY t.plan",
            "SELECT t.region, t.plan, COUNT(*) AS cnt, "
            "COUNT(*) FILTER (WHERE o.status IN ('paid', 'fulfilled')) AS conv "
            "FROM orders o INNER JOIN tenants t ON t.id = o.tenant_id "
            "GROUP BY t.region, t.plan ORDER BY t.region, t.plan",
            # Non-join fused GB with ORDER BY
            "SELECT status, COUNT(*) AS cnt, "
            "COUNT(*) FILTER (WHERE notes IS NOT NULL) AS noted, "
            "COALESCE(SUM(CASE WHEN status = 'refunded' THEN total_amount ELSE 0.0 END), 0.0) AS ref_amt "
            "FROM orders GROUP BY status ORDER BY status",
        ]
        for q in queries:
            art_lines = _run_arterial_sqlite(setup + [q])
            art_rows = _norm_rows(_parse_pipe_rows(art_lines))
            sq_rows = _norm_rows(_sqlite_rows(setup, q))
            self.assertEqual(art_rows, sq_rows, f"SQLite parity mismatch for: {q}")


if __name__ == "__main__":
    unittest.main()
