#!/usr/bin/env python3
"""Parity and edge-case tests for fused 2-table INNER/LEFT equi-join +
left-only WHERE + correlated EXISTS/NOT EXISTS semi-join + GROUP BY +
aggregate CSE + HAVING + ORDER BY executor (S58).

Tests exact row-by-row parity in both:
- PostgreSQL mode (ASQL_DIALECT=pg over pgwire) against live PostgreSQL 17
  when PG_BIN / postgres is available, and always against the un-fused
  reference fallback path in arterial-sql.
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


def _run_arterial_sqlite(sql_stmts: list[str]) -> list[tuple]:
    script = ";\n".join(sql_stmts) + ";\n"
    env = os.environ.copy()
    env["ASQL_DIALECT"] = "sqlite"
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


class TestFusedLeftJoinSemiGroupByPG(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmpdir = ""
        cls.proc = None
        cls.client = None
        try:
            cls.tmpdir = tempfile.mkdtemp(prefix="asql_s58_pg_")
            cls.db_path = os.path.join(cls.tmpdir, "test.db")
            cls.arterial_bin = _resolve_arterial_bin()
            cls.proc, cls.port = pg_oracle._start_arterial_server(
                str(REPO_ROOT), cls.arterial_bin, cls.db_path
            )
            cls.client = pg_oracle.PgWireClient(
                pg_oracle.PG_DEFAULT_HOST,
                cls.port,
                user=pg_oracle.PG_DEFAULT_USER,
                database=pg_oracle.PG_DEFAULT_DB,
                timeout=30.0,
            )
        except BaseException:
            cls.tearDownClass()
            raise

    @classmethod
    def tearDownClass(cls) -> None:
        try:
            client = getattr(cls, "client", None)
            if client is not None:
                client.close()
                cls.client = None
        finally:
            try:
                proc = getattr(cls, "proc", None)
                if proc is not None:
                    if proc.poll() is None:
                        proc.terminate()
                        try:
                            proc.wait(timeout=10)
                        except Exception:
                            proc.kill()
                            proc.wait(timeout=5)
                    for pipe in (proc.stdout, proc.stderr):
                        if pipe is not None:
                            pipe.close()
                    cls.proc = None
            finally:
                tmpdir = getattr(cls, "tmpdir", "")
                if tmpdir:
                    shutil.rmtree(tmpdir, ignore_errors=True)
                    cls.tmpdir = ""

    def _exec(self, sql: str) -> dict:
        res = self.client.simple_query(sql)
        self.assertIsNone(
            res["sqlstate"],
            f"arterial error [{res['sqlstate']}] {res.get('error_message')} for:\n{sql}",
        )
        return res

    def _assert_matches_fallback(self, fused_sql: str, fallback_sql: str) -> list[tuple]:
        rf = self._exec(fused_sql)
        rr = self._exec(fallback_sql)
        self.assertEqual(rf["columns"], rr["columns"], f"column mismatch:\n{fused_sql}")
        nf = _norm_rows(rf["rows"])
        nr = _norm_rows(rr["rows"])
        self.assertEqual(nf, nr, f"row mismatch:\nfused:\n{fused_sql}\nfallback:\n{fallback_sql}")
        return nf

    def test_edge_cases_vs_fallback(self) -> None:
        setup = [
            "DROP TABLE IF EXISTS s58_payments",
            "DROP TABLE IF EXISTS s58_invoices",
            "DROP TABLE IF EXISTS s58_orders",
            "CREATE TABLE s58_orders (id INT PRIMARY KEY, status TEXT)",
            "CREATE TABLE s58_invoices ("
            "  id INT PRIMARY KEY, order_id INT, invoice_number TEXT, "
            "  status TEXT, amount_due NUMERIC(12,2))",
            "CREATE TABLE s58_payments ("
            "  id INT PRIMARY KEY, invoice_id INT, status TEXT, amount NUMERIC(12,2))",
            # Orders: paid, cancelled, NULL status, and missing order 999
            "INSERT INTO s58_orders VALUES (1, 'paid'), (2, 'cancelled'), (3, NULL), (4, 'pending')",
            # Invoices:
            # 101: open, order 1 (paid), no payments at all (zero-match LEFT JOIN)
            # 102: partial, order 1, two succeeded + one failed payment -> balance > 0
            # 103: open, order 2 (cancelled) -> excluded by EXISTS
            # 104: open, order 3 (NULL status) -> excluded by o.status <> 'cancelled'
            # 105: open, order NULL -> excluded by EXISTS
            # 106: open, order 999 (missing) -> excluded by EXISTS
            # 107: partial, order 4, exact balance = 0 -> excluded by HAVING > 0
            # 108: partial, order 4, overpaid (balance < 0) -> excluded by HAVING > 0
            # 109: open, order 4, only NULL amount succeeded payment -> COALESCE -> 0.00
            # 110: open, order 4, same amount_due as 101 to test ORDER BY tie-break
            # 111: NULL status -> excluded by IN ('open','partial')
            # 112: paid -> excluded by IN ('open','partial')
            # 113: open, order 4, NULL amount_due -> balance NULL -> excluded by HAVING > 0
            # 114: open, order 4, payment status 'SUCCEEDED' (uppercase) -> case sensitivity!
            "INSERT INTO s58_invoices VALUES "
            "(101, 1, 'INV-B', 'open', 100.00), "
            "(102, 1, 'INV-A', 'partial', 200.00), "
            "(103, 2, 'INV-C', 'open', 300.00), "
            "(104, 3, 'INV-D', 'open', 400.00), "
            "(105, NULL, 'INV-E', 'open', 500.00), "
            "(106, 999, 'INV-F', 'open', 600.00), "
            "(107, 4, 'INV-G', 'partial', 150.00), "
            "(108, 4, 'INV-H', 'partial', 50.00), "
            "(109, 4, 'INV-I', 'open', 75.00), "
            "(110, 4, 'INV-0', 'open', 100.00), "
            "(111, 4, 'INV-J', NULL, 900.00), "
            "(112, 4, 'INV-K', 'paid', 900.00), "
            "(113, 4, 'INV-L', 'open', NULL), "
            "(114, 4, 'INV-M', 'open', 120.00)",
            "INSERT INTO s58_payments VALUES "
            "(1, 102, 'succeeded', 40.00), "
            "(2, 102, 'succeeded', 60.00), "
            "(3, 102, 'failed', 50.00), "
            "(4, 107, 'succeeded', 150.00), "
            "(5, 108, 'succeeded', 80.00), "
            "(6, 109, 'succeeded', NULL), "
            "(7, 114, 'SUCCEEDED', 50.00), "
            "(8, NULL, 'succeeded', 999.00), "
            "(9, 101, 'failed', 10.00)",
        ]
        for s in setup:
            self._exec(s)

        # Core unpaid_invoice_reconcile pattern (fused) vs COALESCE tautology (forces fallback).
        q_fused = (
            "SELECT i.invoice_number, i.status, i.amount_due, "
            "COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS paid_amount, "
            "i.amount_due - COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS balance "
            "FROM s58_invoices i "
            "LEFT JOIN s58_payments p ON p.invoice_id = i.id "
            "WHERE i.status IN ('open', 'partial') "
            "AND EXISTS (SELECT 1 FROM s58_orders o WHERE o.id = i.order_id AND o.status <> 'cancelled') "
            "GROUP BY i.id, i.invoice_number, i.status, i.amount_due "
            "HAVING i.amount_due - COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) > 0 "
            "ORDER BY balance DESC, i.invoice_number "
            "LIMIT 50"
        )
        q_fallback = q_fused.replace(
            "WHERE i.status IN ('open', 'partial')",
            "WHERE i.status IN ('open', 'partial') AND COALESCE(i.id, i.id) = i.id",
        )
        rows = self._assert_matches_fallback(q_fused, q_fallback)
        # Expected: 114 (120), 110 (INV-0, 100), 102 (INV-A, 100), 101 (INV-B, 100), 109 (75)
        self.assertEqual(
            [r[0] for r in rows],
            ["INV-M", "INV-0", "INV-A", "INV-B", "INV-I"],
        )
        # Case sensitivity: 'SUCCEEDED' must NOT match 'succeeded' -> paid_amount = 0.0
        self.assertEqual(rows[0][3], 0.0)
        self.assertEqual(rows[0][4], 120.0)
        # 102: paid 100 (40+60, ignores failed 50)
        self.assertEqual(rows[2][3], 100.0)
        self.assertEqual(rows[2][4], 100.0)
        # 109: NULL payment amount -> COALESCE -> 0.0
        self.assertEqual(rows[4][3], 0.0)
        self.assertEqual(rows[4][4], 75.0)

        # Aggregate CSE case sensitivity: distinct 'succeeded' vs 'SUCCEEDED' in same SELECT.
        q_cse_fused = (
            "SELECT i.invoice_number, "
            "COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS lc_paid, "
            "COALESCE(SUM(CASE WHEN p.status = 'SUCCEEDED' THEN p.amount ELSE 0.00 END), 0.00) AS uc_paid "
            "FROM s58_invoices i "
            "LEFT JOIN s58_payments p ON p.invoice_id = i.id "
            "WHERE i.status IN ('open', 'partial') "
            "GROUP BY i.id, i.invoice_number "
            "ORDER BY i.invoice_number"
        )
        q_cse_fallback = q_cse_fused.replace(
            "WHERE i.status IN ('open', 'partial')",
            "WHERE i.status IN ('open', 'partial') AND COALESCE(i.id, i.id) = i.id",
        )
        self._assert_matches_fallback(q_cse_fused, q_cse_fallback)

        # NOT EXISTS
        q_not_ex_fused = (
            "SELECT i.invoice_number, i.amount_due, "
            "COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS paid_amount "
            "FROM s58_invoices i "
            "LEFT JOIN s58_payments p ON p.invoice_id = i.id "
            "WHERE i.status IN ('open', 'partial') "
            "AND NOT EXISTS (SELECT 1 FROM s58_orders o WHERE o.id = i.order_id AND o.status <> 'cancelled') "
            "GROUP BY i.id, i.invoice_number, i.amount_due "
            "ORDER BY i.invoice_number"
        )
        q_not_ex_fallback = q_not_ex_fused.replace(
            "WHERE i.status IN ('open', 'partial')",
            "WHERE i.status IN ('open', 'partial') AND COALESCE(i.id, i.id) = i.id",
        )
        not_ex_rows = self._assert_matches_fallback(q_not_ex_fused, q_not_ex_fallback)
        self.assertEqual([r[0] for r in not_ex_rows], ["INV-C", "INV-D", "INV-E", "INV-F"])

        # INNER JOIN variant
        q_inner_fused = (
            "SELECT i.invoice_number, "
            "COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS paid_amount "
            "FROM s58_invoices i "
            "INNER JOIN s58_payments p ON p.invoice_id = i.id "
            "WHERE i.status IN ('open', 'partial') "
            "AND EXISTS (SELECT 1 FROM s58_orders o WHERE o.id = i.order_id AND o.status <> 'cancelled') "
            "GROUP BY i.id, i.invoice_number "
            "ORDER BY i.invoice_number"
        )
        q_inner_fallback = q_inner_fused.replace(
            "WHERE i.status IN ('open', 'partial')",
            "WHERE i.status IN ('open', 'partial') AND COALESCE(i.id, i.id) = i.id",
        )
        self._assert_matches_fallback(q_inner_fused, q_inner_fallback)

        # LIMIT 0, LIMIT 2, OFFSET 1, positional ORDER BY
        for suffix in ("LIMIT 0", "LIMIT 2", "LIMIT 2 OFFSET 1"):
            qf = q_fused.replace("LIMIT 50", suffix)
            qr = q_fallback.replace("LIMIT 50", suffix)
            self._assert_matches_fallback(qf, qr)

        qf_pos = q_fused.replace("ORDER BY balance DESC, i.invoice_number", "ORDER BY 5 DESC, 1 ASC")
        qr_pos = q_fallback.replace("ORDER BY balance DESC, i.invoice_number", "ORDER BY 5 DESC, 1 ASC")
        self._assert_matches_fallback(qf_pos, qr_pos)

        # HAVING referencing SELECT alias -> must bail cleanly and match fallback.
        q_alias = (
            "SELECT i.invoice_number, "
            "COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS paid_amount "
            "FROM s58_invoices i LEFT JOIN s58_payments p ON p.invoice_id = i.id "
            "WHERE i.status IN ('open', 'partial') "
            "GROUP BY i.id, i.invoice_number "
            "HAVING paid_amount > 0 "
            "ORDER BY i.invoice_number"
        )
        res_alias = self._exec(q_alias)
        self.assertEqual([r[0] for r in res_alias["rows"]], ["INV-A", "INV-G", "INV-H"])

        # HAVING with NULL balance included via ORDER BY (NULLS handling in PG vs fallback)
        q_no_having = (
            "SELECT i.invoice_number, i.amount_due, "
            "i.amount_due - COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.00 END), 0.00) AS balance "
            "FROM s58_invoices i "
            "LEFT JOIN s58_payments p ON p.invoice_id = i.id "
            "WHERE i.status IN ('open', 'partial') "
            "AND EXISTS (SELECT 1 FROM s58_orders o WHERE o.id = i.order_id AND o.status <> 'cancelled') "
            "GROUP BY i.id, i.invoice_number, i.amount_due "
            "ORDER BY balance DESC, i.invoice_number"
        )
        q_no_having_fb = q_no_having.replace(
            "WHERE i.status IN ('open', 'partial')",
            "WHERE i.status IN ('open', 'partial') AND COALESCE(i.id, i.id) = i.id",
        )
        self._assert_matches_fallback(q_no_having, q_no_having_fb)

        # Statement isolation: DML between identical queries never sees stale cache.
        self._exec("INSERT INTO s58_payments VALUES (10, 101, 'succeeded', 100.00)")
        after_rows = self._assert_matches_fallback(q_fused, q_fallback)
        self.assertNotIn("INV-B", [r[0] for r in after_rows])

        # Empty right table (LEFT JOIN must still emit left rows with paid_amount=0.00).
        self._exec("DELETE FROM s58_payments")
        empty_r_rows = self._assert_matches_fallback(q_fused, q_fallback)
        # 101, 102, 107, 108, 109, 110, 114
        self.assertEqual(len(empty_r_rows), 7)
        self.assertTrue(all(r[3] == 0.0 for r in empty_r_rows))

        # Empty EXISTS inner table: EXISTS -> 0 rows, NOT EXISTS -> all surviving rows.
        self._exec("DELETE FROM s58_orders")
        self.assertEqual(self._assert_matches_fallback(q_fused, q_fallback), [])
        self.assertGreater(len(self._assert_matches_fallback(q_not_ex_fused, q_not_ex_fallback)), 0)

        # Empty left table -> 0 rows.
        self._exec("DELETE FROM s58_invoices")
        self.assertEqual(self._assert_matches_fallback(q_fused, q_fallback), [])

    def test_composite_pk_and_duplicate_groups_and_special_floats(self) -> None:
        setup = [
            "DROP TABLE IF EXISTS s58_cpk_p",
            "DROP TABLE IF EXISTS s58_cpk_i",
            "DROP TABLE IF EXISTS s58_cpk_o",
            "CREATE TABLE s58_cpk_o (id INT PRIMARY KEY, status TEXT)",
            "CREATE TABLE s58_cpk_i (a INT, b INT, order_id INT, status TEXT, amt FLOAT8, PRIMARY KEY (a, b))",
            "CREATE TABLE s58_cpk_p (id INT PRIMARY KEY, a INT, status TEXT, amount FLOAT8)",
            "INSERT INTO s58_cpk_o VALUES (1, 'open')",
            "INSERT INTO s58_cpk_i VALUES "
            "(1, 1, 1, 'open', 10.0), "
            "(1, 2, 1, 'open', 20.0), "
            "(2, 1, 1, 'open', 'NaN'::float8), "
            "(3, 1, 1, 'open', 'Infinity'::float8), "
            "(4, 1, 1, 'open', '-Infinity'::float8)",
            "INSERT INTO s58_cpk_p VALUES (1, 1, 'succeeded', 5.0), (2, 1, 'succeeded', 2.0)",
        ]
        for s in setup:
            self._exec(s)

        qf = (
            "SELECT i.a, i.b, "
            "COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.0 END), 0.0) AS paid, "
            "i.amt - COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.0 END), 0.0) AS bal "
            "FROM s58_cpk_i i LEFT JOIN s58_cpk_p p ON p.a = i.a "
            "WHERE i.status IN ('open', 'partial') "
            "AND EXISTS (SELECT 1 FROM s58_cpk_o o WHERE o.id = i.order_id AND o.status <> 'cancelled') "
            "GROUP BY i.a, i.b, i.amt "
            "ORDER BY i.a, i.b"
        )
        qr = qf.replace(
            "WHERE i.status IN ('open', 'partial')",
            "WHERE i.status IN ('open', 'partial') AND COALESCE(i.a, i.a) = i.a",
        )
        self._assert_matches_fallback(qf, qr)

    def test_w20_p1_regressions(self) -> None:
        setup = [
            "DROP TABLE IF EXISTS w20_s",
            "DROP TABLE IF EXISTS w20_b",
            "DROP TABLE IF EXISTS w20_a",
            "CREATE TABLE w20_a (id INT PRIMARY KEY, shared INT, x FLOAT8)",
            "CREATE TABLE w20_b (id INT PRIMARY KEY, a_id INT, shared INT, rcol INT)",
            "CREATE TABLE w20_s (id INT PRIMARY KEY)",
            "INSERT INTO w20_a VALUES (1, 10, 1e308), (2, 20, 1.0)",
            "INSERT INTO w20_b VALUES (10, 1, 99, 77), (20, 2, 20, 88)",
            "INSERT INTO w20_s VALUES (77)",
        ]
        for s in setup:
            self._exec(s)

        # P1-01: unqualified column absent from inner EXISTS table must check
        # both outer left and outer right tables (bail on right-only or ambiguous).
        q_rcol = (
            "SELECT a.id FROM w20_a a LEFT JOIN w20_b b ON b.a_id = a.id "
            "WHERE EXISTS (SELECT 1 FROM w20_s s WHERE s.id = rcol) "
            "GROUP BY a.id ORDER BY a.id"
        )
        res_rcol = self._exec(q_rcol)
        self.assertEqual([r[0] for r in res_rcol["rows"]], ["1"])

        q_ambig = (
            "SELECT a.id FROM w20_a a LEFT JOIN w20_b b ON b.a_id = a.id "
            "WHERE EXISTS (SELECT 1 FROM w20_s s WHERE s.id = shared) "
            "GROUP BY a.id"
        )
        res_ambig = self.client.simple_query(q_ambig)
        self.assertEqual(res_ambig["sqlstate"], "42702")

        # P1-02: invalid column in EXISTS select list must raise 42703.
        q_bad_sel = (
            "SELECT a.id FROM w20_a a LEFT JOIN w20_b b ON b.a_id = a.id "
            "WHERE EXISTS (SELECT s.nonexistent FROM w20_s s WHERE s.id = a.id) "
            "GROUP BY a.id"
        )
        res_bad_sel = self.client.simple_query(q_bad_sel)
        self.assertEqual(res_bad_sel["sqlstate"], "42703")

        # P1-03: SUM(x) + SUM(x) overflow near float8 max must raise 22003.
        q_ovf = (
            "SELECT a.id, SUM(a.x) + SUM(a.x) FROM w20_a a "
            "LEFT JOIN w20_b b ON b.a_id = a.id "
            "GROUP BY a.id"
        )
        res_ovf = self.client.simple_query(q_ovf)
        self.assertEqual(res_ovf["sqlstate"], "22003")

        # P1-04: non-boolean HAVING in PG mode must raise 42804.
        q_having_cnt = (
            "SELECT a.id FROM w20_a a LEFT JOIN w20_b b ON b.a_id = a.id "
            "GROUP BY a.id HAVING COUNT(*)"
        )
        res_having = self.client.simple_query(q_having_cnt)
        self.assertEqual(res_having["sqlstate"], "42804")


class TestFusedLeftJoinSemiGroupBySQLite(unittest.TestCase):
    def test_sqlite_parity_and_null_pk_and_affinity(self) -> None:
        setup = [
            "CREATE TABLE orders (id INTEGER, status TEXT)",
            "CREATE TABLE invoices (id TEXT PRIMARY KEY, order_id INTEGER, invoice_number TEXT, status TEXT, amount_due REAL)",
            "CREATE TABLE payments (id INTEGER PRIMARY KEY, invoice_id TEXT, status TEXT, amount REAL)",
            "INSERT INTO orders VALUES (1, 'paid'), (2, 'cancelled'), (3, NULL), (4, 'open')",
            "INSERT INTO invoices VALUES "
            "('i1', 1, 'INV-1', 'open', 100.0), "
            "('i2', 1, 'INV-2', 'partial', 200.0), "
            "('i3', 2, 'INV-3', 'open', 300.0), "
            "('i4', 3, 'INV-4', 'open', 400.0), "
            "('i5', 4, 'INV-5', 'open', 50.0), "
            "('i6', 4, 'INV-6', 'open', 60.0), "
            "('i7', NULL, 'INV-7', 'open', 70.0), "
            "('i8', 4, 'INV-8', 'partial', 80.0)",
            "INSERT INTO payments VALUES "
            "(1, 'i2', 'succeeded', 120.0), "
            "(2, 'i2', 'failed', 10.0), "
            "(3, 'i8', 'succeeded', 80.0), "
            "(4, NULL, 'succeeded', 5.0)",
        ]
        query = (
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
        expected = _norm_rows(_sqlite_rows(setup, query))
        got = _norm_rows(_run_arterial_sqlite(setup + [query]))
        self.assertEqual(got, expected)

    def test_sqlite_mixed_affinity_bails_cleanly(self) -> None:
        # Mixed TEXT vs INTEGER join/EXISTS keys must bail to the generic executor
        # rather than being mis-hashed by the fused path. (Generic hash-join
        # affinity coercion itself is tracked in S60, outside S58 scope.)
        setup = [
            "CREATE TABLE o (id INTEGER, status TEXT)",
            "CREATE TABLE i (id TEXT, order_id TEXT, status TEXT, amt REAL)",
            "CREATE TABLE p (invoice_id INTEGER, status TEXT, amount REAL)",
            "INSERT INTO o VALUES (1, 'paid')",
            "INSERT INTO i VALUES ('1', '1', 'open', 50.0)",
            "INSERT INTO p VALUES (1, 'succeeded', 10.0)",
        ]
        q_fused = (
            "SELECT i.id, "
            "COALESCE(SUM(CASE WHEN p.status = 'succeeded' THEN p.amount ELSE 0.0 END), 0.0) AS paid "
            "FROM i LEFT JOIN p ON p.invoice_id = i.id "
            "WHERE i.status IN ('open', 'partial') "
            "AND EXISTS (SELECT 1 FROM o WHERE o.id = i.order_id AND o.status <> 'cancelled') "
            "GROUP BY i.id "
            "ORDER BY i.id"
        )
        q_fallback = q_fused.replace(
            "WHERE i.status IN ('open', 'partial')",
            "WHERE i.status IN ('open', 'partial') AND COALESCE(i.id, i.id) = i.id",
        )
        self.assertEqual(
            _norm_rows(_run_arterial_sqlite(setup + [q_fused])),
            _norm_rows(_run_arterial_sqlite(setup + [q_fallback])),
        )


class TestUnpaidInvoiceLivePG17Parity(unittest.TestCase):
    def test_scale_10_parity_against_live_pg17(self) -> None:
        pg_bin = os.environ.get("PG_BIN")
        if not pg_bin:
            found = shutil.which("postgres") or shutil.which("initdb")
            if not found:
                self.skipTest("PG_BIN / postgres not available")
            pg_bin = os.path.dirname(os.path.realpath(found))
        pg_lib = os.environ.get("PG_LIB")
        arterial_bin = _resolve_arterial_bin()
        schema_stmts = be._load_schema_statements()
        seed_stmts, _counts, _dims = be.generate_seed_data(10)
        tmpdir = tempfile.mkdtemp(prefix="asql_s58_livepg_")
        art_proc = None
        art_client = None
        pg_client = None
        pg_started = False
        pgdata = os.path.join(tmpdir, "pgdata")
        sockdir = os.path.join(tmpdir, "pgsock")
        logfile = os.path.join(tmpdir, "postgres.log")
        env = be._build_pg_env(pg_lib)
        try:
            os.makedirs(sockdir, exist_ok=True)
            db_path = os.path.join(tmpdir, "art.db")
            art_proc, art_port = pg_oracle._start_arterial_server(
                str(REPO_ROOT), arterial_bin, db_path
            )
            art_client = pg_oracle.PgWireClient(
                pg_oracle.PG_DEFAULT_HOST, art_port,
                user=pg_oracle.PG_DEFAULT_USER, database=pg_oracle.PG_DEFAULT_DB, timeout=30.0
            )
            initdb = os.path.join(pg_bin, "initdb")
            pg_ctl = os.path.join(pg_bin, "pg_ctl")
            subprocess.run(
                [initdb, "-D", pgdata, "-U", pg_oracle.PG_DEFAULT_USER,
                 "--auth=trust", "--encoding=UTF8", "--no-sync"],
                env=env, check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE
            )
            pg_port = pg_oracle._pick_free_port(pg_oracle.PG_DEFAULT_HOST)
            opts = f"-h {pg_oracle.PG_DEFAULT_HOST} -p {pg_port} -k {sockdir} -c fsync=on -c synchronous_commit=on"
            subprocess.run(
                [pg_ctl, "-D", pgdata, "-l", logfile, "-o", opts, "-w", "start"],
                env=env, check=True, stdout=subprocess.PIPE, stderr=subprocess.PIPE
            )
            pg_started = True
            pg_client = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, pg_port)
            for label, cli in (("arterial", art_client), ("pg", pg_client)):
                for s in schema_stmts:
                    be._exec_pg(cli, s, label=label)
                be._exec_pg(cli, "BEGIN", label=label)
                for s in seed_stmts:
                    be._exec_pg(cli, s, label=label)
                be._exec_pg(cli, "COMMIT", label=label)
            art_res = be._exec_pg(art_client, be.SQL_UNPAID_INVOICE_RECONCILE, label="arterial")
            pg_res = be._exec_pg(pg_client, be.SQL_UNPAID_INVOICE_RECONCILE, label="pg")
            self.assertEqual(art_res["columns"], pg_res["columns"])
            self.assertEqual(_norm_rows(art_res["rows"]), _norm_rows(pg_res["rows"]))
            self.assertEqual(len(art_res["rows"]), 50)
        finally:
            if art_client is not None:
                art_client.close()
            if pg_client is not None:
                pg_client.close()
            if art_proc is not None and art_proc.poll() is None:
                art_proc.terminate()
                try:
                    art_proc.wait(timeout=10)
                except Exception:
                    art_proc.kill()
                    art_proc.wait(timeout=5)
            if pg_started:
                subprocess.run(
                    [os.path.join(pg_bin, "pg_ctl"), "-D", pgdata, "-m", "immediate", "-w", "stop"],
                    env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE
                )
            shutil.rmtree(tmpdir, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
