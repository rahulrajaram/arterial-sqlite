#!/usr/bin/env python3
"""Correctness & edge-case tests for per-statement correlated EXISTS / COUNT(*) hash indexes.

Compares arterial-sql (pgwire) against sqlite3 across:
  - EXISTS and NOT EXISTS with single equality + residual filter
  - NULL keys on both inner and outer sides
  - Duplicate inner keys & empty inner tables
  - Extra correlated comparison conjuncts (1 and >1)
  - Correlated scalar COUNT(*) with equality only, 1 cmp, and >1 cmps
  - Statement isolation: DML mutations between queries never see stale caches
  - NOCASE collation matching
"""
from __future__ import annotations

import os
import pathlib
import shutil
import sqlite3
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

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


class TestCorrelatedSubqueryHashIndexes(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmpdir = tempfile.mkdtemp(prefix="asql_corr_test_")
        cls.db_path = os.path.join(cls.tmpdir, "test.db")
        arterial_bin = _resolve_arterial_bin()
        cls.proc, cls.port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), arterial_bin, cls.db_path
        )
        cls.client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            cls.port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )
        cls.sq = sqlite3.connect(":memory:")

    @classmethod
    def tearDownClass(cls) -> None:
        try:
            if getattr(cls, "client", None) is not None:
                cls.client.close()
        finally:
            try:
                proc = getattr(cls, "proc", None)
                if proc is not None and proc.poll() is None:
                    proc.terminate()
                    try:
                        proc.wait(timeout=10)
                    except Exception:
                        proc.kill()
                        proc.wait(timeout=5)
            finally:
                try:
                    cls.sq.close()
                finally:
                    shutil.rmtree(cls.tmpdir, ignore_errors=True)

    def _assert_matches_sqlite(self, sql: str) -> None:
        stmts = [s.strip() for s in sql.split(";") if s.strip()]
        sq_cur = self.sq.cursor()
        for stmt in stmts:
            sq_cur.execute(stmt)
            is_select = sq_cur.description is not None
            expected = (
                [["NULL" if v is None else str(v) for v in row] for row in sq_cur.fetchall()]
                if is_select
                else None
            )
            res = self.client.simple_query(stmt)
            self.assertIsNone(
                res["sqlstate"],
                f"arterial error [{res['sqlstate']}] {res.get('error_message')} for: {stmt}",
            )
            if is_select:
                got = [
                    ["NULL" if v is None else str(v) for v in row]
                    for row in res["rows"]
                ]
                self.assertEqual(got, expected, f"mismatch for SQL:\n{stmt}")

    def test_exists_not_exists_nulls_and_residuals(self) -> None:
        sql = """
        CREATE TABLE orders (id INT PRIMARY KEY, status TEXT, amt INT);
        CREATE TABLE invoices (id INT PRIMARY KEY, order_id INT, state TEXT);
        INSERT INTO orders VALUES (1, 'paid', 100), (2, 'cancelled', 200), (3, 'open', 300), (4, 'open', NULL);
        INSERT INTO invoices VALUES (10, 1, 'open'), (11, 2, 'open'), (12, 3, 'open'), (13, 99, 'open'), (14, NULL, 'open');

        SELECT i.id FROM invoices i
        WHERE EXISTS (SELECT 1 FROM orders o WHERE o.id = i.order_id AND o.status <> 'cancelled')
        ORDER BY i.id;

        SELECT i.id FROM invoices i
        WHERE NOT EXISTS (SELECT 1 FROM orders o WHERE o.id = i.order_id AND o.status <> 'cancelled')
        ORDER BY i.id;

        SELECT i.id FROM invoices i
        WHERE EXISTS (SELECT 1 FROM orders o WHERE o.id = i.order_id AND o.amt > 150)
        ORDER BY i.id;
        """
        self._assert_matches_sqlite(sql)

    def test_exists_extra_correlated_cmp_and_empty_table(self) -> None:
        sql = """
        CREATE TABLE a (id INT, grp INT, val INT);
        CREATE TABLE b (id INT, grp INT, val INT);
        CREATE TABLE empty_t (grp INT, val INT);
        INSERT INTO a VALUES (1, 10, 5), (2, 10, 20), (3, 20, 1), (4, NULL, 1);
        INSERT INTO b VALUES (10, 10, 10), (11, 10, 10), (12, 20, 0), (13, 20, NULL);

        SELECT a.id FROM a
        WHERE EXISTS (SELECT 1 FROM b WHERE b.grp = a.grp AND b.val > a.val)
        ORDER BY a.id;

        SELECT a.id FROM a
        WHERE EXISTS (SELECT 1 FROM b WHERE b.grp = a.grp AND b.val > a.val AND b.id < 11)
        ORDER BY a.id;

        SELECT a.id FROM a
        WHERE NOT EXISTS (SELECT 1 FROM empty_t e WHERE e.grp = a.grp)
        ORDER BY a.id;
        """
        self._assert_matches_sqlite(sql)

    def test_scalar_count_eq_cmp1_cmp2_and_nulls(self) -> None:
        sql = """
        CREATE TABLE products (id INT, tenant INT, price INT, active INT);
        INSERT INTO products VALUES
          (1, 1, 100, 1), (2, 1, 200, 1), (3, 1, 200, 0), (4, 1, 300, 1), (5, 1, NULL, 1),
          (6, 2, 50, 1), (7, 2, 50, 1),
          (8, NULL, 999, 1);

        SELECT p.id,
               (SELECT COUNT(*) FROM products p2 WHERE p2.tenant = p.tenant) AS same_tenant
        FROM products p ORDER BY p.id;

        SELECT p.id,
               (SELECT COUNT(*) FROM products p2 WHERE p2.tenant = p.tenant AND p2.price > p.price) AS higher_price
        FROM products p ORDER BY p.id;

        SELECT p.id,
               (SELECT COUNT(*) FROM products p2 WHERE p2.tenant = p.tenant AND p2.price > p.price AND p2.active = 1) AS active_higher
        FROM products p ORDER BY p.id;

        SELECT p.id,
               (SELECT COUNT(*) FROM products p2 WHERE p2.tenant = p.tenant AND p2.price >= p.price AND p2.id <> p.id) AS cmp2
        FROM products p ORDER BY p.id;

        SELECT p.id FROM products p
        WHERE (SELECT COUNT(*) FROM products p2 WHERE p2.tenant = p.tenant AND p2.price > p.price) < 2
        ORDER BY p.id;
        """
        self._assert_matches_sqlite(sql)

    def test_statement_isolation_across_dml(self) -> None:
        sql = """
        CREATE TABLE parent (id INT PRIMARY KEY);
        CREATE TABLE child (id INT PRIMARY KEY, pid INT, ok INT);
        INSERT INTO parent VALUES (1), (2), (3);
        INSERT INTO child VALUES (10, 1, 1);

        SELECT p.id, (SELECT COUNT(*) FROM child c WHERE c.pid = p.id) FROM parent p ORDER BY p.id;
        INSERT INTO child VALUES (11, 2, 1), (12, 2, 1);
        SELECT p.id, (SELECT COUNT(*) FROM child c WHERE c.pid = p.id) FROM parent p ORDER BY p.id;
        SELECT p.id FROM parent p WHERE EXISTS (SELECT 1 FROM child c WHERE c.pid = p.id AND c.ok = 1) ORDER BY p.id;
        DELETE FROM child WHERE pid = 1;
        SELECT p.id FROM parent p WHERE EXISTS (SELECT 1 FROM child c WHERE c.pid = p.id AND c.ok = 1) ORDER BY p.id;
        UPDATE child SET ok = 0 WHERE pid = 2;
        SELECT p.id FROM parent p WHERE EXISTS (SELECT 1 FROM child c WHERE c.pid = p.id AND c.ok = 1) ORDER BY p.id;
        """
        self._assert_matches_sqlite(sql)

    def test_nocase_collation(self) -> None:
        sql = """
        CREATE TABLE u (id INT, email TEXT COLLATE NOCASE);
        CREATE TABLE s (id INT, email TEXT COLLATE NOCASE);
        INSERT INTO u VALUES (1, 'Alice@Example.com'), (2, 'bob@example.com');
        INSERT INTO s VALUES (10, 'alice@example.com');

        SELECT u.id FROM u WHERE EXISTS (SELECT 1 FROM s WHERE s.email = u.email) ORDER BY u.id;
        SELECT u.id, (SELECT COUNT(*) FROM s WHERE s.email = u.email) FROM u ORDER BY u.id;
        """
        self._assert_matches_sqlite(sql)


if __name__ == "__main__":
    unittest.main()
