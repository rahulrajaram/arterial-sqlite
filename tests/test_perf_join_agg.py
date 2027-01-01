#!/usr/bin/env python3
"""Equivalence and edge-case tests for S41 join/aggregate optimizations.

Verifies that compiled IN/CASE nodes, bounded PG decimal-parts caching,
single-pass compiled aggregation, aggregate deduplication, optimized hash join,
and pure inner-join WHERE pushdown preserve exact PostgreSQL/SQLite semantics
across NULLs, empty groups, FILTER (WHERE ...) matching 0 rows,
COUNT(DISTINCT) with NULLs, duplicate aggregates with distinct FILTERs,
ambiguous unqualified columns in INNER JOIN WHERE, and multi-table joins.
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
from typing import Any

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import bench_ecommerce as be  # noqa: E402
import pg_oracle  # noqa: E402

DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or "/fast/tmp/arterial-c56/arterial"


class PerfJoinAggTest(unittest.TestCase):
    proc: subprocess.Popen[bytes] | None = None
    client: pg_oracle.PgWireClient | None = None
    tmpdir: tempfile.TemporaryDirectory[str] | None = None

    @classmethod
    def setUpClass(cls) -> None:
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s41_test_", dir="/fast/tmp")
        db_path = os.path.join(cls.tmpdir.name, "test.db")
        cls.proc, port = pg_oracle._start_arterial_server(str(REPO_ROOT), DEFAULT_ARTERIAL, db_path)
        cls.client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.client is not None:
            cls.client.close()
        if cls.proc is not None:
            cls.proc.terminate()
            try:
                cls.proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls.proc.kill()
                cls.proc.wait(timeout=5)
            if cls.proc.stdout is not None:
                cls.proc.stdout.close()
            if cls.proc.stderr is not None:
                cls.proc.stderr.close()
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()

    def _q(self, sql: str) -> list[list[str | None]]:
        assert self.client is not None
        res = self.client.simple_query(sql)
        self.assertIsNone(
            res["sqlstate"],
            f"Unexpected SQL error [{res['sqlstate']}] {res.get('error_message')} for: {sql}",
        )
        return res["rows"]

    def _q_err(self, sql: str) -> str:
        assert self.client is not None
        res = self.client.simple_query(sql)
        self.assertIsNotNone(res["sqlstate"], f"Expected error for: {sql}")
        return str(res["sqlstate"])

    def test_empty_groups_and_zero_match_filter(self) -> None:
        self._q("DROP TABLE IF EXISTS s41_empty")
        self._q("CREATE TABLE s41_empty (id INTEGER PRIMARY KEY, grp TEXT, val INTEGER, amt NUMERIC(10, 2))")
        rows = self._q(
            "SELECT "
            "COUNT(*) AS c_star, "
            "COUNT(val) AS c_val, "
            "SUM(val) AS s_val, "
            "AVG(val) AS a_val, "
            "MIN(val) AS mn_val, "
            "MAX(val) AS mx_val, "
            "COUNT(*) FILTER (WHERE val > 0) AS cf_star, "
            "SUM(amt) FILTER (WHERE val > 0) AS sf_amt, "
            "BOOL_AND(val > 0) AS ba, "
            "BOOL_OR(val > 0) AS bo, "
            "STRING_AGG(grp, ',') AS sg "
            "FROM s41_empty"
        )
        self.assertEqual(
            rows,
            [["0", "0", None, None, None, None, "0", None, None, None, None]],
        )

    def test_filter_zero_match_and_null_predicate_per_group(self) -> None:
        self._q("DROP TABLE IF EXISTS s41_fil")
        self._q("CREATE TABLE s41_fil (id INTEGER PRIMARY KEY, grp TEXT, tag TEXT, amt NUMERIC(10, 2))")
        self._q(
            "INSERT INTO s41_fil VALUES "
            "(1, 'a', 'paid', 10.10), "
            "(2, 'a', NULL, 20.20), "
            "(3, 'a', 'pending', 0.00), "
            "(4, 'b', NULL, NULL), "
            "(5, 'b', 'cancelled', 5.50), "
            "(6, 'c', 'refunded', 0.00)"
        )
        rows = self._q(
            "SELECT grp, "
            "COUNT(*) AS n, "
            "COUNT(*) FILTER (WHERE tag = 'paid') AS c_paid, "
            "COUNT(*) FILTER (WHERE tag = 'missing') AS c_miss, "
            "COUNT(*) FILTER (WHERE tag IN ('paid', 'pending')) AS c_in, "
            "COUNT(tag) FILTER (WHERE tag = 'paid') AS c_tag_paid, "
            "COUNT(DISTINCT tag) AS cd_tag, "
            "COUNT(DISTINCT tag) FILTER (WHERE tag <> 'cancelled') AS cd_nocancel, "
            "SUM(amt) FILTER (WHERE tag = 'missing') AS s_miss, "
            "COALESCE(SUM(CASE WHEN tag = 'paid' THEN amt ELSE 0.00 END), 0.00) AS s_paid, "
            "MIN(amt) FILTER (WHERE tag = 'missing') AS mn_miss, "
            "MAX(amt) FILTER (WHERE tag = 'missing') AS mx_miss, "
            "BOOL_AND(tag = 'paid') AS ba_nn, "
            "BOOL_OR(tag = 'cancelled') AS bo_nn "
            "FROM s41_fil "
            "GROUP BY grp "
            "ORDER BY grp"
        )
        self.assertEqual(len(rows), 3)
        # grp 'a': n=3, paid=1, miss=0, in=2, tag_paid=1, cd=2, cd_nocancel=2, s_miss=NULL, s_paid=10.10, mn/mx=NULL, ba=f, bo=f
        self.assertEqual(rows[0][:10], ["a", "3", "1", "0", "2", "1", "2", "2", None, "10.10"])
        self.assertEqual(rows[0][10:], [None, None, "f", "f"])
        # grp 'b': n=2, paid=0, miss=0, in=0, tag_paid=0, cd=1, cd_nocancel=0, s_miss=NULL, s_paid=0.00, mn/mx=NULL, ba=f, bo=t
        self.assertEqual(rows[1][:10], ["b", "2", "0", "0", "0", "0", "1", "0", None, "0.00"])
        self.assertEqual(rows[1][10:], [None, None, "f", "t"])
        # grp 'c': n=1, paid=0, miss=0, in=0, tag_paid=0, cd=1, cd_nocancel=1, s_miss=NULL, s_paid=0.00, mn/mx=NULL, ba=f, bo=f
        self.assertEqual(rows[2][:10], ["c", "1", "0", "0", "0", "0", "1", "1", None, "0.00"])
        self.assertEqual(rows[2][10:], [None, None, "f", "f"])

    def test_distinct_agg_dedup_respects_different_filters(self) -> None:
        self._q("DROP TABLE IF EXISTS s41_dup")
        self._q("CREATE TABLE s41_dup (id INTEGER PRIMARY KEY, k INTEGER, st TEXT)")
        self._q(
            "INSERT INTO s41_dup VALUES "
            "(1, 10, 'paid'), (2, 10, 'paid'), (3, 20, 'paid'), "
            "(4, 10, 'pending'), (5, 30, 'pending'), (6, NULL, 'paid')"
        )
        rows = self._q(
            "SELECT "
            "COUNT(DISTINCT k) AS cd_all, "
            "COUNT(DISTINCT k) FILTER (WHERE st = 'paid') AS cd_paid, "
            "COUNT(DISTINCT k) FILTER (WHERE st = 'pending') AS cd_pend "
            "FROM s41_dup "
            "HAVING COUNT(DISTINCT k) = 3"
        )
        self.assertEqual(rows, [["3", "2", "2"]])

    def test_compiled_in_and_case_null_semantics(self) -> None:
        self._q("DROP TABLE IF EXISTS s41_in")
        self._q("CREATE TABLE s41_in (id INTEGER PRIMARY KEY, code TEXT, n INTEGER)")
        self._q("INSERT INTO s41_in VALUES (1, 'a', 1), (2, 'b', 2), (3, NULL, NULL), (4, 'c', 3)")
        # x IN ('a', NULL): 'a' -> TRUE, 'b'/NULL/'c' -> NULL/FALSE (excluded by WHERE)
        self.assertEqual(
            self._q("SELECT id FROM s41_in WHERE code IN ('a', NULL) ORDER BY id"),
            [["1"]],
        )
        # x NOT IN ('a', NULL): never TRUE for any row!
        self.assertEqual(
            self._q("SELECT id FROM s41_in WHERE code NOT IN ('a', NULL) ORDER BY id"),
            [],
        )
        # NULL IN ('a', 'b') -> NULL (excluded); id=4 matches 'c'
        self.assertEqual(
            self._q("SELECT id FROM s41_in WHERE code IN ('c', 'z') ORDER BY id"),
            [["4"]],
        )
        # Simple CASE with NULL operand and missing ELSE
        self.assertEqual(
            self._q(
                "SELECT id, CASE code WHEN 'a' THEN 10 WHEN NULL THEN 99 WHEN 'b' THEN 20 END "
                "FROM s41_in ORDER BY id"
            ),
            [["1", "10"], ["2", "20"], ["3", None], ["4", None]],
        )
        # Searched CASE with IN inside WHEN
        self.assertEqual(
            self._q(
                "SELECT id, CASE WHEN code IN ('a', 'c') THEN 'hit' WHEN code IS NULL THEN 'null' ELSE 'miss' END "
                "FROM s41_in ORDER BY id"
            ),
            [["1", "hit"], ["2", "miss"], ["3", "null"], ["4", "hit"]],
        )

    def test_exact_pg_decimal_mixed_int_and_float_sums(self) -> None:
        self._q("DROP TABLE IF EXISTS s41_dec")
        self._q("CREATE TABLE s41_dec (id INTEGER PRIMARY KEY, grp TEXT, amt NUMERIC(12, 2))")
        self._q(
            "INSERT INTO s41_dec VALUES "
            "(1, 'mix', 1), (2, 'mix', 0.10), (3, 'mix', 0.20), "
            "(4, 'zero', 0.00), (5, 'zero', 0.00), (6, 'zero', 0), "
            "(7, 'zfirst', 0.00), (8, 'zfirst', 1), (9, 'zfirst', 0.20), "
            "(10, 'neg', 100.10), (11, 'neg', -50.05), (12, 'neg', -50.05)"
        )
        rows = self._q(
            "SELECT grp, COUNT(*), SUM(amt) FROM s41_dec GROUP BY grp ORDER BY grp"
        )
        self.assertEqual(
            rows,
            [
                ["mix", "3", "1.30"],
                ["neg", "3", "0.00"],
                ["zero", "3", "0.00"],
                ["zfirst", "3", "1.20"],
            ],
        )

    def test_join_types_residual_and_ambiguous_where_pushdown(self) -> None:
        self._q("DROP TABLE IF EXISTS s41_r")
        self._q("DROP TABLE IF EXISTS s41_l")
        self._q("CREATE TABLE s41_l (id INTEGER PRIMARY KEY, k INTEGER, tag TEXT)")
        self._q("CREATE TABLE s41_r (id INTEGER PRIMARY KEY, k INTEGER, lbl TEXT, flag INTEGER)")
        self._q("INSERT INTO s41_l VALUES (1, 1, 'keep'), (2, 2, 'drop'), (3, NULL, 'keep'), (4, 3, 'keep')")
        self._q("INSERT INTO s41_r VALUES (10, 1, 'r1', 1), (11, 1, 'r2', 0), (12, 4, 'r4', 1), (13, NULL, 'rn', 1)")

        # Ambiguous unqualified column in INNER JOIN WHERE must still raise 42702
        self.assertEqual(
            self._q_err("SELECT l.id, r.id FROM s41_l l INNER JOIN s41_r r ON r.k = l.k WHERE id = 1"),
            "42702",
        )
        # Inner join with single-table pushdown + residual ON predicate
        self.assertEqual(
            self._q(
                "SELECT l.id, r.id, r.lbl FROM s41_l l "
                "INNER JOIN s41_r r ON r.k = l.k AND r.flag = 1 "
                "WHERE l.tag = 'keep' ORDER BY l.id, r.id"
            ),
            [["1", "10", "r1"]],
        )
        # LEFT JOIN preserves unmatched left rows (including NULL key)
        self.assertEqual(
            self._q(
                "SELECT l.id, r.id FROM s41_l l "
                "LEFT JOIN s41_r r ON r.k = l.k AND r.flag = 1 "
                "ORDER BY l.id, r.id"
            ),
            [["1", "10"], ["2", None], ["3", None], ["4", None]],
        )
        # RIGHT JOIN preserves unmatched right rows in order
        self.assertEqual(
            self._q(
                "SELECT l.id, r.id FROM s41_l l "
                "RIGHT JOIN s41_r r ON r.k = l.k AND r.flag = 1 "
                "ORDER BY r.id, l.id"
            ),
            [["1", "10"], [None, "11"], [None, "12"], [None, "13"]],
        )
        # FULL JOIN preserves both unmatched sides
        self.assertEqual(
            self._q(
                "SELECT l.id, r.id FROM s41_l l "
                "FULL JOIN s41_r r ON r.k = l.k AND r.flag = 1 "
                "ORDER BY l.id NULLS LAST, r.id NULLS LAST"
            ),
            [
                ["1", "10"],
                ["2", None],
                ["3", None],
                ["4", None],
                [None, "11"],
                [None, "12"],
                [None, "13"],
            ],
        )

    def test_ecommerce_queries_exact_equivalence_vs_sqlite(self) -> None:
        schema_stmts = be._load_schema_statements()
        seed_stmts, _counts, _dims = be.generate_seed_data(5)
        for stmt in schema_stmts:
            self._q(stmt)
        self._q("BEGIN")
        for stmt in seed_stmts:
            self._q(stmt)
        self._q("COMMIT")

        sq = sqlite3.connect(":memory:")
        try:
            cur = sq.cursor()
            for stmt in schema_stmts:
                cur.execute(stmt)
            cur.execute("BEGIN")
            for stmt in seed_stmts:
                cur.execute(stmt)
            cur.execute("COMMIT")

            for name, sql, dec_cols in (
                ("revenue_rollup", be.SQL_REVENUE_ROLLUP, {4}),
                ("cohort_funnel", be.SQL_COHORT_FUNNEL, {6}),
                ("double_entry_ledger_check", be.SQL_DOUBLE_ENTRY_LEDGER_CHECK, {2}),
            ):
                art_rows = self._q(sql)
                sq_rows = cur.execute(sql).fetchall()
                self.assertEqual(len(art_rows), len(sq_rows), f"{name}: row count mismatch")
                for idx, (ar, sr) in enumerate(zip(art_rows, sq_rows)):
                    for col_i, (av, sv) in enumerate(zip(ar, sr)):
                        if col_i in dec_cols:
                            self.assertAlmostEqual(
                                float(Decimal(str(av))),
                                float(sv),
                                places=2,
                                msg=f"{name}[{idx}][{col_i}]: art={av} sq={sv}",
                            )
                            if name == "double_entry_ledger_check":
                                self.assertEqual(Decimal(str(av)), Decimal("0.00"))
                        else:
                            self.assertEqual(
                                str(av) if av is not None else None,
                                str(sv) if sv is not None else None,
                                msg=f"{name}[{idx}][{col_i}]: art={av} sq={sv}",
                            )
        finally:
            sq.close()


if __name__ == "__main__":
    unittest.main()
