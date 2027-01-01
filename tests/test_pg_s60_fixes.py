#!/usr/bin/env python3
"""Tests for Slice S60: PG ln/exp errors & special floats, sum(float8) formatting,
and SQLite bare-column MIN/MAX + mixed-affinity hash-join coercion."""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""


def run_sql(
    sql: str,
    dialect: str = "pg",
    timeout: int = 30,
) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    env["ASQL_DIALECT"] = dialect
    return subprocess.run(
        [str(BIN_PATH), "--memory", "-c", sql],
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )


@unittest.skipUnless(
    BIN_PATH.is_file() and bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "bin/arterial-sql or arterial binary unavailable",
)
class TestPgS60Fixes(unittest.TestCase):
    def _assert_err(self, sql: str, code: str, msg_substr: str = "", dialect: str = "pg") -> None:
        res = run_sql(sql, dialect=dialect)
        self.assertNotEqual(res.returncode, 0, f"expected {code} for {sql!r}, got stdout={res.stdout!r}")
        self.assertIn(code, res.stderr, f"expected SQLSTATE {code} in {res.stderr!r} for {sql!r}")
        if msg_substr:
            self.assertIn(msg_substr.lower(), res.stderr.lower(), f"missing {msg_substr!r} in {res.stderr!r}")

    def _assert_ok(self, sql: str, expected_lines: list[str], dialect: str = "pg") -> None:
        res = run_sql(sql, dialect=dialect)
        self.assertEqual(res.returncode, 0, f"sql={sql!r}\nstderr={res.stderr}")
        got = res.stdout.strip().splitlines() if res.stdout.strip() else []
        self.assertEqual(got, expected_lines, f"sql={sql!r}")

    # 1. PG ln() and exp() domain / range errors and special floats
    def test_pg_ln_errors_and_specials(self) -> None:
        self._assert_err("SELECT ln(0.0::float8);", "2201E", "cannot take logarithm of zero")
        self._assert_err("SELECT ln(-0.0::float8);", "2201E", "cannot take logarithm of zero")
        self._assert_err("SELECT ln(-34.84::float8);", "2201E", "cannot take logarithm of a negative number")
        self._assert_err("SELECT ln('-Infinity'::float8);", "2201E", "cannot take logarithm of a negative number")
        self._assert_err("SELECT ln('abc');", "22P02", "invalid input syntax for type double precision")
        self._assert_ok("SELECT ln('Infinity'::float8), ln('NaN'::float8), ln(NULL);", ["Infinity\tNaN\t\\N"])

    def test_pg_exp_errors_and_specials(self) -> None:
        self._assert_err("SELECT exp(-1000.0::float8);", "22003", "value out of range: underflow")
        self._assert_err("SELECT exp(-745.1332191019412::float8);", "22003", "value out of range: underflow")
        self._assert_err("SELECT exp(-1.2345678901234e+200::float8);", "22003", "value out of range: underflow")
        self._assert_err("SELECT exp(710.0::float8);", "22003", "value out of range: overflow")
        self._assert_err("SELECT exp(1.2345678901234e+200::float8);", "22003", "value out of range: overflow")
        self._assert_err("SELECT exp('abc');", "22P02", "invalid input syntax for type double precision")
        self._assert_ok(
            "SELECT exp('Infinity'::float8), exp('-Infinity'::float8), exp('NaN'::float8), exp(NULL);",
            ["Infinity\t0.0\tNaN\t\\N"],
        )

    def test_sqlite_ln_exp_preserved(self) -> None:
        self._assert_ok(
            "SELECT ln(0.0), ln(-1.0), exp(-1000.0), exp(1000.0);",
            ["\\N\t\\N\t0.0\t\\N"],
            dialect="sqlite",
        )

    # 2. SQLite bare-column MIN/MAX winning row
    def test_sqlite_bare_col_minmax_winning_row(self) -> None:
        sql = (
            "CREATE TABLE bm(g INT, label TEXT, v INT);"
            "INSERT INTO bm VALUES (1, 'first', 10), (1, 'winner', 20), (1, 'tie', 20), (1, 'low', 5),"
            "(2, 'n1', NULL), (2, 'n2', NULL);"
            "SELECT g, label, MAX(v) FROM bm GROUP BY g ORDER BY g;"
        )
        self._assert_ok(sql, ["1\twinner\t20", "2\tn1\t\\N"], dialect="sqlite")

        sql_min = (
            "CREATE TABLE bm(g INT, label TEXT, v INT);"
            "INSERT INTO bm VALUES (1, 'first', 10), (1, 'winner', 20), (1, 'low', 5);"
            "SELECT g, label, MIN(v), COUNT(*) FROM bm GROUP BY g ORDER BY g;"
        )
        self._assert_ok(sql_min, ["1\tlow\t5\t3"], dialect="sqlite")

        # Ungrouped bare column with single MAX(v)
        sql_ug = (
            "CREATE TABLE bm(label TEXT, v INT);"
            "INSERT INTO bm VALUES ('a', 10), ('best', 99), ('c', 20);"
            "SELECT label, MAX(v) FROM bm;"
        )
        self._assert_ok(sql_ug, ["best\t99"], dialect="sqlite")

    # 3. SQLite mixed-affinity hash-join coercion
    def test_sqlite_mixed_affinity_joins(self) -> None:
        sql_ib = (
            "CREATE TABLE jl(k INTEGER, g INTEGER);"
            "CREATE TABLE jr(k BLOB);"
            "INSERT INTO jl VALUES (1, 7), (2, 8);"
            "INSERT INTO jr VALUES ('1'), (X'32');"
            "SELECT jl.g, COUNT(*) FROM jl JOIN jr ON jl.k = jr.k GROUP BY jl.g ORDER BY jl.g;"
        )
        self._assert_ok(sql_ib, ["7\t1"], dialect="sqlite")

        sql_it = (
            "CREATE TABLE jl(k INTEGER, g INTEGER);"
            "CREATE TABLE jt(k TEXT);"
            "INSERT INTO jl VALUES (1, 7);"
            "INSERT INTO jt VALUES ('1');"
            "SELECT jl.g, COUNT(*) FROM jl JOIN jt ON jl.k = jt.k GROUP BY jl.g ORDER BY jl.g;"
        )
        self._assert_ok(sql_it, ["7\t1"], dialect="sqlite")

        sql_using = (
            "CREATE TABLE jl(k INTEGER, g INTEGER);"
            "CREATE TABLE jr(k BLOB);"
            "INSERT INTO jl VALUES (1, 7);"
            "INSERT INTO jr VALUES ('1');"
            "SELECT jl.g, COUNT(*) FROM jl JOIN jr USING (k) GROUP BY jl.g;"
        )
        self._assert_ok(sql_using, ["7\t1"], dialect="sqlite")

    # 4. PG sum(float8) integer formatting without breaking sum(numeric)
    def test_pg_sum_float8_integer_formatting(self) -> None:
        sql = (
            "CREATE TABLE regr_test (x float8, y float8);"
            "INSERT INTO regr_test VALUES (10,150),(20,250),(30,350),(80,540),(100,200);"
            "SELECT count(*), sum(x), regr_sxx(y,x), sum(y), regr_syy(y,x), regr_sxy(y,x) "
            "FROM regr_test WHERE x IN (10,20,30,80);"
            "SELECT count(*), sum(x), regr_sxx(y,x), sum(y), regr_syy(y,x), regr_sxy(y,x) "
            "FROM regr_test;"
        )
        self._assert_ok(
            sql,
            [
                "4\t140\t2900\t1290\t83075\t15050",
                "5\t240\t6280\t1490\t95080\t8680",
            ],
        )

        # Ensure CTE shadowing base table does not mistakenly coerce CTE numeric column.
        sql_cte = (
            "CREATE TABLE shadow_t (x float8);"
            "INSERT INTO shadow_t VALUES (1.0);"
            "WITH shadow_t(x) AS (VALUES (0.1), (0.2), (-0.3)) "
            "SELECT sum(x) FROM shadow_t;"
        )
        self._assert_ok(sql_cte, ["0.0"])

    def test_sqlite_minmax_winning_row_volatile_and_filter(self) -> None:
        # P1-13: winning row captured in single pass without re-evaluating random() or filters.
        sql = (
            "CREATE TABLE tr (id INT);"
            "INSERT INTO tr VALUES (1), (2), (3), (4), (5);"
            "SELECT id, MAX(random()) FROM tr;"
        )
        res = run_sql(sql, dialect="sqlite")
        self.assertEqual(res.returncode, 0, f"stderr={res.stderr}")
        lines = res.stdout.strip().splitlines()
        self.assertEqual(len(lines), 1)
        rid, rval = lines[0].split("\t")
        self.assertIn(rid, {"1", "2", "3", "4", "5"})
        self.assertNotEqual(rval, "\\N")
        int(rval)

        sql_filt = (
            "CREATE TABLE tf (g INT, label TEXT, v INT, keep INT);"
            "INSERT INTO tf VALUES (1, 'skip', 100, 0), (1, 'win', 20, 1), (1, 'tie', 20, 1), (1, 'low', 5, 1);"
            "SELECT g, label, MAX(v) FILTER (WHERE keep = 1) FROM tf GROUP BY g;"
        )
        self._assert_ok(sql_filt, ["1\twin\t20"], dialect="sqlite")

    def test_pg_exp_ln_extreme_numeric_no_raw_cl_error(self) -> None:
        # P1-14: extreme numeric inputs to exp/ln must map to SQLSTATE 22003 (or 2201E),
        # never leaking a raw CL condition.
        self._assert_err("SELECT exp(710.0::float8);", "22003", "value out of range: overflow")
        self._assert_err("SELECT exp(1e308 * 10);", "22003", "value out of range: overflow")
        self._assert_err("SELECT ln(1e308 * 10);", "22003", "value out of range: overflow")
        self._assert_err("SELECT exp(999999999999999999999::numeric);", "22003", "value out of range: overflow")


if __name__ == "__main__":
    unittest.main()
