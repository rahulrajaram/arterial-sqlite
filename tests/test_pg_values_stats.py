#!/usr/bin/env python3
"""Unit tests for PG 17.12 stats/any_value/bitwise aggregates and scalar helpers (S51)."""

from __future__ import annotations

import math
import os
import pathlib
import shutil
import statistics
import subprocess
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""


def run_sql(
    sql: str,
    dialect: str | None = "pg",
    timeout: int = 30,
) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    if dialect is None:
        env.pop("ASQL_DIALECT", None)
    else:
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
class TestPgValuesStats(unittest.TestCase):
    def _assert_pg(self, sql: str, expected: str) -> None:
        with self.subTest(dialect="pg", sql=sql):
            res = run_sql(sql, dialect="pg")
            self.assertEqual(res.returncode, 0, res.stderr)
            self.assertEqual(res.stdout.strip(), expected)

    def _assert_pg_err(self, sql: str, expected_code: str) -> None:
        with self.subTest(dialect="pg", sql=sql, expected_code=expected_code):
            res = run_sql(sql, dialect="pg")
            self.assertNotEqual(res.returncode, 0, f"expected error, got stdout={res.stdout!r}")
            self.assertIn(expected_code, res.stderr, res.stderr)

    def _assert_sqlite_err(self, sql: str) -> None:
        with self.subTest(dialect="sqlite", sql=sql):
            res = run_sql(sql, dialect="sqlite")
            self.assertNotEqual(res.returncode, 0, f"expected sqlite error, got stdout={res.stdout!r}")

    def test_stats_empty_and_all_null(self) -> None:
        sql_empty = """
        CREATE TABLE s_empty (b FLOAT);
        SELECT var_pop(b), var_samp(b), variance(b), stddev_pop(b), stddev_samp(b), stddev(b)
        FROM s_empty;
        """
        self._assert_pg(sql_empty, "\t".join(["\\N"] * 6))

        sql_nulls = """
        CREATE TABLE s_null (b FLOAT);
        INSERT INTO s_null VALUES (NULL), (NULL), (NULL);
        SELECT var_pop(b), var_samp(b), variance(b), stddev_pop(b), stddev_samp(b), stddev(b)
        FROM s_null;
        """
        self._assert_pg(sql_nulls, "\t".join(["\\N"] * 6))

    def test_stats_single_row_and_special_floats(self) -> None:
        self._assert_pg(
            "SELECT var_pop(1.0::float8), var_samp(2.0::float8), variance(2.0::float8), "
            "stddev_pop(3.0::float8), stddev_samp(4.0::float8), stddev(4.0::float8);",
            "0\t\\N\t\\N\t0\t\\N\t\\N",
        )
        self._assert_pg(
            "SELECT var_pop('inf'::float8), var_samp('inf'::float8), "
            "stddev_pop('inf'::float8), stddev_samp('inf'::float8);",
            "NaN\t\\N\tNaN\t\\N",
        )
        self._assert_pg(
            "SELECT var_pop('nan'::float8), var_samp('nan'::float8), "
            "stddev_pop('nan'::float8), stddev_samp('nan'::float8);",
            "NaN\t\\N\tNaN\t\\N",
        )

    def test_stats_multi_row_vs_python_statistics(self) -> None:
        vals = [10.0, 12.0, 23.0, 23.0, 16.0, 23.0, 21.0, 16.0]
        inserts = ", ".join(f"({v})" for v in vals) + ", (NULL)"
        sql = f"""
        CREATE TABLE s_multi (x FLOAT);
        INSERT INTO s_multi VALUES {inserts};
        SELECT var_pop(x), var_samp(x), variance(x), stddev_pop(x), stddev_samp(x), stddev(x)
        FROM s_multi;
        """
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        got = [float(tok) for tok in res.stdout.strip().split("\t")]
        expected = [
            statistics.pvariance(vals),
            statistics.variance(vals),
            statistics.variance(vals),
            statistics.pstdev(vals),
            statistics.stdev(vals),
            statistics.stdev(vals),
        ]
        for g, e in zip(got, expected):
            self.assertTrue(math.isclose(g, e, rel_tol=1e-12, abs_tol=1e-12), f"{g} vs {e}")

    def test_stats_large_offset_and_multi_special(self) -> None:
        sql = """
        CREATE TABLE s_off1 (x FLOAT);
        INSERT INTO s_off1 VALUES (100000003), (100000004), (100000006), (100000007);
        SELECT var_pop(x) FROM s_off1;
        """
        self._assert_pg(sql, "2.5")

        sql2 = """
        CREATE TABLE s_off2 (x FLOAT);
        INSERT INTO s_off2 VALUES (7000000000005), (7000000000007);
        SELECT var_pop(x) FROM s_off2;
        """
        self._assert_pg(sql2, "1")

        sql_inf = """
        CREATE TABLE s_inf (x FLOAT);
        INSERT INTO s_inf VALUES ('1'::float8), ('infinity'::float8);
        SELECT var_pop(x), var_samp(x), stddev_pop(x), stddev_samp(x) FROM s_inf;
        """
        self._assert_pg(sql_inf, "NaN\tNaN\tNaN\tNaN")

        sql_nan = """
        CREATE TABLE s_nan (x FLOAT);
        INSERT INTO s_nan VALUES ('1'::float8), ('nan'::float8);
        SELECT var_pop(x), var_samp(x), stddev_pop(x), stddev_samp(x) FROM s_nan;
        """
        self._assert_pg(sql_nan, "NaN\tNaN\tNaN\tNaN")

        # Exact integer precision above 2^53 (must not collapse to 0).
        sql_bigint = """
        CREATE TABLE s_bigint (x BIGINT);
        INSERT INTO s_bigint VALUES (9007199254740992), (9007199254740993);
        SELECT var_pop(x), stddev_pop(x) FROM s_bigint;
        """
        self._assert_pg(sql_bigint, "0.25\t0.5")

        # Finite float arithmetic overflow must raise 22003, not return NaN.
        sql_ovf = """
        CREATE TABLE s_ovf (x FLOAT);
        INSERT INTO s_ovf VALUES (1e308), (-1e308);
        SELECT var_pop(x) FROM s_ovf;
        """
        self._assert_pg_err(sql_ovf, "22003")

    def test_stats_distinct_and_group_by(self) -> None:
        sql = """
        CREATE TABLE s_grp (g INT, x INT);
        INSERT INTO s_grp VALUES (1, 1), (1, 1), (1, 3), (2, 5), (3, NULL);
        SELECT g, var_pop(x), var_pop(DISTINCT x), var_samp(x)
        FROM s_grp GROUP BY g ORDER BY g;
        """
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        lines = res.stdout.strip().splitlines()
        self.assertEqual(len(lines), 3)
        r1 = lines[0].split("\t")
        self.assertEqual(r1[0], "1")
        self.assertTrue(math.isclose(float(r1[1]), statistics.pvariance([1, 1, 3]), rel_tol=1e-12))
        self.assertTrue(math.isclose(float(r1[2]), statistics.pvariance([1, 3]), rel_tol=1e-12))
        self.assertTrue(math.isclose(float(r1[3]), statistics.variance([1, 1, 3]), rel_tol=1e-12))
        self.assertEqual(lines[1], "2\t0\t0\t\\N")
        self.assertEqual(lines[2], "3\t\\N\t\\N\t\\N")

    def test_any_value(self) -> None:
        sql_empty = "CREATE TABLE av_empty (v INT); SELECT any_value(v) FROM av_empty;"
        self._assert_pg(sql_empty, "\\N")

        sql_null = "CREATE TABLE av_null (v INT); INSERT INTO av_null VALUES (NULL), (NULL); SELECT any_value(v) FROM av_null;"
        self._assert_pg(sql_null, "\\N")

        sql_mix = """
        CREATE TABLE av_mix (g INT, v TEXT);
        INSERT INTO av_mix VALUES (1, NULL), (1, 'a'), (1, 'b'), (2, NULL);
        SELECT g, any_value(v) FROM av_mix GROUP BY g ORDER BY g;
        """
        self._assert_pg(sql_mix, "1\ta\n2\t\\N")

    def test_bit_aggregates(self) -> None:
        sql_empty = """
        CREATE TABLE bit_empty (i INT);
        SELECT bit_and(i), bit_or(i), bit_xor(i) FROM bit_empty;
        """
        self._assert_pg(sql_empty, "\\N\t\\N\t\\N")

        sql_null = """
        CREATE TABLE bit_null (i INT);
        INSERT INTO bit_null VALUES (NULL), (NULL);
        SELECT bit_and(i), bit_or(i), bit_xor(i) FROM bit_null;
        """
        self._assert_pg(sql_null, "\\N\t\\N\t\\N")

        sql_vals = """
        CREATE TABLE bit_vals (i INT);
        INSERT INTO bit_vals VALUES (1), (3), (7), (NULL);
        SELECT bit_and(i), bit_or(i), bit_xor(i) FROM bit_vals;
        """
        self._assert_pg(sql_vals, "1\t7\t5")

        sql_neg = """
        CREATE TABLE bit_neg (i INT);
        INSERT INTO bit_neg VALUES (-1), (5);
        SELECT bit_and(i), bit_or(i), bit_xor(i) FROM bit_neg;
        """
        self._assert_pg(sql_neg, "5\t-1\t-6")

        sql_zero = """
        CREATE TABLE bit_zero (i INT);
        INSERT INTO bit_zero VALUES (0), (5);
        SELECT bit_and(i), bit_or(i), bit_xor(i) FROM bit_zero;
        """
        self._assert_pg(sql_zero, "0\t5\t5")

    def test_bonus_pg_scalars(self) -> None:
        # cbrt always returns double precision (matching PG 17.12).
        self._assert_pg("SELECT cbrt(0.0), cbrt(-8.0), cbrt(64), cbrt(-64), cbrt(NULL);", "0.0\t-2.0\t4.0\t-4.0\t\\N")
        self._assert_pg("SELECT cbrt(27) / 2;", "1.5")
        # -0.0d0 sign is preserved (CLI format-sql-float renders -0.0d0 as -0.0).
        self._assert_pg("SELECT cbrt('-0.0'::float8);", "-0.0")
        res = run_sql("SELECT cbrt(27.0);", dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertTrue(math.isclose(float(res.stdout.strip()), 3.0, rel_tol=1e-12))
        self._assert_pg(
            "SELECT cbrt('NaN'::float8), cbrt('Infinity'::float8), cbrt('-Infinity'::float8);",
            "NaN\tInfinity\t-Infinity",
        )

        # factorial
        self._assert_pg("SELECT factorial(0), factorial(5), factorial(20), factorial(NULL);", "1\t120\t2432902008176640000\t\\N")
        self._assert_pg_err("SELECT factorial(-1);", "22003")
        self._assert_pg_err("SELECT factorial(32178);", "22003")

        # gcd / lcm
        self._assert_pg("SELECT gcd(0, 0), gcd(-12, 18), lcm(0, 5), lcm(-12, 18), gcd(NULL, 5), lcm(5, NULL);", "0\t6\t0\t36\t\\N\t\\N")
        self._assert_pg_err("SELECT gcd((-9223372036854775808)::int8, 0::int8);", "22003")
        self._assert_pg_err("SELECT lcm((-9223372036854775808)::int8, 1::int8);", "22003")

        # quote_literal / quote_nullable
        self._assert_pg(
            "SELECT quote_literal(NULL), quote_literal('o''brien'), quote_literal('a\\b'), quote_literal(42);",
            "\\N\t'o''brien'\tE'a\\\\b'\t'42'",
        )
        self._assert_pg(
            "SELECT quote_nullable(NULL), quote_nullable('o''brien'), quote_nullable('a\\b'), quote_nullable(42);",
            "NULL\t'o''brien'\tE'a\\\\b'\t'42'",
        )

        # to_hex
        self._assert_pg(
            "SELECT to_hex(0), to_hex(255), to_hex(-1234), to_hex(NULL);",
            "0\tff\tfffffb2e\t\\N",
        )

    def test_sqlite_dialect_unchanged(self) -> None:
        self._assert_sqlite_err("CREATE TABLE sq (x INT); INSERT INTO sq VALUES (1); SELECT var_pop(x) FROM sq;")
        self._assert_sqlite_err("CREATE TABLE sq (x INT); INSERT INTO sq VALUES (1); SELECT any_value(x) FROM sq;")
        self._assert_sqlite_err("CREATE TABLE sq (x INT); INSERT INTO sq VALUES (1); SELECT bit_and(x) FROM sq;")
        self._assert_sqlite_err("SELECT cbrt(27);")
        self._assert_sqlite_err("SELECT factorial(5);")
        self._assert_sqlite_err("SELECT gcd(12, 18);")
        self._assert_sqlite_err("SELECT lcm(12, 18);")
        self._assert_sqlite_err("SELECT quote_literal('a');")
        self._assert_sqlite_err("SELECT quote_nullable('a');")
        self._assert_sqlite_err("SELECT to_hex(255);")


if __name__ == "__main__":
    unittest.main()
