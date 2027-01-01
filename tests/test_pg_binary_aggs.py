#!/usr/bin/env python3
"""Unit tests for PG 17.12 SQL2003 binary aggregates, WITHIN GROUP 42809, and avg(float8) int formatting (S53)."""

from __future__ import annotations

import math
import os
import pathlib
import shutil
import subprocess
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

BINARY_AGGS = (
    "regr_count",
    "regr_sxx",
    "regr_syy",
    "regr_sxy",
    "regr_avgx",
    "regr_avgy",
    "regr_r2",
    "regr_slope",
    "regr_intercept",
    "covar_pop",
    "covar_samp",
    "corr",
)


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


def py_binary_stats(pairs: list[tuple[float, float]]) -> dict[str, float | int | None]:
    """Reference SQL2003 formulas with (y, x) pairs."""
    n = len(pairs)
    if n == 0:
        return {k: (0 if k == "regr_count" else None) for k in BINARY_AGGS}
    ys = [p[0] for p in pairs]
    xs = [p[1] for p in pairs]
    avgx = sum(xs) / n
    avgy = sum(ys) / n
    sxx = sum((x - avgx) ** 2 for x in xs)
    syy = sum((y - avgy) ** 2 for y in ys)
    sxy = sum((x - avgx) * (y - avgy) for x, y in zip(xs, ys))
    slope = None if sxx == 0.0 else sxy / sxx
    intercept = None if sxx == 0.0 else avgy - slope * avgx
    if sxx == 0.0:
        r2 = None
    elif syy == 0.0:
        r2 = 1.0
    else:
        r2 = (sxy * sxy) / (sxx * syy)
    cov_pop = sxy / n
    cov_samp = None if n <= 1 else sxy / (n - 1)
    corr = None if (sxx == 0.0 or syy == 0.0) else sxy / math.sqrt(sxx * syy)
    return {
        "regr_count": n,
        "regr_sxx": sxx,
        "regr_syy": syy,
        "regr_sxy": sxy,
        "regr_avgx": avgx,
        "regr_avgy": avgy,
        "regr_r2": r2,
        "regr_slope": slope,
        "regr_intercept": intercept,
        "covar_pop": cov_pop,
        "covar_samp": cov_samp,
        "corr": corr,
    }


@unittest.skipUnless(
    BIN_PATH.is_file() and bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "bin/arterial-sql or arterial binary unavailable",
)
class TestPgBinaryAggs(unittest.TestCase):
    def _assert_pg(self, sql: str, expected: str) -> None:
        with self.subTest(dialect="pg", sql=sql):
            res = run_sql(sql, dialect="pg")
            self.assertEqual(res.returncode, 0, res.stderr)
            self.assertEqual(res.stdout.strip(), expected)

    def _assert_pg_err(self, sql: str, expected_code: str, expected_substr: str = "") -> None:
        with self.subTest(dialect="pg", sql=sql, expected_code=expected_code):
            res = run_sql(sql, dialect="pg")
            self.assertNotEqual(res.returncode, 0, f"expected error, got stdout={res.stdout!r}")
            self.assertIn(expected_code, res.stderr, res.stderr)
            if expected_substr:
                self.assertIn(expected_substr, res.stderr, res.stderr)

    def _assert_sqlite_err(self, sql: str) -> None:
        with self.subTest(dialect="sqlite", sql=sql):
            res = run_sql(sql, dialect="sqlite")
            self.assertNotEqual(res.returncode, 0, f"expected sqlite error, got stdout={res.stdout!r}")

    def test_empty_table_returns_one_row(self) -> None:
        cols = ", ".join(f"{fn}(y, x)" for fn in BINARY_AGGS)
        expected = "\t".join(["0"] + ["\\N"] * (len(BINARY_AGGS) - 1))
        self._assert_pg(f"CREATE TABLE b_empty (y FLOAT, x FLOAT); SELECT {cols} FROM b_empty;", expected)

    def test_null_pairs_skipped(self) -> None:
        cols = ", ".join(f"{fn}(y, x)" for fn in BINARY_AGGS)
        expected_all_null = "\t".join(["0"] + ["\\N"] * (len(BINARY_AGGS) - 1))
        sql_all_null = f"""
        CREATE TABLE b_null (y FLOAT, x FLOAT);
        INSERT INTO b_null VALUES (1, NULL), (NULL, 2), (NULL, NULL);
        SELECT {cols} FROM b_null;
        """
        self._assert_pg(sql_all_null, expected_all_null)

        sql_one_complete = f"""
        CREATE TABLE b_np (y FLOAT, x FLOAT);
        INSERT INTO b_np VALUES (1, NULL), (NULL, 2), (NULL, NULL), (10, 20);
        SELECT {cols} FROM b_np;
        """
        # 1 complete pair (y=10, x=20)
        self._assert_pg(sql_one_complete, "1\t0\t0\t0\t20\t10\t\\N\t\\N\t\\N\t0\t\\N\t\\N")

    def test_single_pair_finite_and_special_floats(self) -> None:
        cols = ", ".join(f"{fn}(10::float8, 2::float8)" for fn in BINARY_AGGS)
        self._assert_pg(f"SELECT {cols};", "1\t0\t0\t0\t2\t10\t\\N\t\\N\t\\N\t0\t\\N\t\\N")

        # Matches PG 17.12 aggregates.sql:133-135
        self._assert_pg("SELECT covar_pop(1::float8, 2::float8), covar_samp(3::float8, 4::float8);", "0\t\\N")
        self._assert_pg("SELECT covar_pop(1::float8, 'inf'::float8), covar_samp(3::float8, 'inf'::float8);", "NaN\t\\N")
        self._assert_pg("SELECT covar_pop(1::float8, 'nan'::float8), covar_samp(3::float8, 'nan'::float8);", "NaN\t\\N")

        # Full single-pair special float semantics verified against live PG 17.12
        cols_x_inf = ", ".join(f"{fn}(1::float8, 'inf'::float8)" for fn in BINARY_AGGS)
        self._assert_pg(
            f"SELECT {cols_x_inf};",
            "1\tNaN\t0\tNaN\tInfinity\t1\t1\tNaN\tNaN\tNaN\t\\N\t\\N",
        )
        cols_y_inf = ", ".join(f"{fn}('inf'::float8, 1::float8)" for fn in BINARY_AGGS)
        self._assert_pg(
            f"SELECT {cols_y_inf};",
            "1\t0\tNaN\tNaN\t1\tInfinity\t\\N\t\\N\t\\N\tNaN\t\\N\t\\N",
        )
        cols_x_nan = ", ".join(f"{fn}(1::float8, 'nan'::float8)" for fn in BINARY_AGGS)
        self._assert_pg(
            f"SELECT {cols_x_nan};",
            "1\tNaN\t0\tNaN\tNaN\t1\t1\tNaN\tNaN\tNaN\t\\N\t\\N",
        )
        self._assert_pg(
            "SELECT regr_avgx(1::float8, '-inf'::float8), regr_avgy(1::float8, '-inf'::float8);",
            "-Infinity\t1",
        )

    def test_multi_row_regr_test_and_arg_order(self) -> None:
        # From PG 17.12 aggregates.sql (x, y) inserted, called as fn(y, x)
        xy = [(10, 150), (20, 250), (30, 350), (80, 540), (100, 200)]
        yx = [(y, x) for x, y in xy]
        inserts = ", ".join(f"({x}, {y})" for x, y in xy)
        cols = ", ".join(f"{fn}(y, x)" for fn in BINARY_AGGS)
        sql = f"""
        CREATE TABLE regr_test (x FLOAT, y FLOAT);
        INSERT INTO regr_test VALUES {inserts};
        SELECT {cols} FROM regr_test;
        """
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        got_tokens = res.stdout.strip().split("\t")
        self.assertEqual(len(got_tokens), len(BINARY_AGGS))
        exp = py_binary_stats(yx)
        for fn, tok in zip(BINARY_AGGS, got_tokens):
            e = exp[fn]
            if fn == "regr_count":
                self.assertEqual(tok, str(e))
            else:
                self.assertTrue(math.isclose(float(tok), float(e), rel_tol=1e-12, abs_tol=1e-12), f"{fn}: {tok} vs {e}")

        # Exact subset from aggregates.sql:140 (note: sum(float8) formatting is tracked separately).
        sql_sub = """
        CREATE TABLE regr_test (x FLOAT, y FLOAT);
        INSERT INTO regr_test VALUES (10,150),(20,250),(30,350),(80,540),(100,200);
        SELECT count(*), regr_sxx(y,x), regr_syy(y,x), regr_sxy(y,x)
        FROM regr_test WHERE x IN (10,20,30,80);
        """
        self._assert_pg(sql_sub, "4\t2900\t83075\t15050")

        # Verify Y vs X arg order explicitly with linear relations y = 2*x + 5 and y = -2*x - 5.
        sql_lin = """
        CREATE TABLE lin (y FLOAT, x FLOAT);
        INSERT INTO lin VALUES (7, 1), (9, 2), (11, 3), (13, 4);
        SELECT regr_avgx(y, x), regr_avgy(y, x), regr_slope(y, x), regr_intercept(y, x), regr_r2(y, x), corr(y, x)
        FROM lin;
        """
        self._assert_pg(sql_lin, "2.5\t10\t2\t5\t1\t1")

        sql_lin_neg = """
        CREATE TABLE lin_n (y FLOAT, x FLOAT);
        INSERT INTO lin_n VALUES (-7, 1), (-9, 2), (-11, 3), (-13, 4);
        SELECT regr_slope(y, x), regr_intercept(y, x), regr_r2(y, x), corr(y, x)
        FROM lin_n;
        """
        self._assert_pg(sql_lin_neg, "-2\t-5\t1\t-1")

    def test_zero_variance_edge_cases(self) -> None:
        cols = ", ".join(f"{fn}(y, x)" for fn in BINARY_AGGS[1:])  # sxx..corr
        # sxx = 0, syy > 0
        sql_x = f"""
        CREATE TABLE zvx (y FLOAT, x FLOAT);
        INSERT INTO zvx VALUES (1, 5), (2, 5), (3, 5);
        SELECT {cols} FROM zvx;
        """
        self._assert_pg(sql_x, "0\t2\t0\t5\t2\t\\N\t\\N\t\\N\t0\t0\t\\N")

        # syy = 0, sxx > 0 -> r2 = 1, slope = 0, intercept = 5, corr = NULL
        sql_y = f"""
        CREATE TABLE zvy (y FLOAT, x FLOAT);
        INSERT INTO zvy VALUES (5, 1), (5, 2), (5, 3);
        SELECT {cols} FROM zvy;
        """
        self._assert_pg(sql_y, "2\t0\t0\t2\t5\t1\t0\t5\t0\t0\t\\N")

        # sxx = 0, syy = 0
        sql_b = f"""
        CREATE TABLE zvb (y FLOAT, x FLOAT);
        INSERT INTO zvb VALUES (5, 2), (5, 2), (5, 2);
        SELECT {cols} FROM zvb;
        """
        self._assert_pg(sql_b, "0\t0\t0\t2\t5\t\\N\t\\N\t\\N\t0\t0\t\\N")

    def test_multi_row_special_floats_and_bigint_precision(self) -> None:
        cols = ", ".join(f"{fn}(y, x)" for fn in BINARY_AGGS[1:])
        sql_inf = f"""
        SELECT {cols}
        FROM (VALUES (1::float8, 2::float8), (3::float8, 'inf'::float8)) v(y, x);
        """
        self._assert_pg(sql_inf, "NaN\t2\tNaN\tInfinity\t2\tNaN\tNaN\tNaN\tNaN\tNaN\tNaN")

        # Matches live PG 17.12: nan in Y leaves X stats (sxx, avgx) finite.
        sql_nan_y = f"""
        SELECT {cols}
        FROM (VALUES (1::float8, 2::float8), ('nan'::float8, 4::float8)) v(y, x);
        """
        self._assert_pg(sql_nan_y, "2\tNaN\tNaN\t3\tNaN\tNaN\tNaN\tNaN\tNaN\tNaN\tNaN")

        # Matches live PG 17.12: nan in X leaves Y stats (syy, avgy) finite.
        sql_nan_x = f"""
        SELECT {cols}
        FROM (VALUES (1::float8, 2::float8), (3::float8, 'nan'::float8)) v(y, x);
        """
        self._assert_pg(sql_nan_x, "NaN\t2\tNaN\tNaN\t2\tNaN\tNaN\tNaN\tNaN\tNaN\tNaN")

        sql_opp_inf = """
        SELECT regr_avgx(y, x), regr_avgy(y, x)
        FROM (VALUES ('inf'::float8, '-inf'::float8), ('inf'::float8, 'inf'::float8)) v(y, x);
        """
        self._assert_pg(sql_opp_inf, "NaN\tInfinity")

        # Exact integer precision above 2^53 (must not collapse to 0).
        sql_big = """
        CREATE TABLE b_big (y BIGINT, x BIGINT);
        INSERT INTO b_big VALUES (9007199254740992, 9007199254740992), (9007199254740993, 9007199254740993);
        SELECT regr_sxx(y, x), regr_syy(y, x), regr_sxy(y, x), covar_pop(y, x), covar_samp(y, x), regr_slope(y, x), corr(y, x)
        FROM b_big;
        """
        self._assert_pg(sql_big, "0.5\t0.5\t0.5\t0.25\t0.5\t1\t1")

        # Finite overflow raises 22003, not NaN.
        sql_ovf = """
        CREATE TABLE b_ovf (y FLOAT, x FLOAT);
        INSERT INTO b_ovf VALUES (1e308, 1e308), (-1e308, -1e308);
        SELECT regr_sxx(y, x) FROM b_ovf;
        """
        self._assert_pg_err(sql_ovf, "22003")

    def test_group_by_and_where(self) -> None:
        # Note: FILTER (WHERE ...) on binary aggregates requires adding them to
        # parser.lisp:filter-applicable-p (outside S53 file scope).
        sql = """
        CREATE TABLE bg (g INT, y FLOAT, x FLOAT);
        INSERT INTO bg VALUES (1, 2, 1), (1, 4, 2), (2, NULL, 1), (3, 5, 5);
        SELECT g, regr_count(y, x), regr_slope(y, x), covar_pop(y, x), covar_samp(y, x)
        FROM bg GROUP BY g ORDER BY g;
        """
        self._assert_pg(sql, "1\t2\t2\t0.5\t1\n2\t0\t\\N\t\\N\t\\N\n3\t1\t\\N\t0\t\\N")

    def test_ordered_set_within_group_validation(self) -> None:
        self._assert_pg_err(
            "SELECT p, percentile_cont(p, p) FROM generate_series(1, 5) x, "
            "(VALUES (0::float8), (0.5), (1)) v(p) GROUP BY p ORDER BY p;",
            "42809",
            "WITHIN GROUP is required for ordered-set aggregate percentile_cont",
        )
        self._assert_pg_err(
            "SELECT percentile_cont(0.5, 0.5);",
            "42809",
            "WITHIN GROUP is required for ordered-set aggregate percentile_cont",
        )
        self._assert_pg_err(
            "SELECT percentile_disc(0.5, 0.5);",
            "42809",
            "WITHIN GROUP is required for ordered-set aggregate percentile_disc",
        )
        self._assert_pg_err(
            "SELECT mode(1);",
            "42809",
            "WITHIN GROUP is required for ordered-set aggregate mode",
        )
        self._assert_pg_err(
            "CREATE TABLE os_empty (x INT); SELECT percentile_cont(0.5, x) FROM os_empty;",
            "42809",
            "WITHIN GROUP is required for ordered-set aggregate percentile_cont",
        )

    def test_avg_float8_integer_formatting(self) -> None:
        self._assert_pg(
            "SELECT avg(x::float8), var_pop(x::float8) FROM (VALUES (100000003), (100000004), (100000006), (100000007)) v(x);",
            "100000005\t2.5",
        )
        self._assert_pg(
            "SELECT avg(x::float8), var_pop(x::float8) FROM (VALUES (7000000000005), (7000000000007)) v(x);",
            "7000000000006\t1",
        )
        # Non-integer average remains float; GROUP BY fused path also formats exact integers cleanly.
        self._assert_pg(
            "SELECT avg(x::float8) FROM (VALUES (1), (2)) v(x);",
            "1.5",
        )
        self._assert_pg(
            "CREATE TABLE ag (g INT, x FLOAT); INSERT INTO ag VALUES (1, 2), (1, 4), (2, 1), (2, 2); "
            "SELECT g, avg(x) FROM ag GROUP BY g ORDER BY g;",
            "1\t3\n2\t1.5",
        )

        # Astra P1 #1: shifted means must be reused in sxy so corr/r2/slope stay 1 (not 2/4/2).
        self._assert_pg(
            "WITH t(x) AS (VALUES (9007199254740992::float8), (9007199254740994::float8)) "
            "SELECT corr(x, x), regr_r2(x, x), regr_slope(x, x) FROM t;",
            "1\t1\t1",
        )
        # Astra P1 #2: avg() and regr_avgx() stay float inside surrounding arithmetic & subqueries.
        self._assert_pg(
            "SELECT avg(x) / 2 FROM (VALUES (1::float8)) AS t(x);",
            "0.5",
        )
        self._assert_pg(
            "SELECT regr_avgx(y, x) / 2 FROM (VALUES (4, 1)) AS t(y, x);",
            "0.5",
        )
        self._assert_pg(
            "SELECT a / 2 FROM (SELECT avg(x) AS a FROM (VALUES (1::float8)) AS t(x)) s;",
            "0.5",
        )
        # Astra P1 #4: WITHIN GROUP validation fires at analysis time even on 0 groups.
        self._assert_pg_err(
            "CREATE TABLE empty_os (k INT, v INT); "
            "SELECT k, mode(v) FROM empty_os WHERE false GROUP BY k;",
            "42809",
            "WITHIN GROUP is required for ordered-set aggregate mode",
        )
        self._assert_pg_err(
            "CREATE TABLE empty_os2 (k INT, v FLOAT); "
            "SELECT k, percentile_cont(0.5, v) FROM empty_os2 WHERE false GROUP BY k;",
            "42809",
            "WITHIN GROUP is required for ordered-set aggregate percentile_cont",
        )
        # Astra P1 #6: final regression slope/intercept overflow raises 22003 (not CL error).
        self._assert_pg_err(
            "SELECT regr_slope(y, x) FROM (VALUES (0.0::float8, 1.0::float8), (1e308::float8, 1.0::float8 + 1e-15::float8)) t(y, x);",
            "22003",
        )

    def test_sqlite_dialect_preserved(self) -> None:
        for fn in BINARY_AGGS:
            self._assert_sqlite_err(f"CREATE TABLE sq (y REAL, x REAL); INSERT INTO sq VALUES (1, 2); SELECT {fn}(y, x) FROM sq;")
        self._assert_sqlite_err("CREATE TABLE sq (x INT); INSERT INTO sq VALUES (1); SELECT mode(x) FROM sq;")
        # SQLite 2-arg percentile_cont/percentile_disc remain functional.
        res = run_sql(
            "CREATE TABLE sp (x REAL); INSERT INTO sp VALUES (10), (20), (30); "
            "SELECT percentile_cont(x, 0.5), percentile_disc(x, 0.5) FROM sp;",
            dialect="sqlite",
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "20.0\t20.0")


if __name__ == "__main__":
    unittest.main()
