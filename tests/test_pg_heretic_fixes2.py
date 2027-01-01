#!/usr/bin/env python3
"""Regression tests for Heretic inline review fixes from PRs #21, #22, and #23 (S56)."""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _run_cli(sql: str, dialect: str = "pg", timeout: int = 30) -> subprocess.CompletedProcess[str]:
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
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestPgHereticFixes2(unittest.TestCase):
    _srv: subprocess.Popen[bytes] | None = None
    _tmp: str = ""
    _client: pg_oracle.PgWireClient | None = None

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.mkdtemp(prefix="asql-s56-fixes-", dir=os.environ.get("TMPDIR", "/tmp"))
        db_path = os.path.join(cls._tmp, "s56.db")
        cls._srv, port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, db_path
        )
        cls._client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._client is not None:
            try:
                cls._client.close()
            except Exception:
                pass
            cls._client = None
        if cls._srv is not None:
            cls._srv.terminate()
            try:
                cls._srv.wait(timeout=10)
            except subprocess.TimeoutExpired:
                cls._srv.kill()
                cls._srv.wait(timeout=5)
            if cls._srv.stdout is not None:
                cls._srv.stdout.close()
            if cls._srv.stderr is not None:
                cls._srv.stderr.close()
            cls._srv = None
        if cls._tmp:
            shutil.rmtree(cls._tmp, ignore_errors=True)
            cls._tmp = ""

    def _q(self, sql: str) -> dict:
        assert self._client is not None
        return self._client.simple_query(sql)

    def _assert_ok(self, sql: str, expected_cols: list[str] | None, expected_rows: list[list[str | None]]) -> None:
        res = self._q(sql)
        if res["sqlstate"] is not None:
            self.fail(f"Expected OK for {sql!r}, got error {res['sqlstate']}: {res.get('error_message')}")
        if expected_cols is not None:
            self.assertEqual(res["columns"], expected_cols, f"Column mismatch for {sql!r}")
        self.assertEqual(res["rows"], expected_rows, f"Row mismatch for {sql!r}")

    def _assert_err(self, sql: str, expected_sqlstate: str, msg_substring: str = "") -> None:
        res = self._q(sql)
        if res["sqlstate"] is None:
            self.fail(f"Expected error {expected_sqlstate} for {sql!r}, got OK rows={res['rows']}")
        self.assertEqual(
            res["sqlstate"],
            expected_sqlstate,
            f"SQLSTATE mismatch for {sql!r}: {res.get('error_message')}",
        )
        if msg_substring:
            self.assertIn(msg_substring.lower(), (res.get("error_message") or "").lower())

    def test_fused_groupby_special_float(self) -> None:
        self._q("DROP TABLE IF EXISTS s56_gf")
        self._q("CREATE TABLE s56_gf (k int, v text)")
        self._q(
            "INSERT INTO s56_gf VALUES "
            "(1, 'Infinity'), (1, '10'), "
            "(2, '-Infinity'), (2, '5'), "
            "(3, 'NaN'), (3, '1'), "
            "(4, 'Infinity'), (4, '-Infinity')"
        )
        # No ORDER BY on inner SELECT so it hits %try-fused-group-by directly
        res = self._q(
            "SELECT * FROM ("
            "SELECT k, SUM(v) AS s, AVG(v) AS a, TOTAL(v) AS t FROM s56_gf GROUP BY k"
            ") sub ORDER BY k"
        )
        self.assertIsNone(res["sqlstate"], res.get("error_message"))
        self.assertEqual(
            res["rows"],
            [
                ["1", "Infinity", "Infinity", "Infinity"],
                ["2", "-Infinity", "-Infinity", "-Infinity"],
                ["3", "NaN", "NaN", "NaN"],
                ["4", "NaN", "NaN", "NaN"],
            ],
        )

    def test_window_exact_decimal_after_int64_overflow(self) -> None:
        self._q("DROP TABLE IF EXISTS s56_wov")
        self._q("CREATE TABLE s56_wov (id int, x numeric)")
        self._q(
            "INSERT INTO s56_wov VALUES "
            "(1, 9223372036854775807), "
            "(2, 1024), "
            "(3, 2.0), "
            "(4, -9223372036854775807)"
        )
        # Exact sum = 1026 (naive double overflow produces 2048.0)
        # Check both running-prefix and general-frame paths
        res = self._q(
            "SELECT id, "
            "SUM(x) OVER (ORDER BY id ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW), "
            "SUM(x) OVER (ORDER BY id ROWS BETWEEN 3 PRECEDING AND CURRENT ROW), "
            "TOTAL(x) OVER () "
            "FROM s56_wov ORDER BY id"
        )
        self.assertIsNone(res["sqlstate"], res.get("error_message"))
        self.assertEqual(len(res["rows"]), 4)
        row4 = res["rows"][3]
        self.assertEqual(row4[0], "4")
        self.assertEqual(float(row4[1]), 1026.0)
        self.assertEqual(float(row4[2]), 1026.0)
        self.assertEqual(float(row4[3]), 1026.0)

    def test_top_level_float_agg_normalization_attached_setop_wildcard(self) -> None:
        # Attached DB general fallback (engine-ddl-core.lisp)
        r_att = _run_cli(
            "ATTACH ':memory:' AS s56_att; "
            "CREATE TABLE s56_t (x int); "
            "INSERT INTO s56_t VALUES (100000005), (100000005); "
            "SELECT avg(x) FROM s56_t;"
        )
        self.assertEqual(r_att.returncode, 0, r_att.stderr)
        self.assertEqual(r_att.stdout.strip(), "100000005")

        # setop unwrapping and wildcard prefix/suffix mapping (engine.lisp)
        self._q("DROP TABLE IF EXISTS s56_fa")
        self._q("CREATE TABLE s56_fa (a int, b int)")
        self._q("INSERT INTO s56_fa VALUES (100000005, 1), (100000005, 1)")
        self._assert_ok(
            "SELECT avg(a) FROM s56_fa UNION ALL SELECT avg(a) FROM s56_fa",
            None,
            [["100000005"], ["100000005"]],
        )
        self._assert_ok(
            "SELECT *, avg(a) FROM s56_fa GROUP BY a, b",
            None,
            [["100000005", "1", "100000005"]],
        )
        self._assert_ok(
            "SELECT avg(a), *, avg(a) FROM s56_fa GROUP BY a, b",
            None,
            [["100000005", "100000005", "1", "100000005"]],
        )

    def test_generate_series_intermediate_overflow_and_non_integer(self) -> None:
        # Intermediate overflow must raise 22003, not fold away
        for expr in (
            "9223372036854775807 + 1 - 9223372036854775807",
            "(9223372036854775807 + 1) - 9223372036854775807",
            "9223372036854775807 * 2 - 9223372036854775807",
            "(-9223372036854775808) - 1 + 1",
        ):
            with self.subTest(expr=expr):
                self._assert_err(f"SELECT * FROM generate_series(1, {expr})", "22003")

        # Parenthesized non-overflowing expression still succeeds
        self._assert_ok(
            "SELECT * FROM generate_series(1, 9223372036854775807 + (1 - 9223372036854775807))",
            ["generate_series"],
            [["1"]],
        )

        # Non-integer dynamic generate_series raises 0A000 instead of silently returning 0 rows
        self._assert_err("SELECT * FROM generate_series(1.5, 5)", "0A000")
        self._assert_err("SELECT * FROM generate_series(1, 5, 0.5)", "0A000")

    def test_derived_table_column_alias_lists(self) -> None:
        # Star and qualified star inner SELECT
        self._assert_ok(
            "SELECT x, y FROM (SELECT t.* FROM (VALUES (1, 2)) t(a, b)) AS s(x, y)",
            ["x", "y"],
            [["1", "2"]],
        )
        self._assert_err(
            "SELECT * FROM (SELECT t.*, 9 FROM (VALUES (1, 2)) t(a, b)) AS s(x, y, z, extra)",
            "42P10",
        )
        # Non-unique-known inner SELECT with ORDER BY preserves inner alias scope
        self._assert_ok(
            "SELECT * FROM (SELECT 1 AS a, 2 + 3 ORDER BY a) s(x, y)",
            ["x", "y"],
            [["1", "5"]],
        )
        # Set-op with unknown leftmost output name or duplicate names
        self._assert_ok(
            "SELECT x, y FROM (SELECT a + 1, b FROM (VALUES (1, 2)) t(a, b) UNION ALL SELECT 1, 2) AS s(x, y)",
            ["x", "y"],
            [["2", "2"], ["1", "2"]],
        )
        self._assert_ok(
            "SELECT x, y FROM (SELECT 1 AS a, 2 AS a UNION ALL SELECT 3, 4) AS s(x, y)",
            ["x", "y"],
            [["1", "2"], ["3", "4"]],
        )
        self._assert_err(
            "SELECT * FROM (SELECT 1 AS a UNION ALL SELECT 2) AS s(x, y)",
            "42P10",
        )

    def test_bool_column_cast_to_text(self) -> None:
        self._q("DROP TABLE IF EXISTS s56_b")
        self._q("CREATE TABLE s56_b (b bool)")
        self._q("INSERT INTO s56_b VALUES (true), (false), (NULL)")
        self._assert_ok(
            "SELECT b::text FROM s56_b",
            ["text"],
            [["true"], ["false"], [None]],
        )
        self._assert_ok(
            "SELECT t.b::text FROM s56_b t",
            ["text"],
            [["true"], ["false"], [None]],
        )

    def test_sentinel_cte_collision_and_nested_window_42p20(self) -> None:
        # Astra P1 #4: user-defined CTE named __asql_pg_col_aliases__ must work in both dialects.
        sql = (
            "SELECT * FROM ("
            "  WITH __asql_pg_col_aliases__(x) AS (VALUES (42)) "
            "  SELECT x FROM __asql_pg_col_aliases__"
            ") AS q;"
        )
        for dialect in ("pg", "sqlite"):
            r = _run_cli(sql, dialect=dialect)
            self.assertEqual(r.returncode, 0, f"{dialect}: {r.stderr}")
            self.assertEqual(r.stdout.strip(), "42")

        # Astra P2: nested window calls raise 42P20 in PG mode.
        rn = _run_cli(
            "CREATE TABLE nw(x INT); INSERT INTO nw VALUES (1); "
            "SELECT row_number() OVER (ORDER BY rank() OVER (ORDER BY x)) FROM nw;",
            dialect="pg",
        )
        self.assertNotEqual(rn.returncode, 0)
        self.assertIn("42P20", rn.stderr)

        # Astra P1 #1: S57 declines bare ungrouped columns (matches generic path).
        r1 = _run_cli(
            "CREATE TABLE bm(g INTEGER, label TEXT, v INTEGER); "
            "INSERT INTO bm VALUES (1, 'first', 10), (1, 'winner', 20); "
            "SELECT g, label, MAX(v) FROM bm GROUP BY g ORDER BY g;",
            dialect="sqlite",
        )
        self.assertEqual(r1.returncode, 0, r1.stderr)
        # Pre-existing generic GROUP BY path picks the first row rather than MAX row;
        # verify S57 declines the query and stays consistent with generic execution.
        self.assertEqual(r1.stdout.strip(), "1\tfirst\t20")

        # Astra P1 #3: S57 declines SQLite INTEGER vs BLOB mixed-affinity join.
        # (Pre-existing generic hash join path does not apply SQLite affinity coercion.)
        r3 = _run_cli(
            "CREATE TABLE jl(k INTEGER, g INTEGER); "
            "CREATE TABLE jr(k BLOB); "
            "INSERT INTO jl VALUES (1, 7); "
            "INSERT INTO jr VALUES ('1'); "
            "SELECT jl.g, COUNT(*) FILTER (WHERE jr.k IS NOT NULL) "
            "FROM jl JOIN jr ON jl.k = jr.k GROUP BY jl.g ORDER BY jl.g;",
            dialect="sqlite",
        )
        self.assertEqual(r3.returncode, 0, r3.stderr)
        self.assertEqual(r3.stdout.strip(), "")

        # Astra P1 #2: exact decimal preserved after int64 overflow + cancellation + fraction.
        r2 = _run_cli(
            "CREATE TABLE ov(g INT, x FLOAT); "
            "INSERT INTO ov VALUES (1, 9223372036854775807), (1, 2), (1, -9223372036854775807), (1, 0.5); "
            "SELECT g, SUM(x) FROM ov GROUP BY g;",
            dialect="pg",
        )
        self.assertEqual(r2.returncode, 0, r2.stderr)
        self.assertEqual(r2.stdout.strip(), "1\t2.5")

        # Astra P1 #6: special float followed by large finite values does not overflow.
        r6 = _run_cli(
            "CREATE TABLE spf(g INT, x FLOAT); "
            "INSERT INTO spf VALUES (1, 'Infinity'::float8), (1, 1e308), (1, 1e308); "
            "SELECT g, SUM(x) FROM spf GROUP BY g;",
            dialect="pg",
        )
        self.assertEqual(r6.returncode, 0, r6.stderr)
        self.assertEqual(r6.stdout.strip(), "1\tInfinity")

    def test_window_misuse_sqlstate_42p20(self) -> None:
        self._q("DROP TABLE IF EXISTS s56_wm")
        self._q("CREATE TABLE s56_wm (x int)")
        self._q("INSERT INTO s56_wm VALUES (1), (2), (3)")
        for sql in (
            "SELECT x FROM s56_wm WHERE row_number() OVER () = 1",
            "SELECT x FROM s56_wm GROUP BY row_number() OVER ()",
            "SELECT x FROM s56_wm HAVING row_number() OVER () = 1",
            "SELECT x FROM s56_wm LIMIT row_number() OVER ()",
        ):
            with self.subTest(sql=sql):
                self._assert_err(sql, "42P20", "window functions are not allowed")


if __name__ == "__main__":
    unittest.main()
