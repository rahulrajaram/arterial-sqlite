#!/usr/bin/env python3
"""Tests for PostgreSQL generate_series() SRF and FROM (VALUES ...) AS v(col1, ...) (S49)."""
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
class TestPgGenerateSeriesAndValues(unittest.TestCase):
    _srv: subprocess.Popen[bytes] | None = None
    _tmp: str = ""
    _client: pg_oracle.PgWireClient | None = None

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.mkdtemp(prefix="asql-s49-gs-", dir=os.environ.get("TMPDIR", "/tmp"))
        db_path = os.path.join(cls._tmp, "s49.db")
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

    def _assert_ok(self, sql: str, expected_cols: list[str], expected_rows: list[list[str | None]]) -> None:
        res = self._q(sql)
        if res["sqlstate"] is not None:
            self.fail(f"Expected OK for {sql!r}, got error {res['sqlstate']}: {res.get('error_message')}")
        self.assertEqual(res["columns"], expected_cols, f"Column mismatch for {sql!r}")
        self.assertEqual(res["rows"], expected_rows, f"Row mismatch for {sql!r}")

    def _assert_err(self, sql: str, expected_sqlstate: str, msg_substring: str = "") -> None:
        res = self._q(sql)
        if res["sqlstate"] is None:
            self.fail(f"Expected error {expected_sqlstate} for {sql!r}, got OK rows={res['rows']}")
        self.assertEqual(res["sqlstate"], expected_sqlstate, f"SQLSTATE mismatch for {sql!r}: {res.get('error_message')}")
        if msg_substring:
            self.assertIn(msg_substring.lower(), (res.get("error_message") or "").lower())

    def test_generate_series_basic(self) -> None:
        self._assert_ok(
            "SELECT * FROM generate_series(1, 5)",
            ["generate_series"],
            [["1"], ["2"], ["3"], ["4"], ["5"]],
        )

    def test_generate_series_empty_range(self) -> None:
        self._assert_ok(
            "SELECT * FROM generate_series(5, 1)",
            ["generate_series"],
            [],
        )
        self._assert_ok(
            "SELECT * FROM generate_series(1, 5, -1)",
            ["generate_series"],
            [],
        )

    def test_generate_series_negative_step(self) -> None:
        self._assert_ok(
            "SELECT * FROM generate_series(5, 1, -1)",
            ["generate_series"],
            [["5"], ["4"], ["3"], ["2"], ["1"]],
        )

    def test_generate_series_custom_step(self) -> None:
        self._assert_ok(
            "SELECT * FROM generate_series(1, 10, 3)",
            ["generate_series"],
            [["1"], ["4"], ["7"], ["10"]],
        )

    def test_generate_series_zero_step_error(self) -> None:
        self._assert_err(
            "SELECT * FROM generate_series(1, 5, 0)",
            "22023",
            "step size cannot equal zero",
        )
        self._assert_err(
            "SELECT * FROM generate_series('+4567890123456789'::int8, '+4567890123456799'::int8, 0)",
            "22023",
            "step size cannot equal zero",
        )

    def test_generate_series_null_arg_empty(self) -> None:
        self._assert_ok(
            "SELECT * FROM generate_series(NULL, 5)",
            ["generate_series"],
            [],
        )
        self._assert_ok(
            "SELECT * FROM generate_series(1, 5, NULL::int)",
            ["generate_series"],
            [],
        )
        self._assert_ok(
            "SELECT * FROM generate_series(NULL::int, 5, 0)",
            ["generate_series"],
            [],
        )

    def test_generate_series_aliases(self) -> None:
        self._assert_ok(
            "SELECT * FROM generate_series(1, 3) AS g",
            ["g"],
            [["1"], ["2"], ["3"]],
        )
        self._assert_ok(
            "SELECT g.g FROM generate_series(1, 3) AS g",
            ["g"],
            [["1"], ["2"], ["3"]],
        )
        self._assert_ok(
            "SELECT g.n FROM generate_series(1, 3) AS g(n)",
            ["n"],
            [["1"], ["2"], ["3"]],
        )
        self._assert_ok(
            "SELECT * FROM generate_series(1, 3) AS g(n)",
            ["n"],
            [["1"], ["2"], ["3"]],
        )
        self._assert_err(
            "SELECT * FROM generate_series(1, 3) AS g(a, b)",
            "42P10",
        )

    def test_generate_series_aggregates_nan(self) -> None:
        self._assert_ok(
            "SELECT sum('NaN'::numeric) FROM generate_series(1, 3)",
            ["sum"],
            [["NaN"]],
        )
        self._assert_ok(
            "SELECT avg('NaN'::numeric) FROM generate_series(1, 3)",
            ["avg"],
            [["NaN"]],
        )
        self._assert_ok(
            "SELECT sum(null::int4) FROM generate_series(1, 3)",
            ["sum"],
            [[None]],
        )

    def test_generate_series_int8_large_and_overflow(self) -> None:
        self._assert_ok(
            "SELECT * FROM generate_series('+4567890123456789'::int8, '+4567890123456799'::int8, 2)",
            ["generate_series"],
            [
                ["4567890123456789"],
                ["4567890123456791"],
                ["4567890123456793"],
                ["4567890123456795"],
                ["4567890123456797"],
                ["4567890123456799"],
            ],
        )
        self._assert_ok(
            "SELECT * FROM generate_series(9223372036854775805::int8, 9223372036854775807::int8, 2)",
            ["generate_series"],
            [["9223372036854775805"], ["9223372036854775807"]],
        )
        self._assert_err(
            "SELECT * FROM generate_series('9223372036854775808'::int8, 1::int8)",
            "22003",
        )

    def test_generate_series_dynamic_expression_and_schema(self) -> None:
        self._assert_ok(
            "SELECT * FROM pg_catalog.generate_series(1, 3)",
            ["generate_series"],
            [["1"], ["2"], ["3"]],
        )
        self._assert_ok(
            "SELECT * FROM generate_series(1 + 1, 2 * 3, 2)",
            ["generate_series"],
            [["2"], ["4"], ["6"]],
        )
        self._assert_ok(
            "SELECT * FROM generate_series((SELECT 1), (SELECT 3))",
            ["generate_series"],
            [["1"], ["2"], ["3"]],
        )
        self._assert_err(
            "SELECT * FROM generate_series((SELECT 1), (SELECT 3), (SELECT 0))",
            "22023",
            "step size cannot equal zero",
        )

    def test_from_values_alias_lists(self) -> None:
        self._assert_ok(
            "SELECT v FROM (VALUES (1), (2), (3)) AS v (v)",
            ["v"],
            [["1"], ["2"], ["3"]],
        )
        self._assert_ok(
            "SELECT count(v) FROM (VALUES (1), (2), (3)) AS v (v)",
            ["count"],
            [["3"]],
        )
        self._assert_ok(
            "SELECT id, label FROM (VALUES (1, 'a'), (2, 'b')) v(id, label)",
            ["id", "label"],
            [["1", "a"], ["2", "b"]],
        )
        self._assert_ok(
            "SELECT * FROM (VALUES (1, 2)) AS v (a)",
            ["a", "column2"],
            [["1", "2"]],
        )
        self._assert_ok(
            "SELECT sum(x::float8) FROM (VALUES ('1'), ('infinity')) v(x)",
            ["sum"],
            [["Infinity"]],
        )
        self._assert_err(
            "SELECT * FROM (VALUES (1)) AS v (a, b)",
            "42P10",
        )
        self._assert_err(
            "SELECT * FROM (VALUES (1), (2, 3)) AS v (a, b)",
            "42601",
        )

    def test_from_subquery_alias_list(self) -> None:
        self._assert_ok(
            "SELECT x, y FROM (SELECT 10, 20) AS s(x, y)",
            ["x", "y"],
            [["10", "20"]],
        )
        self._assert_ok(
            "SELECT s.x, s.y FROM (SELECT 10 AS a, 20 AS b ORDER BY a) AS s(x, y)",
            ["x", "y"],
            [["10", "20"]],
        )

    def test_generate_series_guard_and_malformed_encoded_name(self) -> None:
        self._assert_err(
            "SELECT * FROM generate_series(1, 9223372036854775807) LIMIT 1",
            "0A000",
            "materialization limit",
        )
        self._assert_err(
            "SELECT * FROM __asql_gs__a_b_c",
            "42P01",
        )
        self._assert_err(
            "SELECT * FROM __asql_gs__1_2_3_4",
            "42P01",
        )
        self._assert_err(
            'SELECT * FROM "__asql_gs__1_+2_1"',
            "42P01",
        )

    def test_sqlite_dialect_unchanged(self) -> None:
        r = _run_cli("VALUES (1, 'a'), (2, 'b');", dialect="sqlite")
        self.assertEqual(r.returncode, 0, r.stderr)
        r_gs = _run_cli("SELECT * FROM generate_series(1, 3);", dialect="sqlite")
        self.assertNotEqual(r_gs.returncode, 0)


if __name__ == "__main__":
    unittest.main()
