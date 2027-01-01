#!/usr/bin/env python3
"""Unit tests for Wave 4 PostgreSQL builtins and exact integer formatting."""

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
class TestPgWave4Builtins(unittest.TestCase):
    def _assert_pg(self, sql: str, expected: str) -> None:
        with self.subTest(dialect="pg", sql=sql):
            res = run_sql(sql, dialect="pg")
            self.assertEqual(res.returncode, 0, res.stderr)
            self.assertEqual(res.stdout.strip(), expected)

    def _assert_sqlite(self, sql: str, expected: str) -> None:
        with self.subTest(dialect="sqlite", sql=sql):
            res = run_sql(sql, dialect="sqlite")
            self.assertEqual(res.returncode, 0, res.stderr)
            self.assertEqual(res.stdout.strip(), expected)

    def test_char_length_and_character_length(self) -> None:
        self._assert_pg("SELECT CHAR_LENGTH('hello');", "5")
        self._assert_pg("SELECT CHARACTER_LENGTH('hello');", "5")
        self._assert_pg("SELECT CHAR_LENGTH('');", "0")
        self._assert_pg("SELECT CHAR_LENGTH(NULL);", "\\N")
        self._assert_sqlite("SELECT CHAR_LENGTH('hello');", "5")
        self._assert_sqlite("SELECT CHARACTER_LENGTH('hello');", "5")

    def test_trunc_scale(self) -> None:
        self._assert_pg("SELECT TRUNC(2.567, 2);", "2.56")
        self._assert_pg("SELECT TRUNC(-2.567, 2);", "-2.56")
        self._assert_pg("SELECT TRUNC(1.29, 2);", "1.29")
        self._assert_pg("SELECT TRUNC(123.45, -1);", "120")
        self._assert_pg("SELECT TRUNC(2.9, 0);", "2")
        self._assert_pg("SELECT TRUNC(2.9);", "2")
        self._assert_pg("SELECT TRUNC(-2.9);", "-2")
        self._assert_pg("SELECT TRUNC(NULL, 2);", "\\N")
        self._assert_pg("SELECT TRUNC(2.567, NULL);", "\\N")
        self._assert_sqlite("SELECT TRUNC(2.9);", "2.0")
        self._assert_sqlite("SELECT TRUNC(-2.9);", "-2.0")
        self._assert_sqlite("SELECT TRUNC(2.567, 2);", "2.56")

    def test_div(self) -> None:
        self._assert_pg("SELECT DIV(17, 5);", "3")
        self._assert_pg("SELECT DIV(-17, 5);", "-3")
        self._assert_pg("SELECT DIV(17, -5);", "-3")
        self._assert_pg("SELECT DIV(-17, -5);", "3")
        self._assert_pg("SELECT DIV(17.5, 5);", "3")
        self._assert_pg("SELECT DIV(NULL, 5);", "\\N")
        self._assert_pg("SELECT DIV(17, NULL);", "\\N")
        res = run_sql("SELECT DIV(17, 0);", dialect="pg")
        self.assertNotEqual(res.returncode, 0, f"expected error, got stdout={res.stdout!r}")
        self.assertIn("22012", res.stderr, res.stderr)
        self._assert_sqlite("SELECT DIV(17, 5);", "3")
        self._assert_sqlite("SELECT DIV(17, 0);", "\\N")

    def test_bool_aggregates_pg_and_sqlite(self) -> None:
        sql = """
        CREATE TABLE b (g INT, v INT);
        INSERT INTO b VALUES (1, 1), (1, 1), (2, 1), (2, 0), (3, 0), (3, 0), (4, NULL);
        SELECT g, BOOL_AND(v), EVERY(v), BOOL_OR(v) FROM b GROUP BY g ORDER BY g;
        """
        self._assert_pg(
            sql,
            "1\tt\tt\tt\n2\tf\tf\tt\n3\tf\tf\tf\n4\t\\N\t\\N\t\\N",
        )
        self._assert_sqlite(
            sql,
            "1\t1\t1\t1\n2\t0\t0\t1\n3\t0\t0\t0\n4\t\\N\t\\N\t\\N",
        )
        empty_sql = """
        CREATE TABLE be (v INT);
        SELECT BOOL_AND(v), EVERY(v), BOOL_OR(v) FROM be;
        """
        self._assert_pg(empty_sql, "\\N\t\\N\t\\N")
        self._assert_sqlite(empty_sql, "\\N\t\\N\t\\N")

    def test_exact_integer_math_output_pg_vs_sqlite(self) -> None:
        pg_cases = (
            ("SELECT CEIL(2.3);", "3"),
            ("SELECT CEIL(-2.3);", "-2"),
            ("SELECT CEILING(2.3);", "3"),
            ("SELECT FLOOR(2.7);", "2"),
            ("SELECT FLOOR(-2.7);", "-3"),
            ("SELECT ROUND(2.3);", "2"),
            ("SELECT ROUND(2.7);", "3"),
            ("SELECT TRUNC(2.3);", "2"),
            ("SELECT POWER(2, 10);", "1024"),
            ("SELECT POW(3, 4);", "81"),
            ("SELECT SQRT(81);", "9"),
            ("SELECT MOD(17, 5);", "2"),
            ("SELECT MOD(1.5, 0.4);", "0.3"),
        )
        for sql, expected in pg_cases:
            self._assert_pg(sql, expected)

        res = run_sql("SELECT MOD(17, 0);", dialect="pg")
        self.assertNotEqual(res.returncode, 0, f"expected error, got stdout={res.stdout!r}")
        self.assertIn("22012", res.stderr, res.stderr)

        sqlite_cases = (
            ("SELECT CEIL(2.3);", "3.0"),
            ("SELECT CEILING(2.3);", "3.0"),
            ("SELECT FLOOR(2.7);", "2.0"),
            ("SELECT ROUND(2.3);", "2.0"),
            ("SELECT TRUNC(2.3);", "2.0"),
            ("SELECT POWER(2, 10);", "1024.0"),
            ("SELECT SQRT(81);", "9.0"),
            ("SELECT MOD(17, 5);", "2.0"),
        )
        for sql, expected in sqlite_cases:
            self._assert_sqlite(sql, expected)


if __name__ == "__main__":
    unittest.main()
