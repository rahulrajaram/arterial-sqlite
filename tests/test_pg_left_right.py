#!/usr/bin/env python3
"""Unit tests for Slice S14: LEFT()/RIGHT() function call parsing."""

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
class TestPgLeftRight(unittest.TestCase):
    def test_left_and_right_functions(self) -> None:
        for dialect in ("pg", "sqlite"):
            with self.subTest(dialect=dialect, case="left"):
                res = run_sql("SELECT left('abcdef', 2);", dialect=dialect)
                self.assertEqual(res.returncode, 0, res.stderr)
                self.assertEqual(res.stdout.strip(), "ab")
            with self.subTest(dialect=dialect, case="right"):
                res = run_sql("SELECT right('abcdef', 2);", dialect=dialect)
                self.assertEqual(res.returncode, 0, res.stderr)
                self.assertEqual(res.stdout.strip(), "ef")
            with self.subTest(dialect=dialect, case="left_negative"):
                res = run_sql("SELECT left('abc', -1);", dialect=dialect)
                self.assertEqual(res.returncode, 0, res.stderr)
                self.assertEqual(res.stdout.strip(), "ab")

    def test_left_and_right_joins_unchanged(self) -> None:
        sql = (
            "CREATE TABLE a (id INT, val TEXT);"
            "CREATE TABLE b (id INT, bval TEXT);"
            "INSERT INTO a VALUES (1, 'x'), (2, 'y');"
            "INSERT INTO b VALUES (2, 'm'), (3, 'n');"
            "SELECT a.id, COALESCE(b.bval, '') FROM a LEFT JOIN b ON a.id = b.id ORDER BY a.id;"
            "SELECT COALESCE(a.val, ''), b.id FROM a RIGHT JOIN b ON a.id = b.id ORDER BY b.id;"
        )
        expected = ["1\t", "2\tm", "y\t2", "\t3"]
        for dialect in ("pg", "sqlite"):
            with self.subTest(dialect=dialect):
                res = run_sql(sql, dialect=dialect)
                self.assertEqual(res.returncode, 0, res.stderr)
                lines = res.stdout.strip().splitlines()
                self.assertEqual(lines, expected)

    def test_left_and_right_outer_joins_unchanged(self) -> None:
        sql = (
            "CREATE TABLE a (id INT, val TEXT);"
            "CREATE TABLE b (id INT, bval TEXT);"
            "INSERT INTO a VALUES (1, 'x'), (2, 'y');"
            "INSERT INTO b VALUES (2, 'm'), (3, 'n');"
            "SELECT a.id, COALESCE(b.bval, '') FROM a LEFT OUTER JOIN b ON a.id = b.id ORDER BY a.id;"
            "SELECT COALESCE(a.val, ''), b.id FROM a RIGHT OUTER JOIN b ON a.id = b.id ORDER BY b.id;"
        )
        expected = ["1\t", "2\tm", "y\t2", "\t3"]
        for dialect in ("pg", "sqlite"):
            with self.subTest(dialect=dialect):
                res = run_sql(sql, dialect=dialect)
                self.assertEqual(res.returncode, 0, res.stderr)
                lines = res.stdout.strip().splitlines()
                self.assertEqual(lines, expected)


if __name__ == "__main__":
    unittest.main()
