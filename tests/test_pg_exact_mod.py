#!/usr/bin/env python3
"""Unit tests for Slice S17: exact decimal modulo in PostgreSQL mode."""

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
class TestPgExactMod(unittest.TestCase):
    def test_pg_exact_decimal_mod_values(self) -> None:
        cases = (
            ("SELECT 1.5 % 0.4;", "0.3"),
            ("SELECT 10.5 % 0.3;", "0.0"),
            ("SELECT 5.25 % 0.5;", "0.25"),
            ("SELECT -1.5 % 0.4;", "-0.3"),
        )
        for sql, expected in cases:
            with self.subTest(sql=sql):
                res = run_sql(sql, dialect="pg")
                self.assertEqual(res.returncode, 0, res.stderr)
                self.assertEqual(res.stdout.strip(), expected)

    def test_pg_exact_decimal_mod_div_zero(self) -> None:
        res = run_sql("SELECT 1.5 % 0.0;", dialect="pg")
        self.assertNotEqual(res.returncode, 0, f"expected error, got stdout={res.stdout!r}")
        self.assertIn("22012", res.stderr, res.stderr)
        self.assertIn("division by zero", res.stderr.lower(), res.stderr)

    def test_sqlite_mod_unchanged(self) -> None:
        res = run_sql("SELECT 1.5 % 0.4;", dialect="sqlite")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "\\N")


if __name__ == "__main__":
    unittest.main()
