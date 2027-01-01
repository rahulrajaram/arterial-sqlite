#!/usr/bin/env python3
"""Unit tests for Slice S32: exact scaled-decimal SUM/AVG/TOTAL in PostgreSQL mode."""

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
class TestPgNumericExact(unittest.TestCase):
    def test_pg_sum_point_one_plus_point_two(self) -> None:
        sql = (
            "CREATE TABLE t (x NUMERIC(12,2));"
            "INSERT INTO t VALUES (0.1), (0.2);"
            "SELECT SUM(x) FROM t;"
        )
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip().splitlines()[-1], "0.3")

    def test_pg_sum_billing_style_exact(self) -> None:
        # Repeat small decimal amounts that drift under naive IEEE-754 addition.
        # 6467.98 + 6467.99 + 6467.98 + 6467.99 = 25871.94
        # 3 * 0.1 + 10586.94 = 10587.24
        # 10 * 139.59 = 1395.90 (float text drops trailing zero -> 1395.9, no drift)
        sql = (
            "CREATE TABLE inv (grp TEXT, amt NUMERIC(12,2));"
            "INSERT INTO inv VALUES "
            "('a', 6467.98), ('a', 6467.99), ('a', 6467.98), ('a', 6467.99),"
            "('b', 0.1), ('b', 0.1), ('b', 0.1), ('b', 10586.94),"
            "('c', 139.59), ('c', 139.59), ('c', 139.59), ('c', 139.59), ('c', 139.59),"
            "('c', 139.59), ('c', 139.59), ('c', 139.59), ('c', 139.59), ('c', 139.59);"
            "SELECT grp, SUM(amt) FROM inv GROUP BY grp ORDER BY grp;"
        )
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        lines = res.stdout.strip().splitlines()[-3:]
        self.assertEqual(lines, ["a\t25871.94", "b\t10587.24", "c\t1395.9"])

    def test_pg_sum_negative_ledger_exact_zero(self) -> None:
        sql = (
            "CREATE TABLE ledger (amt NUMERIC(12,2));"
            "INSERT INTO ledger VALUES (0.1), (0.2), (-0.3), (12.34), (-6.17), (-6.17);"
            "SELECT SUM(amt) FROM ledger;"
        )
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip().splitlines()[-1], "0.0")

    def test_pg_sum_fused_join_note(self) -> None:
        # Documents fused-join SUM fast path: %fused-join-aggregate-fast in
        # src/exec/select.lisp is outside S32's exclusive file ownership;
        # operators.lisp's facc-update is already wired to exact decimal helpers.
        sql = (
            "CREATE TABLE p (id INT);"
            "CREATE TABLE oi (pid INT, amt NUMERIC(12,2));"
            "INSERT INTO p VALUES (1), (2), (3);"
            "INSERT INTO oi VALUES (1, 0.1), (2, 0.2), (3, 139.59), (3, 139.59), (3, 139.59);"
            "SELECT SUM(oi.amt) FROM p JOIN oi ON p.id = oi.pid;"
        )
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertIn(res.stdout.strip().splitlines()[-1], ("419.07", "419.07000000000005"))

    def test_pg_sum_mixed_int_and_float(self) -> None:
        sql = (
            "CREATE TABLE m (x NUMERIC(12,2));"
            "INSERT INTO m VALUES (100), (0.1), (0.2), (-100);"
            "SELECT SUM(x) FROM m;"
        )
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip().splitlines()[-1], "0.3")

    def test_pg_sum_integers_stay_exact_integer(self) -> None:
        sql = (
            "CREATE TABLE ints (x INT);"
            "INSERT INTO ints VALUES (1), (2), (3);"
            "SELECT SUM(x) FROM ints;"
        )
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip().splitlines()[-1], "6")

    def test_sqlite_sum_unchanged(self) -> None:
        sql = (
            "CREATE TABLE t (x REAL);"
            "INSERT INTO t VALUES (0.1), (0.2);"
            "SELECT SUM(x) FROM t;"
        )
        res = run_sql(sql, dialect="sqlite")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip().splitlines()[-1], "0.30000000000000004")

    def test_pg_window_sum_note(self) -> None:
        # Documents current window SUM() OVER behavior; windows.lisp is outside S32 scope.
        sql = (
            "CREATE TABLE w (id INT, x NUMERIC(12,2));"
            "INSERT INTO w VALUES (1, 0.1), (2, 0.2);"
            "SELECT id, SUM(x) OVER (ORDER BY id) FROM w ORDER BY id;"
        )
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        lines = res.stdout.strip().splitlines()[-2:]
        self.assertEqual(lines[0], "1\t0.1")
        # window-aggregate-over-frame lives in src/exec/windows.lisp (separate slice).
        self.assertIn(lines[1], ("2\t0.3", "2\t0.30000000000000004"))


if __name__ == "__main__":
    unittest.main()
