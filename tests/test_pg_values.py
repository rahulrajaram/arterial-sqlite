#!/usr/bin/env python3
"""Unit tests for Slice S4: strict PostgreSQL value and operator semantics."""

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
    dialect: str | None = None,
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


def run_lisp(
    form: str,
    dialect: str = "pg",
    timeout: int = 30,
) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env.pop("ASQL_MODE", None)
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_DIALECT"] = dialect
    load_path = str(REPO_ROOT / "load.lisp")
    expr = f'(load "{load_path}") {form}'
    return subprocess.run(
        [DEFAULT_ARTERIAL, "eval", "-p", expr],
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
class TestPgStrictValues(unittest.TestCase):
    def test_pg_division_by_zero_raises_22012(self) -> None:
        for sql in ("SELECT 1/0;", "SELECT 1.0/0.0;", "SELECT 1%0;", "SELECT 1.5%0.0;"):
            with self.subTest(sql=sql):
                res = run_sql(sql, dialect="pg")
                self.assertNotEqual(res.returncode, 0, f"expected error for {sql}, got stdout={res.stdout!r}")
                self.assertIn("22012", res.stderr, res.stderr)
                self.assertIn("division by zero", res.stderr.lower(), res.stderr)

    def test_sqlite_division_by_zero_returns_null(self) -> None:
        res = run_sql("SELECT 1/0, 1.0/0.0, 1%0;", dialect="sqlite")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "\\N\t\\N\t\\N")

        # Default (unset ASQL_DIALECT) now uses PostgreSQL semantics (S13 / A1).
        res_default = run_sql("SELECT 1/0, 1.0/0.0, 1%0;", dialect=None)
        self.assertNotEqual(res_default.returncode, 0, f"expected error for default dialect, got stdout={res_default.stdout!r}")
        self.assertIn("22012", res_default.stderr, res_default.stderr)
        self.assertIn("division by zero", res_default.stderr.lower(), res_default.stderr)

    def test_pg_like_is_case_sensitive(self) -> None:
        res = run_sql(
            "SELECT 'Abc' LIKE 'abc', 'Abc' LIKE 'Ab%', 'Abc' LIKE 'a_c', 'Abc' LIKE 'A_c';",
            dialect="pg",
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "0\t1\t0\t1")

    def test_sqlite_like_is_case_insensitive(self) -> None:
        res = run_sql(
            "SELECT 'Abc' LIKE 'abc', 'Abc' LIKE 'Ab%', 'Abc' LIKE 'a_c';",
            dialect="sqlite",
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "1\t1\t1")

    def test_pg_cast_invalid_syntax_raises_22p02(self) -> None:
        bad_casts = (
            "SELECT CAST('abc' AS INTEGER);",
            "SELECT CAST('12abc' AS INTEGER);",
            "SELECT CAST('' AS INTEGER);",
            "SELECT CAST('3.14' AS INTEGER);",
            "SELECT CAST('abc' AS REAL);",
            "SELECT CAST('1.2.3' AS REAL);",
            "SELECT CAST('1e' AS REAL);",
        )
        for sql in bad_casts:
            with self.subTest(sql=sql):
                res = run_sql(sql, dialect="pg")
                self.assertNotEqual(res.returncode, 0, f"expected error for {sql}, got stdout={res.stdout!r}")
                self.assertIn("22P02", res.stderr, res.stderr)
                self.assertIn("invalid input syntax", res.stderr.lower(), res.stderr)

    def test_pg_cast_valid_numeric_via_sql(self) -> None:
        res = run_sql(
            "SELECT CAST('42' AS INT4), CAST('  -7  ' AS INT8), CAST('3.5' AS REAL), CAST('  +2.25e1 ' AS FLOAT);",
            dialect="pg",
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "42\t-7\t3.5\t22.5")

    def test_sqlite_cast_invalid_returns_zero(self) -> None:
        res = run_sql("SELECT CAST('abc' AS INTEGER), CAST('12abc' AS INTEGER), CAST('abc' AS REAL);", dialect="sqlite")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "0\t12\t0.0")

    def test_pg_sql_cast_boolean_and_aliases_direct(self) -> None:
        # Exercise asql.exec:sql-cast directly so PG-specific target aliases
        # (including BOOL/BOOLEAN, which parser.lisp currently maps to INTEGER
        # in *type-aliases*) are verified at the value layer.
        lisp = r'''
(let ((asql.util:*sql-dialect* :postgres))
  (assert (= 1 (asql.exec::sql-cast "true" "BOOLEAN")))
  (assert (= 1 (asql.exec::sql-cast "  T " "BOOL")))
  (assert (= 1 (asql.exec::sql-cast "1" "BOOLEAN")))
  (assert (= 1 (asql.exec::sql-cast "YeS" "BOOLEAN")))
  (assert (= 1 (asql.exec::sql-cast "on" "BOOL")))
  (assert (= 0 (asql.exec::sql-cast "false" "BOOLEAN")))
  (assert (= 0 (asql.exec::sql-cast " f " "BOOL")))
  (assert (= 0 (asql.exec::sql-cast "0" "BOOLEAN")))
  (assert (= 0 (asql.exec::sql-cast "NO" "BOOLEAN")))
  (assert (= 0 (asql.exec::sql-cast "off" "BOOL")))
  (dolist (bad '("maybe" "2" ""))
    (let ((raised nil))
      (handler-case (asql.exec::sql-cast bad "BOOLEAN")
        (asql.util:sql-runtime-error (e)
          (setq raised (string= (asql.util::asql-error-code e) "22P02"))))
      (assert raised)))
  (assert (= 42 (asql.exec::sql-cast "42" "INT4")))
  (assert (= 42 (asql.exec::sql-cast "42" "INT")))
  (assert (= 42 (asql.exec::sql-cast "42" "INT2")))
  (assert (= 42 (asql.exec::sql-cast "42" "INT8")))
  (assert (= 42 (asql.exec::sql-cast "42" "BIGINT")))
  (assert (= 42 (asql.exec::sql-cast "42" "SMALLINT")))
  (assert (= 42 (asql.exec::sql-cast "42" "SERIAL")))
  (assert (= 42 (asql.exec::sql-cast "42" "BIGSERIAL")))
  (assert (= 42 (asql.exec::sql-cast "42" "SMALLSERIAL")))
  (assert (= 3.5d0 (asql.exec::sql-cast "3.5" "FLOAT4")))
  (assert (= 3.5d0 (asql.exec::sql-cast "3.5" "FLOAT8")))
  (assert (= 3.5d0 (asql.exec::sql-cast "3.5" "DOUBLE PRECISION")))
  (assert (= 3.5d0 (asql.exec::sql-cast "3.5" "NUMERIC")))
  (assert (= 3.5d0 (asql.exec::sql-cast "3.5" "DECIMAL")))
  (assert (string= "hi" (asql.exec::sql-cast "hi" "VARCHAR")))
  (assert (string= "hi" (asql.exec::sql-cast "hi" "CHARACTER VARYING")))
  (assert (string= "2027-01-01" (asql.exec::sql-cast "2027-01-01" "TIMESTAMPTZ")))
  (assert (string= "2027-01-01" (asql.exec::sql-cast "2027-01-01" "TIMESTAMP")))
  (assert (string= "2027-01-01" (asql.exec::sql-cast "2027-01-01" "DATE")))
  (assert (string= "12:00:00" (asql.exec::sql-cast "12:00:00" "TIME")))
  (assert (asql.exec::sql-blob-p (asql.exec::sql-cast "hi" "BYTEA")))
  (princ "PG_CAST_DIRECT_OK")
  (terpri))
'''
        res = run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, f"stdout={res.stdout}\nstderr={res.stderr}")
        self.assertIn("PG_CAST_DIRECT_OK", res.stdout)


if __name__ == "__main__":
    unittest.main()
