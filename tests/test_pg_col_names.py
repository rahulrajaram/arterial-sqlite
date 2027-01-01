#!/usr/bin/env python3
"""Unit tests for Slice S16: PostgreSQL unaliased expression column names."""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""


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


def query_columns_batch(sqls: list[str], dialect: str = "pg") -> list[list[str]]:
    quoted = " ".join(
        '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"' for s in sqls
    )
    kw = ":postgres" if dialect == "pg" else ":sqlite"
    form = f'''
(let ((asql.util:*sql-dialect* {kw})
      (db (asql.exec:open-db ":memory:")))
  (dolist (q (list {quoted}))
    (let* ((res (asql.exec:execute-sql db q))
           (cols (asql.exec::exec-result-columns res)))
      (princ "COLS:")
      (let ((first t))
        (map nil (lambda (c)
                   (unless first (princ ","))
                   (setq first nil)
                   (princ c))
             cols))
      (terpri)))
  (asql.exec:close-db db))
'''
    res = run_lisp(form, dialect=dialect)
    if res.returncode != 0:
        raise AssertionError(
            f"run_lisp failed (rc={res.returncode})\nstdout={res.stdout}\nstderr={res.stderr}"
        )
    out: list[list[str]] = []
    for line in res.stdout.splitlines():
        if line.startswith("COLS:"):
            payload = line[len("COLS:") :]
            out.append(payload.split(",") if payload else [])
    if len(out) != len(sqls):
        raise AssertionError(
            f"expected {len(sqls)} COLS: lines, got {len(out)} in stdout={res.stdout!r}\nstderr={res.stderr!r}"
        )
    return out


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable",
)
class TestPgColumnNames(unittest.TestCase):
    def test_pg_cast_column_names(self) -> None:
        cases = [
            ("SELECT CAST(2.5 AS INTEGER)", ["int4"]),
            ("SELECT CAST(-2.5 AS INTEGER)", ["int4"]),
            ("SELECT CAST(1 AS INT8)", ["int8"]),
            ("SELECT CAST(1 AS INT2)", ["int2"]),
            ("SELECT CAST(1 AS BOOLEAN)", ["bool"]),
            ("SELECT CAST(1.5 AS REAL)", ["float4"]),
            ("SELECT CAST(1.5 AS DOUBLE PRECISION)", ["float8"]),
            ("SELECT CAST(1.5 AS NUMERIC)", ["numeric"]),
            ("SELECT CAST(1 AS TEXT)", ["text"]),
            ("SELECT CAST('a' AS VARCHAR)", ["varchar"]),
            ("SELECT CAST('a' AS BYTEA)", ["bytea"]),
            ("SELECT CAST('2027-01-01' AS DATE)", ["date"]),
            ("SELECT CAST('12:00:00' AS TIME)", ["time"]),
            ("SELECT CAST('2027-01-01 12:00:00' AS TIMESTAMP)", ["timestamp"]),
            ("SELECT CAST('2027-01-01 12:00:00Z' AS TIMESTAMPTZ)", ["timestamptz"]),
        ]
        got = query_columns_batch([sql for sql, _ in cases], dialect="pg")
        for (sql, expected), actual in zip(cases, got):
            with self.subTest(sql=sql):
                self.assertEqual(actual, expected)

    def test_pg_cast_outname_aliases_direct(self) -> None:
        form = r'''
(progn
  (dolist (pair '(("INTEGER" . "int4") ("INT" . "int4") ("INT4" . "int4")
                  ("BIGINT" . "int8") ("INT8" . "int8")
                  ("SMALLINT" . "int2") ("INT2" . "int2")
                  ("BOOLEAN" . "bool") ("BOOL" . "bool")
                  ("REAL" . "float4") ("FLOAT4" . "float4")
                  ("DOUBLE PRECISION" . "float8") ("FLOAT8" . "float8") ("FLOAT" . "float8")
                  ("NUMERIC" . "numeric") ("DECIMAL" . "numeric")
                  ("TEXT" . "text")
                  ("VARCHAR" . "varchar") ("CHARACTER VARYING" . "varchar")
                  ("BYTEA" . "bytea") ("BLOB" . "bytea")
                  ("DATE" . "date") ("TIME" . "time")
                  ("TIMESTAMP" . "timestamp") ("TIMESTAMPTZ" . "timestamptz")
                  ("VARCHAR(20)" . "varchar")
                  ("CUSTOM_TYPE" . "custom_type")))
    (let ((got (asql.exec::pg-cast-outname (car pair))))
      (assert (string= got (cdr pair))
              nil "expected ~S for ~S, got ~S" (cdr pair) (car pair) got)))
  (princ "PG_CAST_OUTNAME_OK")
  (terpri))
'''
        res = run_lisp(form, dialect="pg")
        self.assertEqual(res.returncode, 0, f"stdout={res.stdout}\nstderr={res.stderr}")
        self.assertIn("PG_CAST_OUTNAME_OK", res.stdout)

    def test_pg_binary_like_and_alias_column_names(self) -> None:
        cases = [
            ("SELECT 1 + 2", ["?column?"]),
            ("SELECT 1.5 % 0.4", ["?column?"]),
            ("SELECT 'Abc' LIKE 'abc'", ["?column?"]),
            ("SELECT 'Abc' ILIKE 'abc'", ["?column?"]),
            ("SELECT 42", ["?column?"]),
            (
                "SELECT CAST(2.5 AS INTEGER) AS n, 1.5 % 0.4 AS rem, 'Abc' LIKE 'abc' AS lk, 'Abc' ILIKE 'abc' AS ilk",
                ["n", "rem", "lk", "ilk"],
            ),
        ]
        got = query_columns_batch([sql for sql, _ in cases], dialect="pg")
        for (sql, expected), actual in zip(cases, got):
            with self.subTest(sql=sql):
                self.assertEqual(actual, expected)

    def test_sqlite_keeps_expr_fallback(self) -> None:
        got = query_columns_batch(
            ["SELECT CAST(2.5 AS INTEGER), 1 + 2, 'Abc' LIKE 'abc'"],
            dialect="sqlite",
        )
        self.assertEqual(got, [["expr", "expr", "expr"]])


if __name__ == "__main__":
    unittest.main()
