#!/usr/bin/env python3
"""Wave 38 S172 parser tests.

Covers src/sql/parser.lisp:
1. %parse-pg-tvf-alias-and-cols preserves CHAR(N) / CHARACTER(N) / BPCHAR(N)
   (and bare / array `[]' / `ARRAY' / `pg_catalog.' forms) instead of collapsing
   to TEXT / TEXT[]. Unblocks json.sql:770 and jsonb.sql:776 (`ca char(5)[]`).
2. FK parser SQLSTATEs:
   - Table-level FOREIGN KEY referencing a PG system column (e.g. tableoid)
     defers to engine FK validation so PG raises 0A000 (or 42P01 if parent is
     missing) instead of premature 42703.
   - Explicit FK column-count mismatch raises 42830 in PostgreSQL mode instead
     of 42000.
3. SQLite dialect parity (ASQL_DIALECT=sqlite): preserves 42000 / 42703 / TEXT.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg") -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    driver = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym}))\n'
        f'{expr}\n'
        f')\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        res = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


class TestWave38S172Parser(unittest.TestCase):
    def test_tvf_char_typmod_preserved_ast(self) -> None:
        out = _run_lisp(
            r"""
(flet ((tvf-types (sql)
         (let* ((st (asql.sql:parse-sql sql))
                (from (asql.sql:stmt-select-from st)))
           (asql.sql:tvf-ref-col-types from))))
  (dolist (pair
           '(("CHAR5_ARR" "SELECT * FROM json_to_record('{}') AS t(ca char(5)[])")
             ("CHARACTER5_ARR" "SELECT * FROM json_to_record('{}') AS t(ca character(5)[])")
             ("BPCHAR5_ARR" "SELECT * FROM json_to_record('{}') AS t(ca bpchar(5)[])")
             ("PGCAT_CHAR5_ARR" "SELECT * FROM json_to_record('{}') AS t(ca pg_catalog.char(5)[])")
             ("CHAR5_KW_ARR" "SELECT * FROM json_to_record('{}') AS t(ca char(5) array)")
             ("CHAR5_SCALAR" "SELECT * FROM json_to_record('{}') AS t(ca char(5))")
             ("CHAR_BARE" "SELECT * FROM json_to_record('{}') AS t(ca char)")
             ("VARCHAR5_ARR" "SELECT * FROM json_to_record('{}') AS t(va character varying(5)[])")))
    (format t "~A=~{~A~^,~}~%" (first pair) (tvf-types (second pair)))))
"""
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(lines["CHAR5_ARR"], "CHAR(5)[]")
        self.assertEqual(lines["CHARACTER5_ARR"], "CHARACTER(5)[]")
        self.assertEqual(lines["BPCHAR5_ARR"], "BPCHAR(5)[]")
        self.assertEqual(lines["PGCAT_CHAR5_ARR"], "CHAR(5)[]")
        self.assertEqual(lines["CHAR5_KW_ARR"], "CHAR(5)[]")
        self.assertEqual(lines["CHAR5_SCALAR"], "CHAR(5)")
        self.assertEqual(lines["CHAR_BARE"], "CHAR")
        self.assertEqual(lines["VARCHAR5_ARR"], "CHARACTER VARYING(5)[]")

    def test_json_and_jsonb_to_record_char5_padding(self) -> None:
        out = _run_lisp(
            r"""
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (flet ((exec-sql (sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil))
         (q-col (sql idx)
           (multiple-value-bind (cols rows) (exec-select (asql.sql:parse-sql sql) db nil nil)
             (declare (ignore cols))
             (aref (first rows) idx))))
    (exec-sql "CREATE TYPE jpop AS (a text, b int, c timestamp)")
    (exec-sql "CREATE TYPE jbpop AS (a text, b int, c timestamp)")
    (format t "J770=~A~%"
            (q-col "select *, c is null as c_is_null from json_to_record('{\"a\":1, \"b\":{\"c\":16, \"d\":2}, \"x\":8, \"ca\": [\"1 2\", 3], \"ia\": [[1,2],[3,4]], \"r\": {\"a\": \"aaa\", \"b\": 123}}'::json) as t(a int, b json, c text, x int, ca char(5)[], ia int[][], r jpop)" 4))
    (format t "JB776=~A~%"
            (q-col "select *, c is null as c_is_null from jsonb_to_record('{\"a\":1, \"b\":{\"c\":16, \"d\":2}, \"x\":8, \"ca\": [\"1 2\", 3], \"ia\": [[1,2],[3,4]], \"r\": {\"a\": \"aaa\", \"b\": 123}}'::jsonb) as t(a int, b jsonb, c text, x int, ca char(5)[], ia int[][], r jbpop)" 4))))
"""
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(lines["J770"], '{"1 2  ","3    "}')
        self.assertEqual(lines["JB776"], '{"1 2  ","3    "}')

    def test_fk_parser_sqlstates_pg(self) -> None:
        out = _run_lisp(
            r"""
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (flet ((try-sql (tag sql)
           (handler-case
               (progn
                 (exec-statement-1 db (asql.sql:parse-sql sql) nil)
                 (format t "~A=OK~%" tag))
             (sql-runtime-error (e)
               (format t "~A=~A|~A~%" tag
                       (asql-error-code e)
                       (asql-error-message e))))))
    (try-sql "SETUP" "CREATE TABLE PKTABLE (ptest1 int PRIMARY KEY, someoid oid)")
    (try-sql "SYS_CHILD" "CREATE TABLE FKTABLE_FAIL3 (ftest1 int, CONSTRAINT fkfail1 FOREIGN KEY (tableoid) REFERENCES PKTABLE(someoid))")
    (try-sql "SYS_PARENT" "CREATE TABLE FKTABLE_FAIL4 (ftest1 oid, CONSTRAINT fkfail1 FOREIGN KEY (ftest1) REFERENCES PKTABLE(tableoid))")
    (try-sql "SYS_NO_PARENT" "CREATE TABLE FKTABLE_FAIL5 (ftest1 int, CONSTRAINT fkfail1 FOREIGN KEY (tableoid) REFERENCES NO_SUCH_TABLE(x))")
    (try-sql "ARITY_MISMATCH" "CREATE TABLE FKTABLE_FAIL6 (ftest1 int, ftest2 int, CONSTRAINT fkfail6 FOREIGN KEY (ftest1, ftest2) REFERENCES PKTABLE(ptest1))")
    (try-sql "UNKNOWN_CHILD" "CREATE TABLE FKTABLE_FAIL1 (ftest1 int, CONSTRAINT fkfail1 FOREIGN KEY (ftest2) REFERENCES PKTABLE)")))
"""
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(lines["SETUP"], "OK")
        self.assertTrue(lines["SYS_CHILD"].startswith("0A000|"), lines["SYS_CHILD"])
        self.assertTrue(lines["SYS_PARENT"].startswith("0A000|"), lines["SYS_PARENT"])
        self.assertTrue(lines["SYS_NO_PARENT"].startswith("42P01|"), lines["SYS_NO_PARENT"])
        self.assertTrue(lines["ARITY_MISMATCH"].startswith("42830|"), lines["ARITY_MISMATCH"])
        self.assertTrue(lines["UNKNOWN_CHILD"].startswith("42703|"), lines["UNKNOWN_CHILD"])

    def test_sqlite_dialect_parity(self) -> None:
        out = _run_lisp(
            r"""
(flet ((try-parse (tag sql)
         (handler-case
             (progn
               (asql.sql:parse-sql sql)
               (format t "~A=OK~%" tag))
           (sql-runtime-error (e)
             (format t "~A=~A~%" tag (asql-error-code e))))))
  (try-parse "ARITY_MISMATCH" "CREATE TABLE child (a int, b int, FOREIGN KEY (a, b) REFERENCES parent(a))")
  (try-parse "TABLEOID_UNKNOWN" "CREATE TABLE child (a int, FOREIGN KEY (tableoid) REFERENCES parent(a))")
  (let* ((st (asql.sql:parse-sql "SELECT CAST('abc' AS char(5))"))
         (item (first (asql.sql:stmt-select-columns st)))
         (expr (asql.sql:select-item-expr item)))
    (format t "CAST_CHAR5=~A~%" (asql.sql:cast-expr-type expr))))
""",
            dialect="sqlite",
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(lines["ARITY_MISMATCH"], "42000")
        self.assertEqual(lines["TABLEOID_UNKNOWN"], "42703")
        self.assertEqual(lines["CAST_CHAR5"], "TEXT")


if __name__ == "__main__":
    unittest.main()
