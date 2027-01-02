#!/usr/bin/env python3
"""Wave 38 S177 tests: PG domain NOT NULL and CHECK validation in JSON/JSONB record population.

Covers src/exec/builtins-json.lisp:
1. %pg-json-validate-missing-field-domain validates base/default field values
   against domain constraints (including NOT NULL -> 23502) even when the key
   is absent from the JSON/JSONB object. Fixes json.sql:461 and jsonb equivalent.
2. %pg-json-eval-domain-ast-checks evaluates declarative AST CHECK constraints
   stored in asql-domain-checks (base-to-derived across transitive domains)
   with VALUE bound to the coerced field value when no compiled check-fn is
   attached. Fixes json.sql:480,489 and jsonb equivalents.
3. SQL NULL passes domain CHECK (when not NOT NULL) and valid values pass.
4. SQLite dialect parity: %pg-json-eval-domain-ast-checks is a no-op outside PG.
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


class TestWave38S177JsonDomainValidation(unittest.TestCase):
    def test_missing_field_not_null_and_array_domain_checks(self) -> None:
        out = _run_lisp(
            r"""
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (flet ((exec-sql (sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil))
         (q-result (sql)
           (handler-case
               (multiple-value-bind (cols rows)
                   (exec-select (asql.sql:parse-sql sql) db nil nil)
                 (declare (ignore cols))
                 (let ((v (aref (first rows) 0)))
                   (if (sql-null-p v) "OK:NULL" (format nil "OK:~A" v))))
             (sql-runtime-error (e)
               (format nil "ERR:~A" (asql-error-code e))))))
    (exec-sql "CREATE DOMAIN js_int_not_null AS int NOT NULL")
    (exec-sql "CREATE DOMAIN js_int_not_null_sub AS js_int_not_null")
    (exec-sql "CREATE DOMAIN js_int_array_1d AS int[] CHECK(array_length(VALUE, 1) = 3)")
    (exec-sql "CREATE DOMAIN js_int_array_2d AS int[][] CHECK(array_length(VALUE, 2) = 3)")
    (exec-sql "CREATE TYPE jsrec_i_not_null AS (i js_int_not_null)")
    (exec-sql "CREATE TYPE jsrec_sub AS (i js_int_not_null_sub)")
    (exec-sql "CREATE TYPE jsrec AS (ia1d js_int_array_1d, ia2d js_int_array_2d)")
    ;; Missing field on NOT NULL domain (json.sql:461 + jsonb)
    (format t "J461=~A~%" (q-result "SELECT i FROM json_populate_record(NULL::jsrec_i_not_null, '{\"x\": 43.2}') q"))
    (format t "B461=~A~%" (q-result "SELECT i FROM jsonb_populate_record(NULL::jsrec_i_not_null, '{\"x\": 43.2}') q"))
    ;; Explicit null and valid value
    (format t "J462=~A~%" (q-result "SELECT i FROM json_populate_record(NULL::jsrec_i_not_null, '{\"i\": null}') q"))
    (format t "J463=~A~%" (q-result "SELECT i FROM json_populate_record(NULL::jsrec_i_not_null, '{\"i\": 12345}') q"))
    ;; Missing field on derived domain inherits base NOT NULL
    (format t "SUB_MISS=~A~%" (q-result "SELECT i FROM json_populate_record(NULL::jsrec_sub, '{\"x\": 1}') q"))
    ;; Non-null base row satisfies missing NOT NULL domain field
    (format t "BASE_OK=~A~%"
            (aref (%pg-json-populate-record-row #(77) "{\"x\": 1}" '(("i" . "js_int_not_null"))) 0))
    ;; Array domain CHECK constraints (json.sql:480,489 + passing + NULL + jsonb)
    (format t "J478=~A~%" (q-result "SELECT ia1d FROM json_populate_record(NULL::jsrec, '{\"ia1d\": null}') q"))
    (format t "J480=~A~%" (q-result "SELECT ia1d FROM json_populate_record(NULL::jsrec, '{\"ia1d\": [1, \"2\", null, 4]}') q"))
    (format t "J481=~A~%" (q-result "SELECT ia1d FROM json_populate_record(NULL::jsrec, '{\"ia1d\": [1, \"2\", null]}') q"))
    (format t "J489=~A~%" (q-result "SELECT ia2d FROM json_populate_record(NULL::jsrec, '{\"ia2d\": [[1, \"2\"], [null, 4]]}') q"))
    (format t "J490=~A~%" (q-result "SELECT ia2d FROM json_populate_record(NULL::jsrec, '{\"ia2d\": [[1, \"2\", 3], [null, 5, 6]]}') q"))
    (format t "B480=~A~%" (q-result "SELECT ia1d FROM jsonb_populate_record(NULL::jsrec, '{\"ia1d\": [1, \"2\", null, 4]}') q"))
    (format t "B489=~A~%" (q-result "SELECT ia2d FROM jsonb_populate_record(NULL::jsrec, '{\"ia2d\": [[1, \"2\"], [null, 4]]}') q"))))
"""
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(lines["J461"], "ERR:23502")
        self.assertEqual(lines["B461"], "ERR:23502")
        self.assertEqual(lines["J462"], "ERR:23502")
        self.assertEqual(lines["J463"], "OK:12345")
        self.assertEqual(lines["SUB_MISS"], "ERR:23502")
        self.assertEqual(lines["BASE_OK"], "77")
        self.assertEqual(lines["J478"], "OK:NULL")
        self.assertEqual(lines["J480"], "ERR:23514")
        self.assertEqual(lines["J481"], "OK:{1,2,NULL}")
        self.assertEqual(lines["J489"], "ERR:23514")
        self.assertEqual(lines["J490"], "OK:{{1,2,3},{NULL,5,6}}")
        self.assertEqual(lines["B480"], "ERR:23514")
        self.assertEqual(lines["B489"], "ERR:23514")

    def test_sqlite_dialect_noop(self) -> None:
        out = _run_lisp(
            r"""
(progn
  (%pg-json-eval-domain-ast-checks "js_int_array_1d" "{1,2,3,4}")
  (format t "SQLITE_OK=T~%"))
""",
            dialect="sqlite",
        )
        self.assertIn("SQLITE_OK=T", out)


if __name__ == "__main__":
    unittest.main()
