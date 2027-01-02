#!/usr/bin/env python3
"""Wave 40 S195 tests: compile CREATE DOMAIN CHECK ASTs into asql-domain-check-fn.

Covers src/exec/ddl.lisp:
1. Composite domain CHECK constraints (e.g. j_ordered_pair: (value).x <= (value).y)
   compile into asql-domain-check-fn at CREATE DOMAIN time and raise SQLSTATE 23514
   during json_populate_record / json_populate_recordset (fixes json.sql:562,603).
2. Field values parsed from composite literal strings are coerced to their declared
   types so numeric checks (e.g. 10 <= 2) compare numerically rather than lexically.
3. Vector inputs, SQL NULL values, and NULL composite fields behave per PG semantics.
4. Transitive derived composite domains inherit base composite fields and checks.
5. Scalar/array domain CHECK constraints also compile into asql-domain-check-fn.
6. Explicit :check-fn is preserved; legacy non-AST :checks entries compile to NIL.
7. jsonb domain jb_ordered_pair compiles and enforces its check-fn identically.
8. SQLite dialect parity: CREATE DOMAIN remains unsupported outside PostgreSQL.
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


class TestWave40S195DomainCheckFn(unittest.TestCase):
    def test_composite_domain_check_fn_and_json_populate(self) -> None:
        out = _run_lisp(
            r'''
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
               (format nil "ERR:~A:~A" (asql-error-code e) (asql-error-message e))))))
    (exec-sql "CREATE TYPE j_unordered_pair AS (x int, y int)")
    (exec-sql "CREATE DOMAIN j_ordered_pair AS j_unordered_pair CHECK ((value).x <= (value).y)")
    (exec-sql "CREATE DOMAIN j_ordered_pair_sub AS j_ordered_pair CHECK ((value).x >= 0)")
    (let* ((dom (find-domain db "j_ordered_pair"))
           (cfn (asql-domain-check-fn dom))
           (res (resolve-domain-type db "j_ordered_pair_sub"))
           (sub-cfn (third res)))
      (format t "HAS_CFN=~A~%" (not (null cfn)))
      (format t "HAS_SUB_CFN=~A~%" (not (null sub-cfn)))
      ;; Direct check-fn edge cases: NULL, NULL field, vector input
      (funcall cfn +sql-null+)
      (format t "NULL_OK=T~%")
      (funcall cfn "(1,)")
      (format t "PARTIAL_NULL_OK=T~%")
      (format t "VEC_ERR=~A~%"
              (handler-case (progn (funcall cfn #(5 2)) "OK")
                (sql-runtime-error (e) (asql-error-code e))))
      (format t "SUB_NEG_ERR=~A~%"
              (handler-case (progn (funcall sub-cfn "(-1,2)") "OK")
                (sql-runtime-error (e) (asql-error-code e))))
      (format t "SUB_ORDER_ERR=~A~%"
              (handler-case (progn (funcall sub-cfn "(3,2)") "OK")
                (sql-runtime-error (e) (asql-error-code e))))
      (funcall sub-cfn "(1,2)")
      (format t "SUB_OK=T~%"))
    ;; json_populate_record / json_populate_recordset (json.sql:560-562,601,603)
    (format t "J560=~A~%" (q-result "SELECT json_populate_record(null::j_ordered_pair, '{\"x\": 0, \"y\": 1}')"))
    (format t "J561=~A~%" (q-result "SELECT json_populate_record(row(1,2)::j_ordered_pair, '{\"x\": 0}')"))
    (format t "J562=~A~%" (q-result "SELECT json_populate_record(row(1,2)::j_ordered_pair, '{\"x\": 1, \"y\": 0}')"))
    (format t "JNUM=~A~%" (q-result "SELECT json_populate_record(row(1,2)::j_ordered_pair, '{\"x\": 10, \"y\": 2}')"))
    (format t "J601=~A~%" (q-result "SELECT json_populate_recordset(null::j_ordered_pair, '[{\"x\": 0, \"y\": 1}]')"))
    (format t "J603=~A~%" (q-result "SELECT json_populate_recordset(row(1,2)::j_ordered_pair, '[{\"x\": 1, \"y\": 0}]')"))
    ;; jsonb domain jb_ordered_pair compiled check-fn
    (exec-sql "CREATE TYPE jb_unordered_pair AS (x int, y int)")
    (exec-sql "CREATE DOMAIN jb_ordered_pair AS jb_unordered_pair CHECK ((value).x <= (value).y)")
    (let ((bcfn (asql-domain-check-fn (find-domain db "jb_ordered_pair"))))
      (funcall bcfn "(0,1)")
      (format t "JB_OK=T~%")
      (format t "JB_ERR=~A~%"
              (handler-case (progn (funcall bcfn "(1,0)") "OK")
                (sql-runtime-error (e) (asql-error-code e)))))))
'''
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(lines["HAS_CFN"], "T")
        self.assertEqual(lines["HAS_SUB_CFN"], "T")
        self.assertEqual(lines["NULL_OK"], "T")
        self.assertEqual(lines["PARTIAL_NULL_OK"], "T")
        self.assertEqual(lines["VEC_ERR"], "23514")
        self.assertEqual(lines["SUB_NEG_ERR"], "23514")
        self.assertEqual(lines["SUB_ORDER_ERR"], "23514")
        self.assertEqual(lines["SUB_OK"], "T")
        self.assertEqual(lines["J560"], "OK:(0,1)")
        self.assertEqual(lines["J561"], "OK:(0,2)")
        self.assertEqual(
            lines["J562"],
            'ERR:23514:value for domain j_ordered_pair violates check constraint "j_ordered_pair_check"',
        )
        self.assertEqual(
            lines["JNUM"],
            'ERR:23514:value for domain j_ordered_pair violates check constraint "j_ordered_pair_check"',
        )
        self.assertEqual(lines["J601"], "OK:(0,1)")
        self.assertEqual(
            lines["J603"],
            'ERR:23514:value for domain j_ordered_pair violates check constraint "j_ordered_pair_check"',
        )
        self.assertEqual(lines["JB_OK"], "T")
        self.assertEqual(lines["JB_ERR"], "23514")

    def test_scalar_array_and_legacy_checks(self) -> None:
        out = _run_lisp(
            r'''
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (flet ((exec-sql (sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
    (exec-sql "CREATE DOMAIN posint AS int CHECK (VALUE > 0)")
    (exec-sql "CREATE DOMAIN js_int_array_1d AS int[] CHECK (array_length(VALUE, 1) = 3)")
    (let ((pcfn (asql-domain-check-fn (find-domain db "posint")))
          (acfn (asql-domain-check-fn (find-domain db "js_int_array_1d"))))
      (format t "POS_HAS=~A~%" (not (null pcfn)))
      (format t "ARR_HAS=~A~%" (not (null acfn)))
      (funcall pcfn 5)
      (format t "POS_OK=T~%")
      (format t "POS_ERR=~A~%"
              (handler-case (progn (funcall pcfn 0) "OK")
                (sql-runtime-error (e) (asql-error-code e))))
      (funcall acfn "{1,2,3}")
      (format t "ARR_OK=T~%")
      (format t "ARR_ERR=~A~%"
              (handler-case (progn (funcall acfn "{1,2}") "OK")
                (sql-runtime-error (e) (asql-error-code e)))))
    ;; Legacy non-AST checks metadata must leave check-fn NIL without error
    (exec-create-domain db "legacy_dom" "int" :checks '(("pos" "VALUE > 0")))
    (format t "LEGACY_NIL=~A~%" (null (asql-domain-check-fn (find-domain db "legacy_dom"))))
    ;; Explicit check-fn takes precedence over AST checks
    (let ((custom (lambda (v) (when (eql v 42) (error 'sql-runtime-error :code "23514" :message "custom")))))
      (exec-create-domain db "custom_dom" "int"
                          :checks (asql-domain-checks (find-domain db "posint"))
                          :check-fn custom)
      (format t "CUSTOM_EQ=~A~%" (eq custom (asql-domain-check-fn (find-domain db "custom_dom")))))))
'''
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(lines["POS_HAS"], "T")
        self.assertEqual(lines["ARR_HAS"], "T")
        self.assertEqual(lines["POS_OK"], "T")
        self.assertEqual(lines["POS_ERR"], "23514")
        self.assertEqual(lines["ARR_OK"], "T")
        self.assertEqual(lines["ARR_ERR"], "23514")
        self.assertEqual(lines["LEGACY_NIL"], "T")
        self.assertEqual(lines["CUSTOM_EQ"], "T")

    def test_sqlite_dialect_parity(self) -> None:
        out = _run_lisp(
            r'''
(let ((db (open-db ":memory:")))
  (handler-case
      (progn
        (exec-create-domain db "d_sqlite" "int" :checks nil)
        (format t "RES=ALLOWED~%"))
    (sql-unsupported-error ()
      (format t "RES=UNSUPPORTED~%"))))
''',
            dialect="sqlite",
        )
        self.assertIn("RES=UNSUPPORTED", out)


if __name__ == "__main__":
    unittest.main()
