#!/usr/bin/env python3
"""Wave 38 S176 tests: PG 17.12 jsonb_populate_record_valid helper & scalar dispatch.

Covers src/exec/builtins-jsonb.lisp:
1. %pg-jsonb-populate-record-valid with resolved col-specs / resolve-type:
   - char(2) length check (when coerced/checked by resolver or scalar coercer)
   - int[] scalar vs array
   - int[][] ragged vs rectangular
   - domain NOT NULL and CHECK constraints
2. Edge cases: SQL NULL doc -> SQL NULL, empty object -> t, array/scalar/null -> f,
   malformed JSONB -> SQLSTATE 22P02, non-soft errors re-signaled.
3. Scalar dispatch `jsonb_populate_record_valid` in :postgres mode:
   - wrong arity -> SQLSTATE 42883
   - SQL NULL doc -> SQL NULL
   - object -> "t", non-object -> "f", invalid JSONB -> SQLSTATE 22P02
4. SQLite dialect parity: `jsonb_populate_record_valid` is not handled in :sqlite mode.
5. Non-regression on `__asql_pg_jsonb_sub_set` (NULL target with `[0]`, gap filling, nested arrays).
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
            timeout=60,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


class TestWave38S176JsonbValid(unittest.TestCase):
    def test_populate_record_valid_with_col_specs(self) -> None:
        out = _run_lisp(
            """
(flet ((resolve-dom (ty)
         (let ((u (string-upcase ty)))
           (cond
             ((string= u "JSB_I_NOT_NULL")
              (list :domain "int"
                    (lambda (v)
                      (when (sql-null-p v)
                        (error 'sql-runtime-error :code "23502"
                               :message "domain jsb_i_not_null does not allow null values")))))
             ((string= u "JSB_I_GT_1")
              (list :domain "int"
                    (lambda (v)
                      (when (and (not (sql-null-p v)) (<= v 1))
                        (error 'sql-runtime-error :code "23514"
                               :message "value for domain jsb_i_gt_1 violates check constraint")))))
             (t nil)))))
  (format t "IA_BAD=~A~%" (%pg-jsonb-populate-record-valid nil "{\\"a\\": 43.2}" '(("a" . "int[]"))))
  (format t "IA_OK=~A~%" (%pg-jsonb-populate-record-valid nil "{\\"a\\": [1, 2]}" '(("a" . "int[]"))))
  (format t "IA2_BAD=~A~%" (%pg-jsonb-populate-record-valid nil "{\\"a\\": [[1], [2, 3]]}" '(("a" . "int[][]"))))
  (format t "IA2_OK=~A~%" (%pg-jsonb-populate-record-valid nil "{\\"a\\": [[1, 0], [2, 3]]}" '(("a" . "int[][]"))))
  (format t "NN_BAD=~A~%" (%pg-jsonb-populate-record-valid nil "{\\"a\\": null}" '(("a" . "jsb_i_not_null")) :resolve-type #'resolve-dom))
  (format t "NN_OK=~A~%" (%pg-jsonb-populate-record-valid nil "{\\"a\\": 1}" '(("a" . "jsb_i_not_null")) :resolve-type #'resolve-dom))
  (format t "GT1_BAD=~A~%" (%pg-jsonb-populate-record-valid nil "{\\"a\\": 1}" '(("a" . "jsb_i_gt_1")) :resolve-type #'resolve-dom))
  (format t "GT1_OK=~A~%" (%pg-jsonb-populate-record-valid nil "{\\"a\\": 2}" '(("a" . "jsb_i_gt_1")) :resolve-type #'resolve-dom))
  (format t "CHAR2_OK=~A~%" (%pg-jsonb-populate-record-valid nil "{\\"a\\": \\"aa\\"}" '(("a" . "char(2)"))))
  (format t "NULL_DOC=~A~%" (sql-null-p (%pg-jsonb-populate-record-valid nil +sql-null+ '(("a" . "int")))))
  (format t "EMPTY_OBJ=~A~%" (%pg-jsonb-populate-record-valid nil "{}" '(("a" . "int"))))
  (format t "ARR=~A~%" (%pg-jsonb-populate-record-valid nil "[]" '(("a" . "int"))))
  (format t "SCALAR=~A~%" (%pg-jsonb-populate-record-valid nil "123" '(("a" . "int"))))
  (format t "JNULL=~A~%" (%pg-jsonb-populate-record-valid nil "null" '(("a" . "int")))))
"""
        )
        self.assertIn("IA_BAD=f", out)
        self.assertIn("IA_OK=t", out)
        self.assertIn("IA2_BAD=f", out)
        self.assertIn("IA2_OK=t", out)
        self.assertIn("NN_BAD=f", out)
        self.assertIn("NN_OK=t", out)
        self.assertIn("GT1_BAD=f", out)
        self.assertIn("GT1_OK=t", out)
        self.assertIn("CHAR2_OK=t", out)
        self.assertIn("NULL_DOC=T", out)
        self.assertIn("EMPTY_OBJ=t", out)
        self.assertIn("ARR=f", out)
        self.assertIn("SCALAR=f", out)
        self.assertIn("JNULL=f", out)

    def test_populate_record_valid_errors_and_scalar_dispatch(self) -> None:
        out = _run_lisp(
            """
(flet ((call-fn (args)
         (multiple-value-bind (res handled)
             (jsonb-scalar-func "jsonb_populate_record_valid" args)
           (unless handled (error "not handled"))
           res))
       (call-err (thunk)
         (handler-case
             (progn (funcall thunk) "NO_ERROR")
           (sql-runtime-error (e) (asql-error-code e)))))
  (format t "S_OBJ=~A~%" (call-fn (list +sql-null+ "{\\"a\\": 1}")))
  (format t "S_EMPTY=~A~%" (call-fn (list +sql-null+ "{}")))
  (format t "S_ARR=~A~%" (call-fn (list +sql-null+ "[]")))
  (format t "S_SCALAR=~A~%" (call-fn (list +sql-null+ "123")))
  (format t "S_JNULL=~A~%" (call-fn (list +sql-null+ "null")))
  (format t "S_NULL_DOC=~A~%" (sql-null-p (call-fn (list +sql-null+ +sql-null+))))
  (format t "S_ARITY1=~A~%" (call-err (lambda () (call-fn (list +sql-null+)))))
  (format t "S_ARITY3=~A~%" (call-err (lambda () (call-fn (list +sql-null+ "{}" "x")))))
  (format t "S_BAD_JSON=~A~%" (call-err (lambda () (call-fn (list +sql-null+ "{bad")))))
  (format t "H_BAD_JSON=~A~%" (call-err (lambda () (%pg-jsonb-populate-record-valid nil "{bad" '(("a" . "int"))))))
  (format t "H_RESIG=~A~%"
          (call-err (lambda ()
                      (%pg-jsonb-populate-record-valid
                       nil "{\\"a\\": 1}" '(("a" . "boom"))
                       :resolve-type (lambda (ty)
                                       (declare (ignore ty))
                                       (error 'sql-runtime-error :code "42883" :message "boom")))))))
"""
        )
        self.assertIn("S_OBJ=t", out)
        self.assertIn("S_EMPTY=t", out)
        self.assertIn("S_ARR=f", out)
        self.assertIn("S_SCALAR=f", out)
        self.assertIn("S_JNULL=f", out)
        self.assertIn("S_NULL_DOC=T", out)
        self.assertIn("S_ARITY1=42883", out)
        self.assertIn("S_ARITY3=42883", out)
        self.assertIn("S_BAD_JSON=22P02", out)
        self.assertIn("H_BAD_JSON=22P02", out)
        self.assertIn("H_RESIG=42883", out)

    def test_sqlite_dialect_parity(self) -> None:
        out = _run_lisp(
            """
(multiple-value-bind (res handled)
    (jsonb-scalar-func "jsonb_populate_record_valid" (list +sql-null+ "{}"))
  (format t "SQLITE_RES=~S HANDLED=~S~%" res handled))
""",
            dialect="sqlite",
        )
        self.assertIn("HANDLED=NIL", out)

    def test_jsonb_sub_set_non_regression(self) -> None:
        out = _run_lisp(
            """
(flet ((call-sub (doc path val)
         (jsonb-scalar-func "__asql_pg_jsonb_sub_set" (list doc path val))))
  (format t "NULL_ARR0=~A~%" (call-sub +sql-null+ "{0}" "1"))
  (format t "GAP5=~A~%" (call-sub "[0]" "{5}" "1"))
  (format t "NEG4=~A~%" (call-sub "[0, null, null, null, null, 1]" "{-4}" "1"))
  (format t "NESTED=~A~%"
          (let ((s1 (call-sub "[]" "{0,0,0}" "1")))
            (call-sub s1 "{0,0,1}" "1"))))
"""
        )
        self.assertIn("NULL_ARR0=[1]", out)
        self.assertIn("GAP5=[0, null, null, null, null, 1]", out)
        self.assertIn("NEG4=[0, null, 1, null, null, 1]", out)
        self.assertIn("NESTED=[[[1, 1]]]", out)


if __name__ == "__main__":
    unittest.main()
