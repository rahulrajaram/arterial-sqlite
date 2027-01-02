#!/usr/bin/env python3
"""Wave 35 S143 tests: JSON/JSONB default domain resolution wire-up.

Covers src/exec/builtins-json.lisp:
1. %pg-json-default-resolve-type / %pg-json-effective-resolve-type resolve
   registered PG domains via resolve-domain-type right after
   resolve-composite-type-fields (both guarded with fboundp).
2. Automatic domain resolution without an explicit :resolve-type callback in:
   - %pg-json-populate-record-row / %pg-jsonb-populate-record-row
   - %pg-json-populate-recordset-rows / %pg-jsonb-populate-recordset-rows
   - %pg-json-to-record-row / %pg-jsonb-to-record-row
   - %pg-json-to-recordset-rows / %pg-jsonb-to-recordset-rows
   for js_int_not_null (23502), js_int_array_1d (23514),
   js_int_array_2d (23514), j_ordered_pair (domain over composite, 23514),
   and jsb_* jsonb equivalents.
3. Derived domain chains (base NOT NULL + derived CHECK) and pg_temp shadowing.
4. Regression: char(5)[] padding in json/jsonb record population.
5. Explicit :resolve-type override continues to work.
6. SQLite dialect parity: default resolver returns NIL outside PG mode.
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


class TestWave35S143JsonDomains(unittest.TestCase):
    def test_json_and_jsonb_domain_resolution_and_constraints(self) -> None:
        out = _run_lisp(
            """
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (exec-create-type-composite db "ordered_pair" '(("x" . "INT4") ("y" . "INT4")))
  (exec-create-domain db "js_int_not_null" "INT4" :not-null t)
  (exec-create-domain db "jsb_int_not_null" "INT4" :not-null t)
  (exec-create-domain db "js_int_array_1d" "INT4[]"
                      :check-fn (lambda (v)
                                  (unless (sql-null-p v)
                                    (when (search "{}" v)
                                      (error 'sql-runtime-error :code "23514"
                                             :message "domain js_int_array_1d violated check")))))
  (exec-create-domain db "js_int_array_2d" "INT4[][]"
                      :check-fn (lambda (v)
                                  (unless (sql-null-p v)
                                    (when (not (and (>= (length v) 4)
                                                    (string= (subseq v 0 2) "{{")))
                                      (error 'sql-runtime-error :code "23514"
                                             :message "domain js_int_array_2d violated check")))))
  (exec-create-domain db "jsb_int_array_1d" "INT4[]"
                      :check-fn (lambda (v)
                                  (unless (sql-null-p v)
                                    (when (search "{}" v)
                                      (error 'sql-runtime-error :code "23514"
                                             :message "domain jsb_int_array_1d violated check")))))
  (exec-create-domain db "j_ordered_pair" "ordered_pair"
                      :check-fn (lambda (v)
                                  (unless (sql-null-p v)
                                    (let ((parts (%pg-json-parse-composite-literal v)))
                                      (when (and (first parts) (second parts)
                                                 (> (parse-integer (first parts))
                                                    (parse-integer (second parts))))
                                        (error 'sql-runtime-error :code "23514"
                                               :message "domain j_ordered_pair violated check"))))))
  (flet ((catch-code (fn)
           (handler-case (progn (funcall fn) "OK")
             (sql-runtime-error (e) (asql-error-code e)))))
    (let ((r1 (%pg-json-populate-record-row nil "{\\"n\\":7}" '(("n" . "js_int_not_null"))))
          (r2 (%pg-jsonb-populate-record-row nil "{\\"n\\":9}" '(("n" . "jsb_int_not_null"))))
          (rs1 (%pg-json-populate-recordset-rows
                nil "[{\\"n\\":1},{\\"n\\":2}]" '(("n" . "js_int_not_null"))))
          (rs2 (%pg-jsonb-populate-recordset-rows
                nil "[{\\"n\\":3},{\\"n\\":4}]" '(("n" . "jsb_int_not_null"))))
          (tr1 (%pg-json-to-record-row "{\\"a1\\":[1,2,3]}" '(("a1" . "js_int_array_1d"))))
          (tr2 (%pg-jsonb-to-record-row "{\\"a1\\":[4,5]}" '(("a1" . "jsb_int_array_1d"))))
          (tr3 (%pg-json-to-record-row "{\\"a2\\":[[1,2],[3,4]]}" '(("a2" . "js_int_array_2d"))))
          (tr4 (%pg-json-to-recordset-rows
                "[{\\"p\\":{\\"x\\":1,\\"y\\":5}},{\\"p\\":\\"(2,3)\\"}]"
                '(("p" . "j_ordered_pair"))))
          (tr5 (%pg-jsonb-to-recordset-rows
                "[{\\"p\\":{\\"x\\":10,\\"y\\":20}}]"
                '(("p" . "j_ordered_pair"))))
          (a1str (%pg-json-populate-record-row
                  nil "{\\"a1\\":\\"{10,20}\\"}" '(("a1" . "js_int_array_1d")))))
      (format t "R1=~S~%" (aref r1 0))
      (format t "R2=~S~%" (aref r2 0))
      (format t "RS1=~S|~S~%" (aref (first rs1) 0) (aref (second rs1) 0))
      (format t "RS2=~S|~S~%" (aref (first rs2) 0) (aref (second rs2) 0))
      (format t "TR1=~S~%" (aref tr1 0))
      (format t "TR2=~S~%" (aref tr2 0))
      (format t "TR3=~S~%" (aref tr3 0))
      (format t "TR4=~S|~S~%" (aref (first tr4) 0) (aref (second tr4) 0))
      (format t "TR5=~S~%" (aref (first tr5) 0))
      (format t "A1STR=~S~%" (aref a1str 0))
      (format t "NN_JSON=~A~%"
              (catch-code (lambda ()
                            (%pg-json-populate-record-row
                             nil "{\\"n\\":null}" '(("n" . "js_int_not_null"))))))
      (format t "NN_JSONB=~A~%"
              (catch-code (lambda ()
                            (%pg-jsonb-to-record-row
                             "{\\"n\\":null}" '(("n" . "jsb_int_not_null"))))))
      (format t "CHK_1D=~A~%"
              (catch-code (lambda ()
                            (%pg-json-to-record-row
                             "{\\"a1\\":[]}" '(("a1" . "js_int_array_1d"))))))
      (format t "CHK_1D_JSONB=~A~%"
              (catch-code (lambda ()
                            (%pg-jsonb-populate-record-row
                             nil "{\\"a1\\":[]}" '(("a1" . "jsb_int_array_1d"))))))
      (format t "CHK_2D=~A~%"
              (catch-code (lambda ()
                            (%pg-json-to-record-row
                             "{\\"a2\\":[1,2]}" '(("a2" . "js_int_array_2d"))))))
      (format t "CHK_PAIR=~A~%"
              (catch-code (lambda ()
                            (%pg-json-populate-record-row
                             nil "{\\"p\\":{\\"x\\":5,\\"y\\":1}}" '(("p" . "j_ordered_pair"))))))
      (format t "CHK_PAIR_LIT=~A~%"
              (catch-code (lambda ()
                            (%pg-jsonb-to-record-row
                             "{\\"p\\":\\"(9,2)\\"}" '(("p" . "j_ordered_pair")))))))))
"""
        )
        self.assertIn("R1=7", out)
        self.assertIn("R2=9", out)
        self.assertIn("RS1=1|2", out)
        self.assertIn("RS2=3|4", out)
        self.assertIn('TR1="{1,2,3}"', out)
        self.assertIn('TR2="{4,5}"', out)
        self.assertIn('TR3="{{1,2},{3,4}}"', out)
        self.assertIn('TR4="(1,5)"|"(2,3)"', out)
        self.assertIn('TR5="(10,20)"', out)
        self.assertIn('A1STR="{10,20}"', out)
        self.assertIn("NN_JSON=23502", out)
        self.assertIn("NN_JSONB=23502", out)
        self.assertIn("CHK_1D=23514", out)
        self.assertIn("CHK_1D_JSONB=23514", out)
        self.assertIn("CHK_2D=23514", out)
        self.assertIn("CHK_PAIR=23514", out)
        self.assertIn("CHK_PAIR_LIT=23514", out)

    def test_derived_domain_shadowing_and_explicit_override(self) -> None:
        out = _run_lisp(
            """
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (exec-create-domain db "base_nn" "INT4" :not-null t)
  (exec-create-domain db "pos_nn" "base_nn"
                      :check-fn (lambda (v)
                                  (when (and (not (sql-null-p v)) (<= v 0))
                                    (error 'sql-runtime-error :code "23514"
                                           :message "must be positive"))))
  (exec-create-domain db "shad_dom" "INT4"
                      :check-fn (lambda (v)
                                  (when (and (not (sql-null-p v)) (< v 100))
                                    (error 'sql-runtime-error :code "23514"
                                           :message "public requires >= 100"))))
  (exec-create-domain db "pg_temp.shad_dom" "INT4"
                      :check-fn (lambda (v)
                                  (when (and (not (sql-null-p v)) (< v 10))
                                    (error 'sql-runtime-error :code "23514"
                                           :message "temp requires >= 10"))))
  (flet ((catch-code (fn)
           (handler-case (progn (funcall fn) "OK")
             (sql-runtime-error (e) (asql-error-code e)))))
    (format t "DERIVED_OK=~S~%"
            (aref (%pg-json-to-record-row "{\\"v\\":5}" '(("v" . "pos_nn"))) 0))
    (format t "DERIVED_NN=~A~%"
            (catch-code (lambda ()
                          (%pg-json-to-record-row "{\\"v\\":null}" '(("v" . "pos_nn"))))))
    (format t "DERIVED_CHK=~A~%"
            (catch-code (lambda ()
                          (%pg-json-to-record-row "{\\"v\\":0}" '(("v" . "pos_nn"))))))
    (format t "SHADOW_TEMP_OK=~S~%"
            (aref (%pg-json-to-record-row "{\\"v\\":20}" '(("v" . "shad_dom"))) 0))
    (format t "SHADOW_TEMP_FAIL=~A~%"
            (catch-code (lambda ()
                          (%pg-json-to-record-row "{\\"v\\":5}" '(("v" . "shad_dom"))))))
    (format t "EXPLICIT_OVERRIDE=~S~%"
            (aref (%pg-json-to-record-row
                   "{\\"v\\":-3}" '(("v" . "pos_nn"))
                   :resolve-type (lambda (ty)
                                   (when (string-equal ty "pos_nn")
                                     '(:domain "INT4" nil))))
                  0))
    (format t "CHAR5_ARR=~A~%"
            (aref (%pg-json-to-record-row "{\\"ca\\":[\\"1 2\\",3]}" '(("ca" . "char(5)[]"))) 0))))
"""
        )
        self.assertIn("DERIVED_OK=5", out)
        self.assertIn("DERIVED_NN=23502", out)
        self.assertIn("DERIVED_CHK=23514", out)
        self.assertIn("SHADOW_TEMP_OK=20", out)
        self.assertIn("SHADOW_TEMP_FAIL=23514", out)
        self.assertIn("EXPLICIT_OVERRIDE=-3", out)
        self.assertIn('CHAR5_ARR={"1 2  ","3    "}', out)

    def test_sqlite_dialect_parity(self) -> None:
        out = _run_lisp(
            """
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (format t "DEFAULT=~S~%" (%pg-json-default-resolve-type "js_int_not_null"))
  (format t "EFFECTIVE=~S~%" (%pg-json-effective-resolve-type nil)))
""",
            dialect="sqlite",
        )
        self.assertIn("DEFAULT=NIL", out)
        self.assertIn("EFFECTIVE=NIL", out)


if __name__ == "__main__":
    unittest.main()
