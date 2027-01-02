#!/usr/bin/env python3
"""Wave 37 S161 tests: PG 17.12 __asql_pg_jsonb_sub_set builtin helper.

Covers src/exec/builtins-jsonb.lisp:
1. Array gap filling with JSON null (`[0]` at `{5}` -> `[0, null, null, null, null, 1]`).
2. Negative in-bounds array index counts from end (`-4` on len-6 array -> index 2).
3. Negative out-of-range array index raises SQLSTATE 2202E with exact message.
4. Missing intermediate objects/arrays created automatically, while object roots
   treat numeric subscripts as object keys.
5. Scalar root or intermediate traversal raises SQLSTATE 22023.
6. SQL NULL RHS sets JSON null (`use_json_null` behavior).
7. SQL NULL target doc auto-vivifies container; SQL NULL path returns SQL NULL;
   NULL path element raises SQLSTATE 22004; empty path returns canonical doc;
   wrong arity raises SQLSTATE 42883.
8. Non-regression: `jsonb_set` and `jsonb_set_lax` keep PG 17.12 semantics.
9. SQLite dialect parity: `__asql_pg_jsonb_sub_set` is not handled in :sqlite mode.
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


class TestWave37S161JsonbSubSet(unittest.TestCase):
    def test_array_gaps_and_negative_indices(self) -> None:
        out = _run_lisp(
            """
(flet ((call-sub (doc path val)
         (multiple-value-bind (res handled)
             (jsonb-scalar-func "__asql_pg_jsonb_sub_set" (list doc path val))
           (unless handled (error "not handled"))
           res))
       (call-err (doc path val)
         (handler-case
             (progn
               (jsonb-scalar-func "__asql_pg_jsonb_sub_set" (list doc path val))
               "NO_ERROR")
           (sql-runtime-error (e)
             (format nil "~A|~A" (asql-error-code e) (asql-error-message e))))))
  (format t "GAP1=~A~%" (call-sub "[0]" "{5}" "1"))
  (format t "GAP2=~A~%" (call-sub "[]" "{5}" "1"))
  (format t "APPEND=~A~%" (call-sub "[0]" "{1}" "2"))
  (format t "NEG_IN=~A~%" (call-sub "[0, null, null, null, null, 1]" "{-4}" "1"))
  (format t "NEG_LAST=~A~%" (call-sub "[10, 20, 30]" "{-1}" "99"))
  (format t "NEG_FIRST=~A~%" (call-sub "[10, 20, 30]" "{-3}" "77"))
  (format t "ERR_OOB8=~A~%" (call-err "[0, null, 1, null, null, 1]" "{-8}" "1"))
  (format t "ERR_OOB1=~A~%" (call-err "[]" "{-1}" "1")))
"""
        )
        self.assertIn("GAP1=[0, null, null, null, null, 1]", out)
        self.assertIn("GAP2=[null, null, null, null, null, 1]", out)
        self.assertIn("APPEND=[0, 2]", out)
        self.assertIn("NEG_IN=[0, null, 1, null, null, 1]", out)
        self.assertIn("NEG_LAST=[10, 20, 99]", out)
        self.assertIn("NEG_FIRST=[77, 20, 30]", out)
        self.assertIn(
            "ERR_OOB8=2202E|path element at position 1 is out of range: -8", out
        )
        self.assertIn(
            "ERR_OOB1=2202E|path element at position 1 is out of range: -1", out
        )

    def test_intermediate_creation_and_object_vs_array_root(self) -> None:
        out = _run_lisp(
            """
(flet ((call-sub (doc path val)
         (jsonb-scalar-func "__asql_pg_jsonb_sub_set" (list doc path val))))
  (format t "DEEP1=~A~%" (call-sub "{}" "{a,0,b,0,c}" "1"))
  (format t "DEEP2=~A~%" (call-sub "{}" "{a,2,b,2,c,2}" "1"))
  (format t "OBJ_NUM=~A~%" (call-sub "{}" "{0,a}" "1"))
  (format t "ARR_OBJ=~A~%"
          (let ((step1 (call-sub "[]" "{0,a}" "1")))
            (call-sub step1 "{2,b}" "2")))
  (format t "KEEP_EXIST=~A~%" (call-sub "{\\"b\\": 1}" "{a,0}" "2"))
  (format t "OBJ_NUM_EXIST=~A~%" (call-sub "{\\"a\\": {\\"b\\": [1, 2]}}" "{a,2,1}" "9"))
  (format t "CASE_INSENS=~A~%"
          (jsonb-scalar-func "__ASQL_PG_JSONB_SUB_SET" '("[0]" "{2}" "3"))))
"""
        )
        self.assertIn('DEEP1={"a": [{"b": [{"c": 1}]}]}', out)
        self.assertIn(
            'DEEP2={"a": [null, null, {"b": [null, null, {"c": [null, null, 1]}]}]}',
            out,
        )
        self.assertIn('OBJ_NUM={"0": {"a": 1}}', out)
        self.assertIn('ARR_OBJ=[{"a": 1}, null, {"b": 2}]', out)
        self.assertIn('KEEP_EXIST={"a": [2], "b": 1}', out)
        self.assertIn('OBJ_NUM_EXIST={"a": {"2": [null, 9], "b": [1, 2]}}', out)
        self.assertIn("CASE_INSENS=[0, null, 3]", out)

    def test_scalar_traversal_and_null_and_error_cases(self) -> None:
        out = _run_lisp(
            """
(flet ((call-sub (doc path val)
         (jsonb-scalar-func "__asql_pg_jsonb_sub_set" (list doc path val)))
       (call-err (args)
         (handler-case
             (progn
               (jsonb-scalar-func "__asql_pg_jsonb_sub_set" args)
               "NO_ERROR")
           (sql-runtime-error (e)
             (format nil "~A|~A" (asql-error-code e) (asql-error-message e))))))
  (format t "SCALAR_KEY=~A~%" (call-err '("{\\"a\\": 1}" "{a,b}" "1")))
  (format t "SCALAR_IDX=~A~%" (call-err '("{\\"a\\": 1}" "{a,0}" "1")))
  (format t "SCALAR_JNULL=~A~%" (call-err '("{\\"a\\": null}" "{a,b}" "1")))
  (format t "SCALAR_ROOT_NULL=~A~%" (call-err '("null" "{0}" "1")))
  (format t "SCALAR_ROOT_NUM=~A~%" (call-err '("42" "{a}" "1")))
  (format t "NULL_RHS_OBJ=~A~%" (call-sub "{\\"a\\": 1}" "{another_key}" +sql-null+))
  (format t "NULL_RHS_ARR=~A~%" (call-sub "[0]" "{2}" +sql-null+))
  (format t "NULL_DOC_OBJ=~A~%" (call-sub +sql-null+ "{a}" "1"))
  (format t "NULL_DOC_ARR=~A~%" (call-sub +sql-null+ "{0}" "1"))
  (format t "NULL_PATH_IS_NULL=~A~%" (sql-null-p (call-sub "{}" +sql-null+ "1")))
  (format t "EMPTY_PATH=~A~%" (call-sub "{\\"b\\":2,\\"a\\":1}" "{}" "99"))
  (format t "ERR_NULL_ELEM1=~A~%" (call-err '("{}" "{NULL}" "1")))
  (format t "ERR_NULL_ELEM2=~A~%" (call-err '("{}" "{a,NULL}" "1")))
  (format t "ERR_ARITY2=~A~%" (call-err '("{}" "{a}")))
  (format t "ERR_ARITY4=~A~%" (call-err '("{}" "{a}" "1" "true"))))
"""
        )
        self.assertIn("SCALAR_KEY=22023|cannot set path in scalar", out)
        self.assertIn("SCALAR_IDX=22023|cannot set path in scalar", out)
        self.assertIn("SCALAR_JNULL=22023|cannot set path in scalar", out)
        self.assertIn("SCALAR_ROOT_NULL=22023|cannot set path in scalar", out)
        self.assertIn("SCALAR_ROOT_NUM=22023|cannot set path in scalar", out)
        self.assertIn('NULL_RHS_OBJ={"a": 1, "another_key": null}', out)
        self.assertIn("NULL_RHS_ARR=[0, null, null]", out)
        self.assertIn('NULL_DOC_OBJ={"a": 1}', out)
        self.assertIn("NULL_DOC_ARR=[1]", out)
        self.assertIn("NULL_PATH_IS_NULL=T", out)
        self.assertIn('EMPTY_PATH={"a": 1, "b": 2}', out)
        self.assertIn("ERR_NULL_ELEM1=22004|path element at position 1 is null", out)
        self.assertIn("ERR_NULL_ELEM2=22004|path element at position 2 is null", out)
        self.assertIn("ERR_ARITY2=42883|", out)
        self.assertIn("ERR_ARITY4=42883|", out)

    def test_jsonb_set_and_set_lax_unchanged(self) -> None:
        out = _run_lisp(
            """
(format t "SET_GAP=~A~%" (jsonb-scalar-func "jsonb_set" '("[0]" "{5}" "1")))
(format t "SET_NEG=~A~%" (jsonb-scalar-func "jsonb_set" '("[0, 1]" "{-5}" "9")))
(format t "SET_NO_INTER=~A~%" (jsonb-scalar-func "jsonb_set" '("{}" "{a,b}" "1")))
(format t "LAX_NULL=~A~%" (jsonb-scalar-func "jsonb_set_lax" (list "{\\"a\\": 1}" "{a}" +sql-null+)))
(format t "LAX_GAP=~A~%" (jsonb-scalar-func "jsonb_set_lax" '("[0]" "{5}" "1")))
"""
        )
        self.assertIn("SET_GAP=[0, 1]", out)
        self.assertIn("SET_NEG=[9, 0, 1]", out)
        self.assertIn("SET_NO_INTER={}", out)
        self.assertIn('LAX_NULL={"a": null}', out)
        self.assertIn("LAX_GAP=[0, 1]", out)

    def test_sqlite_dialect_parity(self) -> None:
        out = _run_lisp(
            """
(multiple-value-bind (res handled)
    (jsonb-scalar-func "__asql_pg_jsonb_sub_set" '("{}" "{a}" "1"))
  (format t "SQLITE_RES=~A HANDLED=~A~%" res handled))
""",
            dialect="sqlite",
        )
        self.assertIn("SQLITE_RES=NIL HANDLED=NIL", out)


if __name__ == "__main__":
    unittest.main()
