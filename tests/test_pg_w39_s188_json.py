#!/usr/bin/env python3
"""Wave 39 S188 tests: PG char(N) overflow, right-padding, and _bpchar array handling
in JSON/JSONB record population.

Covers src/exec/builtins-json.lisp:
1. char(N) length overflow raises SQLSTATE 22001 ("value too long for type character(N)")
   in json_populate_record, jsonb_populate_record, json_to_record, jsonb_to_record,
   and %pg-jsonb-populate-record-valid returns "f" via soft-error handling.
2. Trailing spaces past N are trimmed/accepted; shorter strings are right-padded.
3. char(N)[] array elements are right-padded in json_to_record / jsonb_to_record
   (including nested arrays and PG array string literals) and overflow raises 22001.
4. _bpchar maps to unbounded "bpchar" (not "char" with default length 1), matching
   bpchar[] semantics in PostgreSQL.
5. SQLite dialect parity: %pg-json-strip-array-suffix works and AST domain checks no-op.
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


class TestWave39S188JsonCharPad(unittest.TestCase):
    def test_char_overflow_padding_and_bpchar_arrays(self) -> None:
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
               (format nil "ERR:~A:~A" (asql-error-code e) (asql-error-message e))))))
    (exec-sql "CREATE TYPE jsb_char2 AS (a char(2))")
    (exec-sql "CREATE TYPE jsb_char_def AS (a char)")
    (exec-sql "CREATE TYPE jsb_char2_arr AS (a char(2)[])")
    ;; Scalar char(N) overflow / exact / pad / trailing spaces
    (format t "B_OVER=~A~%" (q-result "SELECT a FROM jsonb_populate_record(NULL::jsb_char2, '{\"a\": \"aaa\"}') q"))
    (format t "J_OVER=~A~%" (q-result "SELECT a FROM json_populate_record(NULL::jsb_char2, '{\"a\": \"aaa\"}') q"))
    (format t "B_EXACT=~A~%" (q-result "SELECT a FROM jsonb_populate_record(NULL::jsb_char2, '{\"a\": \"aa\"}') q"))
    (format t "B_PAD=~A~%" (q-result "SELECT a FROM jsonb_populate_record(NULL::jsb_char2, '{\"a\": \"a\"}') q"))
    (format t "B_TRSP=~A~%" (q-result "SELECT a FROM jsonb_populate_record(NULL::jsb_char2, '{\"a\": \"a   \"}') q"))
    (format t "B_DEF_OVER=~A~%" (q-result "SELECT a FROM jsonb_populate_record(NULL::jsb_char_def, '{\"a\": \"ab\"}') q"))
    ;; Direct soft-error helper check for jsonb_populate_record_valid
    (format t "VALID_OVER=~A~%" (%pg-jsonb-populate-record-valid nil "{\"a\": \"aaa\"}" '(("a" . "char(2)"))))
    (format t "VALID_OK=~A~%" (%pg-jsonb-populate-record-valid nil "{\"a\": \"aa\"}" '(("a" . "char(2)"))))
    (format t "VALID_PAD=~A~%" (%pg-jsonb-populate-record-valid nil "{\"a\": \"a\"}" '(("a" . "char(2)"))))
    ;; char(N)[] right-padding and overflow in json_to_record / jsonb_to_record
    (format t "J_CA5=~A~%" (q-result "SELECT ca FROM json_to_record('{\"ca\": [\"1 2\", 3]}'::json) AS t(ca char(5)[])"))
    (format t "B_CA5=~A~%" (q-result "SELECT ca FROM jsonb_to_record('{\"ca\": [\"1 2\", 3]}'::jsonb) AS t(ca char(5)[])"))
    (format t "B_CA2_OVER=~A~%" (q-result "SELECT ca FROM jsonb_to_record('{\"ca\": [\"123\", \"a\"]}'::jsonb) AS t(ca char(2)[])"))
    (format t "B_CA2_STR=~A~%" (q-result "SELECT a FROM jsonb_populate_record(NULL::jsb_char2_arr, '{\"a\": \"{a,b}\"}') q"))
    (format t "B_CA2_STROVER=~A~%" (q-result "SELECT a FROM jsonb_populate_record(NULL::jsb_char2_arr, '{\"a\": \"{abc}\"}') q"))
    (format t "B_CA4_2D=~A~%" (q-result "SELECT a FROM jsonb_to_record('{\"a\": [[\"1\", \"23\"]]}'::jsonb) AS t(a char(4)[][])"))
    ;; _bpchar must be unbounded bpchar[], matching bpchar[]
    (format t "B_BPCHAR=~A~%" (q-result "SELECT a FROM jsonb_to_record('{\"a\": [\"1\", \"23\"]}'::jsonb) AS t(a bpchar[])"))
    (format t "B_UBPCHAR=~A~%" (q-result "SELECT a FROM jsonb_to_record('{\"a\": [\"1\", \"23\"]}'::jsonb) AS t(a _bpchar)"))))
"""
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(lines["B_OVER"], "ERR:22001:value too long for type character(2)")
        self.assertEqual(lines["J_OVER"], "ERR:22001:value too long for type character(2)")
        self.assertEqual(lines["B_EXACT"], "OK:aa")
        self.assertEqual(lines["B_PAD"], "OK:a ")
        self.assertEqual(lines["B_TRSP"], "OK:a ")
        self.assertEqual(lines["B_DEF_OVER"], "ERR:22001:value too long for type character(1)")
        self.assertEqual(lines["VALID_OVER"], "f")
        self.assertEqual(lines["VALID_OK"], "t")
        self.assertEqual(lines["VALID_PAD"], "t")
        self.assertEqual(lines["J_CA5"], 'OK:{"1 2  ","3    "}')
        self.assertEqual(lines["B_CA5"], 'OK:{"1 2  ","3    "}')
        self.assertEqual(lines["B_CA2_OVER"], "ERR:22001:value too long for type character(2)")
        self.assertEqual(lines["B_CA2_STR"], 'OK:{"a ","b "}')
        self.assertEqual(lines["B_CA2_STROVER"], "ERR:22001:value too long for type character(2)")
        self.assertEqual(lines["B_CA4_2D"], 'OK:{{"1   ","23  "}}')
        self.assertEqual(lines["B_BPCHAR"], "OK:{1,23}")
        self.assertEqual(lines["B_UBPCHAR"], "OK:{1,23}")

    def test_sqlite_dialect_parity(self) -> None:
        out = _run_lisp(
            r"""
(multiple-value-bind (elem arr-p) (%pg-json-strip-array-suffix "_bpchar")
  (%pg-json-eval-domain-ast-checks "js_int_array_1d" "{1,2,3,4}")
  (format t "ELEM=~A ARR=~A~%" elem arr-p))
""",
            dialect="sqlite",
        )
        self.assertIn("ELEM=bpchar ARR=T", out)


if __name__ == "__main__":
    unittest.main()
