#!/usr/bin/env python3
"""Wave 45 S219 tests: PG 17.12 jsonb SQLSTATE/message parity in builtins-jsonb.lisp.

Covers src/exec/builtins-jsonb.lisp:
1. %pg-jsonb-sub-set-walk negative out-of-range subscript raises SQLSTATE 22023
   (matching PG 17.12 setPathArray, jsonfuncs.c:5467) instead of 2202E, while
   preserving exact error message and in-bounds negative indexing.
2. %pg-check-numeric-bounds and %pg-jsonb-parse-num raise SQLSTATE 22003 with
   PG 17.12's exact message "value overflows numeric format" for dweight > 131071,
   dscale > 16383, and exponent >= 2^30 (fixing jsonb.sql:93).
3. SQLite dialect parity: __asql_pg_jsonb_sub_set and PG jsonb_typeof remain
   unhandled in :sqlite mode.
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


class TestWave45S219Jsonb(unittest.TestCase):
    def test_negative_oob_subscript_raises_22023(self) -> None:
        out = _run_lisp(
            """
(flet ((call-sub (doc path val)
         (jsonb-scalar-func "__asql_pg_jsonb_sub_set" (list doc path val)))
       (call-err (doc path val)
         (handler-case
             (progn
               (jsonb-scalar-func "__asql_pg_jsonb_sub_set" (list doc path val))
               "NOERR")
           (sql-runtime-error (c)
             (format nil "~A|~A" (asql-error-code c) (asql-error-message c))))))
  (format t "OOB8=~A~%" (call-err "[0, null, 1, null, null, 1]" "{-8}" "1"))
  (format t "OOB1=~A~%" (call-err "[]" "{-1}" "1"))
  (format t "OOB4=~A~%" (call-err "[1, 2, 3]" "{-4}" "1"))
  (format t "NESTED_OOB=~A~%" (call-err "{\\"a\\": [1, 2]}" "{a,-3}" "9"))
  (format t "IN_BOUNDS=~A~%" (call-sub "[10, 20, 30]" "{-1}" "99"))
  (format t "IN_FIRST=~A~%" (call-sub "[10, 20, 30]" "{-3}" "77")))
""",
            dialect="pg",
        )
        got = dict(
            line.split("=", 1) for line in out.strip().splitlines() if "=" in line
        )
        self.assertEqual(
            got.get("OOB8"),
            "22023|path element at position 1 is out of range: -8",
        )
        self.assertEqual(
            got.get("OOB1"),
            "22023|path element at position 1 is out of range: -1",
        )
        self.assertEqual(
            got.get("OOB4"),
            "22023|path element at position 1 is out of range: -4",
        )
        self.assertEqual(
            got.get("NESTED_OOB"),
            "22023|path element at position 2 is out of range: -3",
        )
        self.assertEqual(got.get("IN_BOUNDS"), "[10, 20, 99]")
        self.assertEqual(got.get("IN_FIRST"), "[77, 20, 30]")

    def test_numeric_overflow_message_matches_pg17(self) -> None:
        out = _run_lisp(
            """
(flet ((parse-err (s)
         (handler-case
             (progn (%pg-jsonb-parse s "jsonb") "NOERR")
           (sql-runtime-error (c)
             (format nil "~A|~A" (asql-error-code c) (asql-error-message c))))))
  (format t "BIG_EXP=~A~%" (parse-err "{\\"a\\":1e1000000}"))
  (format t "DWEIGHT=~A~%" (parse-err "{\\"a\\":1e131072}"))
  (format t "DSCALE=~A~%" (parse-err "{\\"a\\":1e-16384}"))
  (format t "EXP_CAP=~A~%" (parse-err "{\\"a\\":0e1073741824}"))
  (format t "OK_MAX=~A~%" (parse-err "{\\"a\\":1e131071}"))
  (format t "OK_MIN=~A~%" (parse-err "{\\"a\\":1e-16383}"))
  (format t "OK_ZERO=~A~%" (parse-err "{\\"a\\":0e1073741823}")))
""",
            dialect="pg",
        )
        got = dict(
            line.split("=", 1) for line in out.strip().splitlines() if "=" in line
        )
        for key in ("BIG_EXP", "DWEIGHT", "DSCALE", "EXP_CAP"):
            self.assertEqual(
                got.get(key),
                "22003|value overflows numeric format",
                f"mismatch for {key}: got={got}",
            )
        for key in ("OK_MAX", "OK_MIN", "OK_ZERO"):
            self.assertEqual(
                got.get(key),
                "NOERR",
                f"unexpected error for {key}: got={got}",
            )

    def test_sqlite_dialect_unhandled(self) -> None:
        out = _run_lisp(
            """
(multiple-value-bind (v ok)
    (jsonb-scalar-func "__asql_pg_jsonb_sub_set" '("[1,2]" "{-8}" "1"))
  (format t "SUB_OK=~A VAL=~A~%" ok v))
""",
            dialect="sqlite",
        )
        self.assertIn("SUB_OK=NIL", out)


if __name__ == "__main__":
    unittest.main()
