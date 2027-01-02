#!/usr/bin/env python3
"""Wave 39 S189 tests: PG pg_column_size scalar dispatch in builtins-jsonb.lisp.

Covers src/exec/builtins-jsonb.lisp:
1. pg_column_size in :postgres mode:
   - wrong arity (0 or 2 args) -> SQLSTATE 42883
   - SQL NULL -> SQL NULL
   - int4 -> 4, int8 -> 8, float -> 8, byte vector -> byte length, text -> utf8 len + 4
   - canonical JSONB structural size equality (jsonb.sql lines 1155-1158, 1170)
2. SQLite dialect parity: pg_column_size is not handled in :sqlite mode.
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


class TestWave39S189Jsonb(unittest.TestCase):
    def test_pg_column_size_scalars_and_arity(self) -> None:
        out = _run_lisp(
            """
(flet ((sz (args)
         (multiple-value-bind (v ok) (jsonb-scalar-func "pg_column_size" args)
           (if ok v :unhandled)))
       (err-code (args)
         (handler-case (progn (jsonb-scalar-func "pg_column_size" args) "OK")
           (sql-runtime-error (c) (asql-error-code c)))))
  (format t "ERR0=~A~%" (err-code nil))
  (format t "ERR2=~A~%" (err-code '("a" "b")))
  (format t "NULL=~A~%" (sql-null-p (sz (list +sql-null+))))
  (format t "INT4=~A~%" (sz '(1)))
  (format t "INT8=~A~%" (sz '(3000000000)))
  (format t "FLOAT=~A~%" (sz '(1.5d0)))
  (format t "TEXT=~A~%" (sz '("hello")))
  (format t "BYTES=~A~%" (sz (list (make-array 5 :element-type '(unsigned-byte 8) :initial-element 1)))))
""",
            dialect="pg",
        )
        expected = {
            "ERR0": "42883",
            "ERR2": "42883",
            "NULL": "T",
            "INT4": "4",
            "INT8": "8",
            "FLOAT": "8",
            "TEXT": "9",
            "BYTES": "5",
        }
        got = dict(
            line.split("=", 1) for line in out.strip().splitlines() if "=" in line
        )
        for k, v in expected.items():
            self.assertEqual(got.get(k), v, f"mismatch for {k}: got={got}")

    def test_pg_column_size_jsonb_equality(self) -> None:
        out = _run_lisp(
            """
(flet ((sz (v) (jsonb-scalar-func "pg_column_size" (list v)))
       (cat (a b) (jsonb-scalar-func "jsonb_concat" (list a b)))
       (del (a k) (jsonb-scalar-func "jsonb_delete" (list a k))))
  (format t "EQ1=~A~%" (= (sz (cat "{}" "{}")) (sz "{}")))
  (format t "EQ2=~A~%" (= (sz (cat "{\\"aa\\":1}" "{\\"b\\":2}")) (sz (cat "{\\"aa\\":1, \\"b\\":2}" "{}"))))
  (format t "EQ3=~A~%" (= (sz (cat "{\\"aa\\":1, \\"b\\":2}" "{}")) (sz (cat "{}" "{\\"aa\\":1, \\"b\\":2}"))))
  (format t "EQ4=~A~%" (= (sz (del "{\\"a\\":1 , \\"b\\":2, \\"c\\":3}" "b")) (sz (cat "{\\"a\\":1, \\"b\\":2}" "{}")))))
""",
            dialect="pg",
        )
        got = dict(
            line.split("=", 1) for line in out.strip().splitlines() if "=" in line
        )
        for k in ("EQ1", "EQ2", "EQ3", "EQ4"):
            self.assertEqual(got.get(k), "T", f"mismatch for {k}: got={got}")

    def test_sqlite_dialect_unhandled(self) -> None:
        out = _run_lisp(
            """
(multiple-value-bind (v ok) (jsonb-scalar-func "pg_column_size" '("abc"))
  (format t "OK=~A VAL=~A~%" ok v))
""",
            dialect="sqlite",
        )
        self.assertIn("OK=NIL", out)


if __name__ == "__main__":
    unittest.main()
