#!/usr/bin/env python3
"""Wave 46 S226 tests: PG 17.12 numeric/cbrt parity in builtins-extra.lisp.

Covers src/exec/builtins-extra.lisp:
1. %extra-pg-valid-numeric-p raises SQLSTATE 22003 with PG 17.12's exact
   message "value overflows numeric format" (matching S219's fix in
   builtins-jsonb.lisp) for exponent >= 2^30, dweight > 131071, and
   dscale > 16383, while accepting boundary values.
2. %extra-pg-cbrt computes cube roots via decode-float/scale-float + Newton
   refinement so FLOAT8_TBL values (including 1.2345678901234e+200 and
   1.2345678901234e-200 from float8.sql:177), subnormals, extremes, exact cubes,
   signed zero, and special floats match PostgreSQL 17.12.
3. SQLite dialect parity: cbrt and pg_input_is_valid remain unhandled in
   :sqlite mode.
"""

from __future__ import annotations

import math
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


class TestWave46S226Builtins(unittest.TestCase):
    def test_valid_numeric_overflow_message_matches_pg17(self) -> None:
        out = _run_lisp(
            """
(flet ((check-num (s)
         (handler-case
             (progn (%extra-pg-valid-numeric-p s) "NOERR")
           (sql-runtime-error (c)
             (format nil "~A|~A" (asql-error-code c) (asql-error-message c))))))
  (format t "EXP_CAP=~A~%" (check-num "0e1073741824"))
  (format t "NEG_EXP_CAP=~A~%" (check-num "1e-1073741824"))
  (format t "BIG_EXP=~A~%" (check-num "1e1000000000000"))
  (format t "DWEIGHT=~A~%" (check-num "1e131072"))
  (format t "DSCALE=~A~%" (check-num "1e-16384"))
  (format t "OK_MAX=~A~%" (check-num "1e131071"))
  (format t "OK_MIN=~A~%" (check-num "1e-16383"))
  (format t "OK_ZERO=~A~%" (check-num "0e1073741823"))
  (format t "IS_VALID_OVF=~A~%" (multiple-value-bind (v ok) (extra-scalar-func "pg_input_is_valid" '("0e1073741824" "numeric")) (declare (ignore ok)) v))
  (format t "IS_VALID_OK=~A~%" (multiple-value-bind (v ok) (extra-scalar-func "pg_input_is_valid" '("1e131071" "numeric")) (declare (ignore ok)) v)))
""",
            dialect="pg",
        )
        got = dict(
            line.split("=", 1) for line in out.strip().splitlines() if "=" in line
        )
        for key in ("EXP_CAP", "NEG_EXP_CAP", "BIG_EXP", "DWEIGHT", "DSCALE"):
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
        self.assertEqual(got.get("IS_VALID_OVF"), "f")
        self.assertEqual(got.get("IS_VALID_OK"), "t")

    def test_cbrt_float8_tbl_and_extremes(self) -> None:
        out = _run_lisp(
            """
(flet ((fmt-cbrt (v)
         (let ((r (%extra-pg-cbrt (list v))))
           (if (numberp r)
               (let ((f (float r 1.0d0)))
                 (format nil "~A" f))
               (format nil "~A" r)))))
  (format t "Z0=~A~%" (fmt-cbrt 0.0d0))
  (format t "NZ0=~A~%" (fmt-cbrt -0.0d0))
  (format t "P1004=~A~%" (fmt-cbrt 1004.3d0))
  (format t "M34=~A~%" (fmt-cbrt -34.84d0))
  (format t "POS200=~A~%" (fmt-cbrt 1.2345678901234d+200))
  (format t "NEG200=~A~%" (fmt-cbrt 1.2345678901234d-200))
  (format t "E_NEG300=~A~%" (fmt-cbrt 1.0d-300))
  (format t "E_POS300=~A~%" (fmt-cbrt 1.0d+300))
  (format t "SUBNORM=~A~%" (fmt-cbrt 5.0d-324))
  (format t "MAXDBL=~A~%" (fmt-cbrt 1.7976931348623157d+308))
  (format t "CUBE_NEG27=~A~%" (fmt-cbrt -27))
  (format t "CUBE_8=~A~%" (fmt-cbrt 8))
  (format t "NAN=~A~%" (fmt-cbrt "NaN"))
  (format t "INF=~A~%" (fmt-cbrt "Infinity"))
  (format t "NINF=~A~%" (fmt-cbrt "-Infinity"))
  (format t "NULL=~A~%" (sql-null-p (%extra-pg-cbrt (list +sql-null+)))))
""",
            dialect="pg",
        )
        got = dict(
            line.split("=", 1) for line in out.strip().splitlines() if "=" in line
        )
        def parse_cl_float(s: str) -> float:
            return float(s.replace("d", "e").replace("D", "e"))

        self.assertEqual(f"{parse_cl_float(got['Z0']):.15g}", "0")
        self.assertTrue(math.copysign(1.0, parse_cl_float(got["NZ0"])) < 0)
        expected_15g = {
            "P1004": 1004.3,
            "M34": -34.84,
            "POS200": 1.2345678901234e+200,
            "NEG200": 1.2345678901234e-200,
            "E_NEG300": 1e-300,
            "E_POS300": 1e+300,
            "SUBNORM": 5e-324,
            "MAXDBL": 1.7976931348623157e+308,
            "CUBE_NEG27": -27.0,
            "CUBE_8": 8.0,
        }
        for key, val in expected_15g.items():
            actual = parse_cl_float(got[key])
            ref = math.cbrt(val)
            self.assertEqual(
                f"{actual:.15g}",
                f"{ref:.15g}",
                f"mismatch for {key}: actual={actual!r} ref={ref!r}",
            )
        self.assertEqual(got.get("NAN"), "NaN")
        self.assertEqual(got.get("INF"), "Infinity")
        self.assertEqual(got.get("NINF"), "-Infinity")
        self.assertEqual(got.get("NULL"), "T")

    def test_sqlite_dialect_unhandled(self) -> None:
        out = _run_lisp(
            """
(multiple-value-bind (v1 ok1) (extra-scalar-func "cbrt" '(27))
  (multiple-value-bind (v2 ok2) (extra-scalar-func "pg_input_is_valid" '("1" "numeric"))
    (multiple-value-bind (v3 ok3) (extra-scalar-func "concat" '("a" "b"))
      (format t "CBRT_OK=~A VAL=~A~%" ok1 v1)
      (format t "VALID_OK=~A VAL=~A~%" ok2 v2)
      (format t "CONCAT_OK=~A VAL=~A~%" ok3 v3))))
""",
            dialect="sqlite",
        )
        got = dict(
            line.split("=", 1) for line in out.strip().splitlines() if "=" in line
        )
        self.assertTrue(got.get("CBRT_OK", "").startswith("NIL"))
        self.assertTrue(got.get("VALID_OK", "").startswith("NIL"))
        self.assertTrue(got.get("CONCAT_OK", "").startswith("T "))
        self.assertTrue(got.get("CONCAT_OK", "").endswith("VAL=ab"))


if __name__ == "__main__":
    unittest.main()
