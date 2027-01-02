#!/usr/bin/env python3
"""Wave 33 S129 tests: temporal Infinity casts in sql-cast-pg (src/exec/value.lisp).

Verifies:
1. 'infinity', '-infinity', '+infinity' (case-insensitive, trimmed) return
   canonical "infinity" / "-infinity" for date, timestamp, and timestamptz.
2. TIME still raises SQLSTATE 22007 for infinity literals.
3. Invalid temporal inputs and finite temporal inputs behave as before.
4. NULL inputs return SQL NULL.
5. SQLite dialect parity: sql-cast in :sqlite mode does not route through sql-cast-pg.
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


class TestWave33S129ValueInfinity(unittest.TestCase):
    def test_temporal_infinity_casts_canonical(self) -> None:
        out = _run_lisp(
            """
(dolist (spec '(("DATE" "infinity" "D_LOW")
                ("date" "Infinity" "D_CAP")
                ("DATE" "+infinity" "D_PLUS")
                ("DATE" "-infinity" "D_NEG")
                ("DATE" "  -INFINITY  " "D_WS")
                ("DATE" "2024-01-15" "D_FIN")
                ("TIMESTAMP" "infinity" "TS_LOW")
                ("timestamp" "  +Infinity " "TS_PLUS")
                ("TIMESTAMP" "-Infinity" "TS_NEG")
                ("TIMESTAMP" "2024-01-15 12:34:56" "TS_FIN")
                ("TIMESTAMPTZ" "Infinity" "TZ_POS")
                ("timestamptz" "+INFINITY" "TZ_PLUS")
                ("TIMESTAMPTZ" " -infinity\t" "TZ_NEG")
                ("TIMESTAMPTZ" "2024-01-15 12:34:56Z" "TZ_FIN")))
  (format t "~A=~A~%" (third spec) (sql-cast (second spec) (first spec))))
"""
        )
        expected = {
            "D_LOW": "infinity",
            "D_CAP": "infinity",
            "D_PLUS": "infinity",
            "D_NEG": "-infinity",
            "D_WS": "-infinity",
            "D_FIN": "2024-01-15",
            "TS_LOW": "infinity",
            "TS_PLUS": "infinity",
            "TS_NEG": "-infinity",
            "TS_FIN": "2024-01-15 12:34:56",
            "TZ_POS": "infinity",
            "TZ_PLUS": "infinity",
            "TZ_NEG": "-infinity",
            "TZ_FIN": "2024-01-15 12:34:56Z",
        }
        for key, val in expected.items():
            self.assertIn(f"{key}={val}\n", out)

    def test_time_rejects_infinity_with_22007(self) -> None:
        out = _run_lisp(
            """
(dolist (spec '(("TIME" "infinity" "T_LOW")
                ("time" "-Infinity" "T_NEG")
                ("TIME" "+infinity" "T_PLUS")
                ("DATE" "not-a-date" "D_BAD")
                ("DATE" "" "D_EMPTY")
                ("DATE" "infinity extra" "D_EXTRA")))
  (let ((code (handler-case
                  (progn (sql-cast (second spec) (first spec)) "OK")
                (sql-runtime-error (e) (asql.util:asql-error-code e)))))
    (format t "~A=~A~%" (third spec) code)))
(format t "T_FIN=~A~%" (sql-cast "12:34:56" "TIME"))
(format t "NULL_D=~A~%" (sql-null-p (sql-cast +sql-null+ "DATE")))
"""
        )
        for key in ("T_LOW", "T_NEG", "T_PLUS", "D_BAD", "D_EMPTY", "D_EXTRA"):
            self.assertIn(f"{key}=22007\n", out)
        self.assertIn("T_FIN=12:34:56\n", out)
        self.assertIn("NULL_D=T\n", out)

    def test_sqlite_dialect_unaffected(self) -> None:
        out = _run_lisp(
            """
(format t "SQLITE_INT=~A~%" (sql-cast "42" "INTEGER"))
(let ((code (handler-case
                (progn (sql-cast "infinity" "DATE") "OK")
              (sql-unsupported-error (e) (asql.util:asql-error-code e)))))
  (format t "SQLITE_DATE=~A~%" code))
""",
            dialect="sqlite",
        )
        self.assertIn("SQLITE_INT=42\n", out)
        self.assertIn("SQLITE_DATE=0A000\n", out)


if __name__ == "__main__":
    unittest.main()
