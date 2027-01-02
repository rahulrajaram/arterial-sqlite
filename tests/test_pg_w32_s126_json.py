#!/usr/bin/env python3
"""Wave 32 S126 tests: JSON/JSONB temporal Infinity canonicalization & populate_record.

Covers src/exec/builtins-json.lisp:
1. %pg-json-canonical-temporal-infinity: normalizes infinity/+infinity/-infinity
   (case-insensitive, trimmed) and returns NIL for non-infinity values.
2. %pg-to-json-typed: emits canonical "infinity" / "-infinity" for DATE,
   TIMESTAMP, TIMESTAMP WITHOUT TIME ZONE, TIMESTAMPTZ, TIMESTAMP WITH TIME ZONE,
   while preserving finite date/timestamp formatting.
3. %pg-json-populate-record-row / %pg-jsonb-populate-record-row /
   %pg-json-to-record-row: accepts and canonicalizes Infinity/-Infinity/+infinity
   for DATE/TIMESTAMP/TIMESTAMPTZ, while TIME/TIMETZ still raise SQLSTATE 22007.
4. %pg-json-array->json-text: canonicalizes temporal infinity inside arrays.
5. Regression: %pg-json-to-record-row pads char(5)[] elements accurately.
6. SQLite dialect parity: non-PG mode remains unaffected.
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


class TestWave32S126JsonInfinity(unittest.TestCase):
    def test_to_json_typed_temporal_infinity(self) -> None:
        out = _run_lisp(
            """
(dolist (spec '(("date" "Infinity" "D_POS")
                ("date" "-Infinity" "D_NEG")
                ("date" "+infinity" "D_PLUS")
                ("date" "  INFINITY  " "D_WS")
                ("date" "2024-01-15" "D_FIN")
                ("timestamp" "Infinity" "TS_POS")
                ("timestamp" "-Infinity" "TS_NEG")
                ("timestamp without time zone" "+Infinity" "TS_WO")
                ("timestamp" "2024-01-15 12:34:56" "TS_FIN")
                ("timestamptz" "Infinity" "TZ_POS")
                ("timestamptz" "-Infinity" "TZ_NEG")
                ("timestamp with time zone" "  -infinity " "TZ_W")))
  (format t "~A=~A~%" (third spec) (%pg-to-json-typed (second spec) (first spec))))
"""
        )
        self.assertIn('D_POS="infinity"', out)
        self.assertIn('D_NEG="-infinity"', out)
        self.assertIn('D_PLUS="infinity"', out)
        self.assertIn('D_WS="infinity"', out)
        self.assertIn('D_FIN="2024-01-15"', out)
        self.assertIn('TS_POS="infinity"', out)
        self.assertIn('TS_NEG="-infinity"', out)
        self.assertIn('TS_WO="infinity"', out)
        self.assertIn('TS_FIN="2024-01-15T12:34:56"', out)
        self.assertIn('TZ_POS="infinity"', out)
        self.assertIn('TZ_NEG="-infinity"', out)
        self.assertIn('TZ_W="-infinity"', out)

    def test_populate_record_temporal_infinity_and_time_reject(self) -> None:
        out = _run_lisp(
            """
(let* ((cols '(("d" . "date") ("ts" . "timestamp") ("tz" . "timestamptz")))
       (doc "{\\"d\\":\\"Infinity\\",\\"ts\\":\\"-Infinity\\",\\"tz\\":\\"+infinity\\"}")
       (rj (%pg-json-populate-record-row nil doc cols))
       (rjb (%pg-jsonb-populate-record-row nil doc cols))
       (tr (%pg-json-to-record-row doc cols))
       (time-err (handler-case
                     (progn
                       (%pg-json-populate-record-row nil "{\\"t\\":\\"Infinity\\"}" '(("t" . "time")))
                       "NONE")
                   (sql-runtime-error (e) (asql.util:asql-error-code e))))
       (timetz-err (handler-case
                       (progn
                         (%pg-json-populate-record-row nil "{\\"t\\":\\"-Infinity\\"}" '(("t" . "timetz")))
                         "NONE")
                     (sql-runtime-error (e) (asql.util:asql-error-code e))
                     (sql-unsupported-error (e) (asql.util:asql-error-code e)))))
  (format t "RJ=~A|~A|~A~%" (aref rj 0) (aref rj 1) (aref rj 2))
  (format t "RJB=~A|~A|~A~%" (aref rjb 0) (aref rjb 1) (aref rjb 2))
  (format t "TR=~A|~A|~A~%" (aref tr 0) (aref tr 1) (aref tr 2))
  (format t "TIME_ERR=~A~%" time-err)
  (format t "TIMETZ_ERR=~A~%" timetz-err))
"""
        )
        self.assertIn("RJ=infinity|-infinity|infinity", out)
        self.assertIn("RJB=infinity|-infinity|infinity", out)
        self.assertIn("TR=infinity|-infinity|infinity", out)
        self.assertIn("TIME_ERR=22007", out)
        self.assertIn("TIMETZ_ERR=0A000", out)

    def test_array_to_json_temporal_infinity(self) -> None:
        out = _run_lisp(
            """
(format t "DA=~A~%" (%pg-json-array->json-text "{Infinity,-Infinity,2024-01-01}" "date"))
(format t "TSA=~A~%" (%pg-json-array->json-text "{+infinity,-INFINITY}" "timestamp"))
(format t "TZA=~A~%" (%pg-json-array->json-text "{Infinity}" "timestamptz"))
"""
        )
        self.assertIn('DA=["infinity","-infinity","2024-01-01"]', out)
        self.assertIn('TSA=["infinity","-infinity"]', out)
        self.assertIn('TZA=["infinity"]', out)

    def test_char_array_padding_in_json_to_record(self) -> None:
        out = _run_lisp(
            """
(let ((r (%pg-json-to-record-row "{\\"ca\\":[\\"1 2\\",3]}" '(("ca" . "char(5)[]")))))
  (format t "CA=~A~%" (aref r 0)))
"""
        )
        self.assertIn('CA={"1 2  ","3    "}', out)

    def test_sqlite_dialect_parity(self) -> None:
        out = _run_lisp(
            """
(format t "CANON=~S~%" (%pg-json-canonical-temporal-infinity "Infinity"))
(format t "FIN=~S~%" (%pg-json-canonical-temporal-infinity "2024-01-01"))
(format t "NO_RESOLVE=~S~%" (%pg-json-default-resolve-type "anything"))
""",
            dialect="sqlite",
        )
        self.assertIn('CANON="infinity"', out)
        self.assertIn("FIN=NIL", out)
        self.assertIn("NO_RESOLVE=NIL", out)


if __name__ == "__main__":
    unittest.main()
