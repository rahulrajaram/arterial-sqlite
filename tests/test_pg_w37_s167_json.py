#!/usr/bin/env python3
"""Wave 37 S167 tests: composite string literal normalization in JSON/JSONB record population.

Covers src/exec/builtins-json.lisp:
1. %pg-json-populate-composite-string parses PG composite string literals
   (direct field, JSON array element, PG array string element), coerces each
   field against the composite type's column specs (e.g. MM.DD.YYYY -> ISO
   timestamp), and re-renders via %pg-json-format-composite-row.
   Fixes json.sql:539,544,545 and jsonb.sql:668,673,674.
2. Preserves SQL NULL vs quoted empty string inside composite literals and
   signals SQLSTATE 22P02 on wrong-arity or malformed composite literals.
3. Confirms %pg-json-to-record-row / %pg-jsonb-to-record-row already pad
   char(5)[] when given the declared type string. (SQL-level json.sql:770 /
   jsonb.sql:776 remain blocked on src/sql/parser.lisp dropping char(5) ->
   TEXT[] in %parse-pg-tvf-alias-and-cols / parse-type-name.)
4. SQLite dialect parity: default resolver stays NIL outside PG mode.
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


class TestWave37S167JsonCompositeTsChar(unittest.TestCase):
    def test_composite_string_timestamp_normalization_sql(self) -> None:
        out = _run_lisp(
            r"""
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (flet ((exec-sql (sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil))
         (q1 (sql)
           (multiple-value-bind (cols rows) (exec-select (asql.sql:parse-sql sql) db nil nil)
             (declare (ignore cols))
             (aref (first rows) 0))))
    (exec-sql "CREATE TYPE jpop AS (a text, b int, c timestamp)")
    (exec-sql "CREATE TYPE jbpop AS (a text, b int, c timestamp)")
    (exec-sql "CREATE TYPE jsrec AS (rec jpop, reca jpop[])")
    (exec-sql "CREATE TYPE jsbrec AS (rec jbpop, reca jbpop[])")
    (format t "J539=~A~%" (q1 "SELECT rec FROM json_populate_record(NULL::jsrec, '{\"rec\": \"(abc,42,01.02.2003)\"}') q"))
    (format t "J544=~A~%" (q1 "SELECT reca FROM json_populate_record(NULL::jsrec, '{\"reca\": [\"(abc,42,01.02.2003)\"]}') q"))
    (format t "J545=~A~%" (q1 "SELECT reca FROM json_populate_record(NULL::jsrec, '{\"reca\": \"{\\\"(abc,42,01.02.2003)\\\"}\"}') q"))
    (format t "B668=~A~%" (q1 "SELECT rec FROM jsonb_populate_record(NULL::jsbrec, '{\"rec\": \"(abc,42,01.02.2003)\"}') q"))
    (format t "B673=~A~%" (q1 "SELECT reca FROM jsonb_populate_record(NULL::jsbrec, '{\"reca\": [\"(abc,42,01.02.2003)\"]}') q"))
    (format t "B674=~A~%" (q1 "SELECT reca FROM jsonb_populate_record(NULL::jsbrec, '{\"reca\": \"{\\\"(abc,42,01.02.2003)\\\"}\"}') q"))))
"""
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        expected_rec = '(abc,42,"2003-01-02 00:00:00")'
        expected_reca = '{"(abc,42,\\"2003-01-02 00:00:00\\")"}'
        self.assertEqual(lines["J539"], expected_rec)
        self.assertEqual(lines["J544"], expected_reca)
        self.assertEqual(lines["J545"], expected_reca)
        self.assertEqual(lines["B668"], expected_rec)
        self.assertEqual(lines["B673"], expected_reca)
        self.assertEqual(lines["B674"], expected_reca)

    def test_composite_string_edge_cases(self) -> None:
        out = _run_lisp(
            r"""
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (exec-create-type-composite db "jbpop" '(("a" . "TEXT") ("b" . "INT4") ("c" . "TIMESTAMP")))
  (exec-create-type-composite db "jdoc_rec" '(("k" . "TEXT") ("j" . "JSON") ("jb" . "JSONB")))
  (flet ((catch-code (fn)
           (handler-case (progn (funcall fn) "OK")
             (sql-runtime-error (e) (asql-error-code e)))))
    (format t "NULL_FLD=~A~%"
            (aref (%pg-jsonb-populate-record-row nil "{\"r\":\"(abc,,01.02.2003)\"}" '(("r" . "jbpop"))) 0))
    (format t "EMPTY_STR=~A~%"
            (aref (%pg-jsonb-populate-record-row nil "{\"r\":\"(\\\"\\\",42,01.02.2003)\"}" '(("r" . "jbpop"))) 0))
    (format t "JSON_FLD=~A~%"
            (aref (%pg-jsonb-populate-record-row
                   nil
                   "{\"r\":\"(x,\\\"{\\\"\\\"a\\\"\\\":1}\\\",\\\"{\\\"\\\"b\\\"\\\": 2}\\\")\"}"
                   '(("r" . "jdoc_rec")))
                  0))
    (format t "TOO_FEW=~A~%"
            (catch-code (lambda () (%pg-jsonb-populate-record-row nil "{\"r\":\"(abc,42)\"}" '(("r" . "jbpop"))))))
    (format t "TOO_MANY=~A~%"
            (catch-code (lambda () (%pg-jsonb-populate-record-row nil "{\"r\":\"(abc,42,01.02.2003,extra)\"}" '(("r" . "jbpop"))))))
    (format t "BAD_INT=~A~%"
            (catch-code (lambda () (%pg-jsonb-populate-record-row nil "{\"r\":\"(abc,nope,01.02.2003)\"}" '(("r" . "jbpop"))))))))
"""
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(lines["NULL_FLD"], '(abc,,"2003-01-02 00:00:00")')
        self.assertEqual(lines["EMPTY_STR"], '("",42,"2003-01-02 00:00:00")')
        self.assertEqual(lines["JSON_FLD"], '(x,"{""a"":1}","{""b"": 2}")')
        self.assertEqual(lines["TOO_FEW"], "22P02")
        self.assertEqual(lines["TOO_MANY"], "22P02")
        self.assertEqual(lines["BAD_INT"], "22P02")

    def test_char5_array_padding_in_builtins(self) -> None:
        out = _run_lisp(
            """
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (format t "J_ARR=~A~%"
          (aref (%pg-json-to-record-row "{\\"ca\\":[\\"1 2\\",3]}" '(("ca" . "char(5)[]"))) 0))
  (format t "B_ARR=~A~%"
          (aref (%pg-jsonb-to-record-row "{\\"ca\\":[\\"1 2\\",3]}" '(("ca" . "char(5)[]"))) 0))
  (format t "J_STR=~A~%"
          (aref (%pg-json-to-record-row "{\\"ca\\":\\"{\\\\\\"1 2\\\\\\",3}\\"}" '(("ca" . "char(5)[]"))) 0))
  (format t "B_STR=~A~%"
          (aref (%pg-jsonb-to-record-row "{\\"ca\\":\\"{\\\\\\"1 2\\\\\\",3}\\"}" '(("ca" . "char(5)[]"))) 0)))
"""
        )
        lines = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        expected = '{"1 2  ","3    "}'
        for k in ("J_ARR", "B_ARR", "J_STR", "B_STR"):
            self.assertEqual(lines[k], expected, msg=k)

    def test_sqlite_dialect_parity(self) -> None:
        out = _run_lisp(
            """
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (format t "RESOLVER=~S~%" (%pg-json-effective-resolve-type nil)))
""",
            dialect="sqlite",
        )
        self.assertIn("RESOLVER=NIL", out)


if __name__ == "__main__":
    unittest.main()
