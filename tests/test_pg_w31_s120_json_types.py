#!/usr/bin/env python3
"""Wave 31 S120 tests: JSON/JSONB composite type wire-up with S115 catalog.

Covers src/exec/builtins-json.lisp:
1. Default composite resolution via *current-exec-db* and resolve-composite-type-fields
   without passing an explicit :resolve-type callback:
   - %pg-json-populate-record-row / %pg-jsonb-populate-record-row
   - %pg-json-populate-recordset-rows / %pg-jsonb-populate-recordset-rows
   - %pg-json-to-record-row / %pg-jsonb-to-record-row
   - nested composite types (composite inside composite)
   - arrays of composite types (JSON array and PG array literal string)
   - schema shadowing (pg_temp type shadows public type)
   - JSON null -> SQL NULL; string pass-through; scalar -> SQLSTATE 22023
2. Explicit :resolve-type callback remains supported (domains + composites).
3. Safe fallback when *current-exec-db* is NIL (no crash, falls through cleanly).
4. %pg-to-json-typed composite literal rendering & round-trip with
   %pg-json-parse-composite-literal / %pg-json-format-composite-row.
5. SQLite dialect parity: default composite resolver is disabled outside PG mode.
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


class TestWave31S120JsonComposites(unittest.TestCase):
    def test_populate_record_and_recordset_default_resolver(self) -> None:
        out = _run_lisp(
            """
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (exec-create-type-composite db "addr" '(("city" . "TEXT") ("zip" . "INT4")))
  (exec-create-type-composite db "person" '(("name" . "TEXT") ("home" . "addr")))
  (let* ((cols '(("id" . "INT4") ("addr" . "addr")))
         (r-json (%pg-json-populate-record-row
                  nil "{\\"id\\":1,\\"addr\\":{\\"city\\":\\"NYC\\",\\"zip\\":10001}}" cols))
         (r-jsonb (%pg-jsonb-populate-record-row
                   nil "{\\"id\\":2,\\"addr\\":{\\"city\\":\\"SF\\",\\"zip\\":94105}}" cols))
         (rs-json (%pg-json-populate-recordset-rows
                   nil "[{\\"id\\":3,\\"addr\\":{\\"city\\":\\"LA\\",\\"zip\\":90001}},{\\"id\\":4,\\"addr\\":null}]" cols))
         (rs-jsonb (%pg-jsonb-populate-recordset-rows
                    nil "[{\\"id\\":5,\\"addr\\":\\"(Boston,02101)\\"}]" cols))
         (tr-json (%pg-json-to-record-row
                   "{\\"id\\":6,\\"addr\\":{\\"city\\":\\"Austin, TX\\",\\"zip\\":73301}}" cols))
         (nested (%pg-json-populate-record-row
                  nil "{\\"p\\":{\\"name\\":\\"Ada\\",\\"home\\":{\\"city\\":\\"London\\",\\"zip\\":1}}}"
                  '(("p" . "person"))))
         (arr-json (%pg-json-populate-record-row
                    nil "{\\"items\\":[{\\"city\\":\\"A\\",\\"zip\\":1},{\\"city\\":\\"B\\",\\"zip\\":2}]}"
                    '(("items" . "addr[]"))))
         (arr-str (%pg-json-populate-record-row
                   nil "{\\"items\\":\\"{\\\\\\"(A,1)\\\\\\",\\\\\\"(B,2)\\\\\\"}\\"}"
                   '(("items" . "addr[]")))))
    (format t "R_JSON=~S|~S~%" (aref r-json 0) (aref r-json 1))
    (format t "R_JSONB=~S|~S~%" (aref r-jsonb 0) (aref r-jsonb 1))
    (format t "RS_JSON=~S|~S|~S|~S~%"
            (aref (first rs-json) 0) (aref (first rs-json) 1)
            (aref (second rs-json) 0) (sql-null-p (aref (second rs-json) 1)))
    (format t "RS_JSONB=~S|~S~%" (aref (first rs-jsonb) 0) (aref (first rs-jsonb) 1))
    (format t "TR_JSON=~S|~S~%" (aref tr-json 0) (aref tr-json 1))
    (format t "NESTED=~S~%" (aref nested 0))
    (format t "ARR_JSON=~S~%" (aref arr-json 0))
    (format t "ARR_STR=~S~%" (aref arr-str 0))))
"""
        )
        self.assertIn('R_JSON=1|"(NYC,10001)"', out)
        self.assertIn('R_JSONB=2|"(SF,94105)"', out)
        self.assertIn('RS_JSON=3|"(LA,90001)"|4|T', out)
        self.assertIn('RS_JSONB=5|"(Boston,02101)"', out)
        self.assertIn('TR_JSON=6|"(\\"Austin, TX\\",73301)"', out)
        self.assertIn('NESTED="(Ada,\\"(London,1)\\")"', out)
        self.assertIn('ARR_JSON="{\\"(A,1)\\",\\"(B,2)\\"}"', out)
        self.assertIn('ARR_STR="{\\"(A,1)\\",\\"(B,2)\\"}"', out)

    def test_schema_shadowing_and_scalar_error(self) -> None:
        out = _run_lisp(
            """
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (exec-create-type-composite db "box" '(("a" . "INT4")))
  (exec-create-type-composite db "pg_temp.box" '(("a" . "INT4") ("b" . "TEXT")))
  (let* ((r (%pg-json-populate-record-row
             nil "{\\"x\\":{\\"a\\":7,\\"b\\":\\"hi\\"}}" '(("x" . "box"))))
         (r-pub (%pg-json-populate-record-row
                 nil "{\\"x\\":{\\"a\\":7,\\"b\\":\\"hi\\"}}" '(("x" . "public.box"))))
         (err-code (handler-case
                       (progn
                         (%pg-json-populate-record-row nil "{\\"x\\":123}" '(("x" . "box")))
                         "NONE")
                     (sql-runtime-error (e) (asql.util:asql-error-code e)))))
    (format t "SHADOW=~S~%" (aref r 0))
    (format t "PUBLIC=~S~%" (aref r-pub 0))
    (format t "ERR=~A~%" err-code)))
"""
        )
        self.assertIn('SHADOW="(7,hi)"', out)
        self.assertIn('PUBLIC="(7)"', out)
        self.assertIn("ERR=22023", out)

    def test_explicit_resolver_and_no_db_safety(self) -> None:
        out = _run_lisp(
            """
(let ((*current-exec-db* nil))
  (let* ((no-db-res (%pg-json-default-resolve-type "anything"))
         (dom-res (%pg-json-populate-record-row
                   nil "{\\"x\\":42}" '(("x" . "posint"))
                   :resolve-type (lambda (ty)
                                   (when (string-equal ty "posint")
                                     (list :domain "INT4"
                                           (lambda (v)
                                             (when (<= v 0)
                                               (error 'sql-runtime-error :code "23514"
                                                      :message "posint check")))))))))
    (format t "NO_DB=~S~%" no-db-res)
    (format t "DOM=~S~%" (aref dom-res 0))))
"""
        )
        self.assertIn("NO_DB=NIL", out)
        self.assertIn("DOM=42", out)

    def test_to_json_typed_composite_and_literal_roundtrip(self) -> None:
        out = _run_lisp(
            """
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (exec-create-type-composite db "pair" '(("k" . "TEXT") ("v" . "TEXT")))
  (let* ((formatted (%pg-json-format-composite-row (vector "a,b" "x\\"y\\\\z")))
         (parsed (%pg-json-parse-composite-literal formatted))
         (json-out (%pg-to-json-typed formatted "pair"))
         (json-null (%pg-to-json-typed "(only,)" "pair"))
         (json-empty (%pg-to-json-typed "(\\"\\",ok)" "pair")))
    (format t "PARSED=~S|~S~%" (first parsed) (second parsed))
    (format t "JSON=~A~%" json-out)
    (format t "JSON_NULL=~A~%" json-null)
    (format t "JSON_EMPTY=~A~%" json-empty)))
"""
        )
        self.assertIn('PARSED="a,b"|"x\\"y\\\\z"', out)
        self.assertIn('JSON={"k":"a,b","v":"x\\"y\\\\z"}', out)
        self.assertIn('JSON_NULL={"k":"only","v":null}', out)
        self.assertIn('JSON_EMPTY={"k":"","v":"ok"}', out)

    def test_sqlite_dialect_disables_default_composite_resolver(self) -> None:
        out = _run_lisp(
            """
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (format t "SQLITE_RESOLVE=~S~%" (%pg-json-default-resolve-type "anything")))
""",
            dialect="sqlite",
        )
        self.assertIn("SQLITE_RESOLVE=NIL", out)


if __name__ == "__main__":
    unittest.main()
