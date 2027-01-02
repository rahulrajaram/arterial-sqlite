#!/usr/bin/env python3
"""Wave 33 S130 tests: PostgreSQL internal underscore array type aliases in DDL.

Covers src/exec/ddl.lisp:
1. All 17 internal underscore array aliases normalize to canonical array types
   in CREATE TYPE ... AS (...), including uppercase and pg_catalog-qualified forms.
2. Live PG 17.12 negative parity:
   - _int4[] in CREATE TYPE and CREATE TABLE -> 42704
   - public._int4 in CREATE TYPE -> 42704
   - _int4(10) in CREATE TYPE -> 42704
   - unknown _no_such_type in CREATE TYPE -> 42704
3. jsrec without domain fields succeeds with ia normalized to integer[].
4. jsrec with domain fields fails on js_int_array_1d (42704) because CREATE DOMAIN
   is currently unsupported (0A000).
5. SQLite dialect rejects CREATE TYPE with sql-unsupported-error.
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


class TestW33S130UnderscoreArrayAliases(unittest.TestCase):
    def test_all_aliases_and_negative_parity(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-sqlstate (fn expected msg)
           (let ((got nil))
             (handler-case (funcall fn)
               (sql-runtime-error (e)
                 (setq got (asql.util:asql-error-code e))))
             (unless (and got (string= got expected))
               (error "ASSERT-FAIL: ~A (expected ~A got ~S)" msg expected got))))
         (exec-sql (db sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
  (let ((db (open-db ":memory:"))
        (expected-pairs
          '(("c_int2" . "smallint[]")
            ("c_int4" . "integer[]")
            ("c_int8" . "bigint[]")
            ("c_float4" . "real[]")
            ("c_float8" . "double precision[]")
            ("c_text" . "text[]")
            ("c_bool" . "boolean[]")
            ("c_numeric" . "numeric[]")
            ("c_varchar" . "varchar[]")
            ("c_bytea" . "bytea[]")
            ("c_date" . "date[]")
            ("c_timestamp" . "timestamp[]")
            ("c_timestamptz" . "timestamptz[]")
            ("c_uuid" . "uuid[]")
            ("c_json" . "json[]")
            ("c_jsonb" . "jsonb[]"))))
    ;; 1. All 17 aliases normalize cleanly via SQL parser -> executor
    (exec-sql db
              "CREATE TYPE all_us_arr AS (
                 c_int2 _int2,
                 c_int4 _int4,
                 c_int8 _int8,
                 c_float4 _float4,
                 c_float8 _float8,
                 c_text _text,
                 c_bool _bool,
                 c_numeric _numeric,
                 c_varchar _varchar,
                 c_bytea _bytea,
                 c_date _date,
                 c_timestamp _timestamp,
                 c_timestamptz _timestamptz,
                 c_uuid _uuid,
                 c_json _json,
                 c_jsonb _jsonb
               )")
    (let ((resolved (resolve-composite-type-fields db "all_us_arr")))
      (assert-true (equal resolved (list :composite expected-pairs))
                   (format nil "unexpected resolved fields: ~S" resolved)))

    ;; 2. Case-insensitive and pg_catalog-qualified forms
    (exec-sql db "CREATE TYPE qual_us_arr AS (a _INT4, b pg_catalog._text, c PG_CATALOG._JSONB)")
    (let ((resolved (resolve-composite-type-fields db "qual_us_arr")))
      (assert-true (equal resolved
                          '(:composite (("a" . "integer[]")
                                        ("b" . "text[]")
                                        ("c" . "jsonb[]"))))
                   (format nil "unexpected qualified fields: ~S" resolved)))

    ;; 3. Negative parity against live PG 17.12
    (assert-sqlstate
     (lambda () (exec-sql db "CREATE TYPE bad_arr_of_arr AS (a _int4[])"))
     "42704" "_int4[] in CREATE TYPE")
    (assert-sqlstate
     (lambda () (exec-sql db "CREATE TABLE bad_tbl_arr (a _int4[])"))
     "42704" "_int4[] in CREATE TABLE")
    (assert-sqlstate
     (lambda () (exec-sql db "CREATE TYPE bad_pub_alias AS (a public._int4)"))
     "42704" "public._int4 in CREATE TYPE")
    (assert-sqlstate
     (lambda () (exec-sql db "CREATE TYPE bad_typmod_alias AS (a _int4(10))"))
     "42704" "_int4(10) in CREATE TYPE")
    (assert-sqlstate
     (lambda () (exec-sql db "CREATE TYPE bad_unknown_alias AS (a _no_such_type)"))
     "42704" "_no_such_type in CREATE TYPE")
    (assert-sqlstate
     (lambda () (exec-sql db "CREATE TYPE bad_internal_char AS (a _char)"))
     "42704" "_char (internal \"char\"[]) omitted until supported")
    (assert-true (null (find-composite-type db "bad_arr_of_arr")) "bad_arr_of_arr not stored")
    (assert-true (null (find-composite-type db "bad_pub_alias")) "bad_pub_alias not stored")

    ;; 4. jsrec shape without domain fields succeeds; ia normalized to integer[]
    (exec-sql db "CREATE TYPE jpop AS (a text, b int, c timestamp)")
    (exec-sql db
              "CREATE TYPE jsrec_nodom AS (
                 i int,
                 ia _int4,
                 ia1 int[],
                 ia2 int[][],
                 ia3 int[][][],
                 t text,
                 ta text[],
                 c char(10),
                 ca char(10)[],
                 ts timestamp,
                 js json,
                 jsb jsonb,
                 jsa json[],
                 rec jpop,
                 reca jpop[]
               )")
    (let ((ia-field (assoc "ia" (second (resolve-composite-type-fields db "jsrec_nodom"))
                           :test #'string=)))
      (assert-true (equal ia-field '("ia" . "integer[]"))
                   (format nil "expected ia=integer[], got ~S" ia-field)))

    ;; 5. Full jsrec now passes _int4 and stops on missing domain js_int_array_1d
    (let ((err-msg nil)
          (err-code nil))
      (handler-case
          (exec-sql db
                    "CREATE TYPE jsrec AS (
                       i int,
                       ia _int4,
                       ia1 int[],
                       ia2 int[][],
                       ia3 int[][][],
                       ia1d js_int_array_1d,
                       ia2d js_int_array_2d,
                       t text,
                       ta text[],
                       c char(10),
                       ca char(10)[],
                       ts timestamp,
                       js json,
                       jsb jsonb,
                       jsa json[],
                       rec jpop,
                       reca jpop[]
                     )")
        (sql-runtime-error (e)
          (setq err-code (asql.util:asql-error-code e)
                err-msg (princ-to-string e))))
      (assert-true (and err-code (string= err-code "42704"))
                   (format nil "expected 42704 for jsrec domain gap, got ~S" err-code))
      (assert-true (search "js_int_array_1d" (string-downcase err-msg))
                   (format nil "expected js_int_array_1d in error message, got ~S" err-msg)))

    (format t "ALL_W33_S130_TESTS_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("ALL_W33_S130_TESTS_OK", out)

    def test_sqlite_dialect_rejects_create_type(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:"))
      (got nil))
  (handler-case (exec-create-type-composite db "t_i4" '(("a" . "_int4")))
    (sql-unsupported-error () (setq got t)))
  (unless got (error "expected sql-unsupported-error in sqlite dialect"))
  (format t "SQLITE_PARITY_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("SQLITE_PARITY_OK", out)


if __name__ == "__main__":
    unittest.main()
