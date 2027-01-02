#!/usr/bin/env python3
"""Wave 47 S231 tests: PG 17.12 parity fixes in src/exec/operators.lisp.

Covers:
1. %pg-int8-expr-p / %pg-eval-to-base: to_hex/to_bin/to_oct(-2147483648) uses
   32-bit int4 width ("80000000") while -2147483649 and explicit bigint
   expressions (e.g. -1::bigint, -2147483648::bigint, bigint columns) stay 64-bit.
2. %pg-oid->regclass: scans (asql-db-temp-tables db) so tableoid::regclass on
   standalone temp tables and temp child tables (INHERITS) renders the temp table
   name instead of a raw numeric OID.
3. CAST(... AS BPCHAR): bare unbounded BPCHAR cast works alongside CHAR(n),
   BPCHAR(n), CHARACTER(n), VARCHAR(n), and CHARACTER VARYING(n) (strings.sql:113).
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
        proc = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=85,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if proc.returncode != 0:
        raise AssertionError(
            f"Arterial failed (rc={proc.returncode}):\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


def _parse_kv(stdout: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for line in stdout.splitlines():
        if line.startswith("KV:"):
            _, k, v = line.split(":", 2)
            out[k] = v
    return out


class TestPgW47S231Ops(unittest.TestCase):
    def test_to_hex_bin_oct_int4_vs_int8_width(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((exec-all (sql)
           (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
         (q1 (label sql)
           (let* ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
                  (rows (exec-result-rows res)))
             (format t "KV:~A:~A~%" label (first (first rows))))))
    (q1 "h0" "SELECT to_hex(0)")
    (q1 "hm1" "SELECT to_hex(-1)")
    (q1 "hmax" "SELECT to_hex(2147483647)")
    (q1 "hmin" "SELECT to_hex(-2147483648)")
    (q1 "hmin_m1" "SELECT to_hex(-2147483649)")
    (q1 "hmax_p1" "SELECT to_hex(2147483648)")
    (q1 "hpos_min" "SELECT to_hex(+(-2147483648))")
    (q1 "hneg_min" "SELECT to_hex(-(-2147483648))")
    (q1 "hm1_b" "SELECT to_hex(-1::bigint)")
    (q1 "hm1234_b" "SELECT to_hex(-1234::bigint)")
    (q1 "hmin_b" "SELECT to_hex(-2147483648::bigint)")
    (q1 "hmin_i4" "SELECT to_hex((-2147483648)::int4)")
    (q1 "hsub_b" "SELECT to_hex(0::bigint - 1)")
    (q1 "hcase_b" "SELECT to_hex(CASE WHEN 1=1 THEN -1::bigint ELSE 0 END)")
    (q1 "bmin" "SELECT to_bin(-2147483648)")
    (q1 "omin" "SELECT to_oct(-2147483648)")
    (q1 "bmin_b" "SELECT to_bin(-2147483648::bigint)")
    (exec-all "CREATE TABLE s231_nums (i4 int4, i8 int8)")
    (exec-all "INSERT INTO s231_nums VALUES (-2147483648, -2147483648)")
    (q1 "col_i4" "SELECT to_hex(i4) FROM s231_nums")
    (q1 "col_i8" "SELECT to_hex(i8) FROM s231_nums")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        expected = {
            "h0": "0",
            "hm1": "ffffffff",
            "hmax": "7fffffff",
            "hmin": "80000000",
            "hmin_m1": "ffffffff7fffffff",
            "hmax_p1": "80000000",
            "hpos_min": "80000000",
            "hneg_min": "80000000",
            "hm1_b": "ffffffffffffffff",
            "hm1234_b": "fffffffffffffb2e",
            "hmin_b": "ffffffff80000000",
            "hmin_i4": "80000000",
            "hsub_b": "ffffffffffffffff",
            "hcase_b": "ffffffffffffffff",
            "bmin": "10000000000000000000000000000000",
            "omin": "20000000000",
            "bmin_b": "1111111111111111111111111111111110000000000000000000000000000000",
            "col_i4": "80000000",
            "col_i8": "ffffffff80000000",
        }
        for k, exp in expected.items():
            with self.subTest(case=k):
                self.assertEqual(kv[k], exp)

    def test_oid_to_regclass_temp_tables_and_inherited_temp_child(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((exec-all (sql)
           (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
         (run (label sql)
           (let ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil)))
             (format t "KV:~A:~S~%" label (exec-result-rows res)))))
    (exec-all "CREATE TABLE cities (name text, population int, altitude int)")
    (exec-all "INSERT INTO cities VALUES ('Las Vegas', 583000, 2001)")
    (exec-all "CREATE TEMP TABLE tmp_solo (id int)")
    (exec-all "INSERT INTO tmp_solo VALUES (7)")
    (exec-all "CREATE TEMP TABLE tmp_cap (note text) INHERITS (cities)")
    (exec-all "INSERT INTO tmp_cap VALUES ('Olympia', 55000, 95, 'tmp')")
    (run "solo" "SELECT tableoid::regclass, id FROM tmp_solo")
    (run "inh_all" "SELECT tableoid::regclass, name FROM cities ORDER BY name")
    (run "inh_tmp" "SELECT tableoid::regclass, name FROM cities WHERE name = 'Olympia'")
    (format t "KV:direct_tmp:~A~%" (%pg-oid->regclass (pg-class-oid "r" "tmp_cap") db))
    (format t "KV:unknown:~A~%" (%pg-oid->regclass 99999999 db))
    (format t "KV:null_p:~A~%" (sql-null-p (%pg-oid->regclass +sql-null+ db)))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["solo"], '(("tmp_solo" 7))')
        self.assertEqual(kv["inh_all"], '(("cities" "Las Vegas") ("tmp_cap" "Olympia"))')
        self.assertEqual(kv["inh_tmp"], '(("tmp_cap" "Olympia"))')
        self.assertEqual(kv["direct_tmp"], "tmp_cap")
        self.assertEqual(kv["unknown"], "99999999")
        self.assertEqual(kv["null_p"], "T")

    def test_bare_bpchar_and_typmod_char_casts(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((q1 (label sql)
           (let* ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
                  (val (first (first (exec-result-rows res)))))
             (format t "KV:~A:~A~%" label (if (sql-null-p val) "<NULL>" val))))
         (qast (label val ty)
           (let ((ec (make-ectx :db db)))
             (let ((out (eval-expr (make-cast-expr :arg (make-lit-expr :value val) :type ty) ec)))
               (format t "KV:~A:[~A]|~D~%" label out (length out))))))
    (q1 "bpchar_basic" "SELECT CAST('abc' AS bpchar)")
    (q1 "bpchar_colon" "SELECT 'abc'::bpchar")
    (q1 "bpchar_long" "SELECT CAST('abcdefghij' AS bpchar)")
    (q1 "bpchar_name" "SELECT CAST(CAST('namefield' AS name) AS bpchar)")
    (q1 "bpchar_null" "SELECT CAST(NULL AS bpchar)")
    (q1 "bpchar_bool" "SELECT CAST(true AS bpchar)")
    (q1 "bpchar_interval" "SELECT CAST('1 day'::interval AS bpchar)")
    (q1 "char_basic" "SELECT CAST('abc' AS char)")
    (q1 "varchar_basic" "SELECT CAST('abc' AS varchar)")
    (qast "ast_bpchar_bare" "namefield" "BPCHAR")
    (qast "ast_bpchar10" "namefield" "BPCHAR(10)")
    (qast "ast_bpchar2" "namefield" "BPCHAR(2)")
    (qast "ast_char10" "namefield" "CHAR(10)")
    (qast "ast_character10" "namefield" "CHARACTER(10)")
    (qast "ast_varchar10" "namefield" "VARCHAR(10)")
    (qast "ast_charvar10" "namefield" "CHARACTER VARYING(10)")
    (qast "ast_varchar2" "namefield" "VARCHAR(2)")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        expected = {
            "bpchar_basic": "abc",
            "bpchar_colon": "abc",
            "bpchar_long": "abcdefghij",
            "bpchar_name": "namefield",
            "bpchar_null": "<NULL>",
            "bpchar_bool": "true",
            "bpchar_interval": "1 day",
            "char_basic": "abc",
            "varchar_basic": "abc",
            "ast_bpchar_bare": "[namefield]|9",
            "ast_bpchar10": "[namefield ]|10",
            "ast_bpchar2": "[na]|2",
            "ast_char10": "[namefield ]|10",
            "ast_character10": "[namefield ]|10",
            "ast_varchar10": "[namefield]|9",
            "ast_charvar10": "[namefield]|9",
            "ast_varchar2": "[na]|2",
        }
        for k, exp in expected.items():
            with self.subTest(case=k):
                self.assertEqual(kv[k], exp)


if __name__ == "__main__":
    unittest.main()
