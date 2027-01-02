#!/usr/bin/env python3
"""Wave 40 S193 tests: sub-partitioning PARTITION OF ... PARTITION BY ...,
PG 17 CREATE FUNCTION attributes/SETOF/TABLE/RETURN/AS obj,sym,
and :lateral t on parser-synthesized generate_series subquery-ref."""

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
        f'(in-package #:asql.sql)\n'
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


class TestW40S193Parser(unittest.TestCase):
    def test_pg_subpartitioning(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; LIST sub-partitioning
  (let ((st (parse-sql "create table fkpart0.fk_part_56 partition of fkpart0.fk_part for values in (5,6) partition by list (a)")))
    (assert-true (stmt-create-table-p st) "list subpart stmt")
    (assert-equal (stmt-create-table-name st) "fkpart0.fk_part_56" "list subpart name")
    (assert-equal (stmt-create-table-partition-of st) "fkpart0.fk_part" "list subpart parent")
    (assert-equal (stmt-create-table-partition-bound st)
                  '(:kind :in :values (5 6)) "list subpart bound")
    (assert-equal (stmt-create-table-partition-by st)
                  '(:strategy :list :keys ("a")) "list subpart by"))
  ;; RANGE sub-partitioning
  (let ((st (parse-sql "CREATE TABLE droppk2 PARTITION OF droppk FOR VALUES FROM (1000) TO (2000) PARTITION BY RANGE (a)")))
    (assert-equal (stmt-create-table-partition-of st) "droppk" "range subpart parent")
    (assert-equal (stmt-create-table-partition-bound st)
                  '(:kind :from-to :from (1000) :to (2000)) "range subpart bound")
    (assert-equal (stmt-create-table-partition-by st)
                  '(:strategy :range :keys ("a")) "range subpart by"))
  ;; HASH sub-partitioning on DEFAULT partition
  (let ((st (parse-sql "CREATE TABLE p_def PARTITION OF p DEFAULT PARTITION BY HASH (id)")))
    (assert-equal (stmt-create-table-partition-bound st) '(:kind :default) "def bound")
    (assert-equal (stmt-create-table-partition-by st)
                  '(:strategy :hash :keys ("id")) "def hash subpart"))
  ;; Regular leaf partition still has NIL partition-by
  (let ((st (parse-sql "CREATE TABLE p_leaf PARTITION OF p FOR VALUES IN (1)")))
    (assert-true (null (stmt-create-table-partition-by st)) "leaf nil partition-by"))
  (format t "OK~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK", out)

    def test_pg_create_function_attributes(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err (sql msg)
           (let ((got nil))
             (handler-case (parse-sql sql)
               (error (e) (declare (ignore e)) (setq got t)))
             (unless got (error "ASSERT-FAIL: expected error for ~A" msg)))))
  ;; PARALLEL SAFE before LANGUAGE
  (let ((st (parse-sql "CREATE FUNCTION balkifnull(int8, int8) RETURNS int8 PARALLEL SAFE STRICT LANGUAGE plpgsql AS $$ BEGIN RETURN NULL; END$$")))
    (assert-equal (stmt-create-function-name st) "balkifnull" "balkifnull name")
    (assert-equal (stmt-create-function-language st) "plpgsql" "balkifnull lang")
    (assert-true (stmt-create-function-strict-p st) "balkifnull strict"))
  ;; RETURNS SETOF anyelement / integer[] / named composite
  (let ((st (parse-sql "create or replace function unnest1(anyarray) returns setof anyelement as $$ select $1[1] $$ language sql immutable")))
    (assert-equal (stmt-create-function-return-type st) "setof anyelement" "setof anyelement")
    (assert-equal (stmt-create-function-volatility st) :immutable "setof imm"))
  (let ((st (parse-sql "CREATE FUNCTION pg_temp.f(group_size BIGINT) RETURNS SETOF integer[] AS $$ SELECT array_agg(s) $$ LANGUAGE SQL STABLE")))
    (assert-equal (stmt-create-function-return-type st) "setof integer[]" "setof int[]")
    (assert-equal (stmt-create-function-volatility st) :stable "setof stable"))
  (let ((st (parse-sql "CREATE FUNCTION foo_f() RETURNS SETOF foo_t AS $$ SELECT * FROM foo $$ LANGUAGE sql STABLE")))
    (assert-equal (stmt-create-function-return-type st) "setof foo_t" "setof foo_t"))
  ;; COST & ROWS
  (let ((st (parse-sql "create function expensivefunc(int) returns int language plpgsql immutable strict cost 10000 rows 50 as $$begin return $1; end$$")))
    (assert-equal (stmt-create-function-language st) "plpgsql" "cost lang")
    (assert-true (stmt-create-function-strict-p st) "cost strict"))
  ;; WINDOW attribute
  (let ((st (parse-sql "CREATE FUNCTION nth_value_def(val anyelement, n integer = 1) RETURNS anyelement LANGUAGE internal WINDOW IMMUTABLE STRICT AS 'window_nth_value'")))
    (assert-equal (stmt-create-function-language st) "internal" "window lang")
    (assert-equal (stmt-create-function-body st) "window_nth_value" "window body"))
  ;; SQL-standard RETURN expr (no AS)
  (let ((st (parse-sql "CREATE FUNCTION unbounded(x int) RETURNS int LANGUAGE SQL IMMUTABLE RETURN x")))
    (assert-equal (stmt-create-function-body st) "RETURN x" "return body"))
  ;; RETURNS TABLE (...)
  (let ((st (parse-sql "CREATE FUNCTION tabf() RETURNS TABLE (id int, label text) LANGUAGE sql AS $$ SELECT 1, 'a' $$")))
    (assert-equal (stmt-create-function-return-type st) "table(id int, label text)" "returns table"))
  ;; AS 'obj', 'sym'
  (let ((st (parse-sql "CREATE FUNCTION cfunc(int) RETURNS int AS 'libfoo.so', 'c_foo' LANGUAGE c STRICT PARALLEL RESTRICTED LEAKPROOF")))
    (assert-equal (stmt-create-function-body st) "libfoo.so,c_foo" "c obj sym")
    (assert-equal (stmt-create-function-language st) "c" "c lang"))
  ;; Invalid PARALLEL / COST still rejected
  (assert-err "CREATE FUNCTION bad() RETURNS int LANGUAGE sql PARALLEL BOGUS AS 'SELECT 1'" "bad parallel")
  (assert-err "CREATE FUNCTION bad() RETURNS int LANGUAGE sql COST abc AS 'SELECT 1'" "bad cost")
  (format t "OK~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK", out)

    def test_pg_generate_series_subquery_ref_is_lateral(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg))))
  ;; Constant-folded generate_series
  (let* ((st (parse-sql "SELECT * FROM generate_series(1, 3) AS g(x)"))
         (from (stmt-select-from st)))
    (assert-true (subquery-ref-p from) "const gs subquery-ref")
    (assert-true (subquery-ref-lateral from) "const gs :lateral t"))
  ;; Dynamic generate_series (column arg)
  (let* ((st (parse-sql "SELECT * FROM t, generate_series(1, t.n) AS g(x)"))
         (from (stmt-select-from st))
         (rhs (join-ref-right from)))
    (assert-true (subquery-ref-p rhs) "dyn gs subquery-ref")
    (assert-true (subquery-ref-lateral rhs) "dyn gs :lateral t"))
  (format t "OK~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK", out)

    def test_sqlite_dialect_parity(self) -> None:
        expr = r'''
(labels ((assert-syntax-err (sql)
           (let ((got nil))
             (handler-case (parse-sql sql)
               (error (e) (declare (ignore e)) (setq got t)))
             (unless got
               (error "ASSERT-FAIL: sqlite should reject ~A" sql)))))
  (assert-syntax-err "CREATE TABLE p1 PARTITION OF p FOR VALUES IN (1) PARTITION BY LIST (b)")
  (assert-syntax-err "CREATE FUNCTION f() RETURNS SETOF int LANGUAGE sql PARALLEL SAFE AS 'SELECT 1'")
  (assert-syntax-err "CREATE FUNCTION f(x int) RETURNS int LANGUAGE sql RETURN x")
  (format t "OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
