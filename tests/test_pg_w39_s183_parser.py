#!/usr/bin/env python3
"""Wave 39 S183 tests: parser wiring for C/POSIX collation, declarative
partitioning, and CREATE/DROP FUNCTION (with SQLite dialect parity)."""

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


class TestW39S183Parser(unittest.TestCase):
    def test_pg_c_posix_collation(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-collate (sql expected)
           (let* ((st (parse-sql sql))
                  (col (first (stmt-select-columns st)))
                  (ex (select-item-expr col)))
             (assert-true (collate-expr-p ex) (format nil "collate-expr for ~A" sql))
             (assert-true (string= (collate-expr-collation ex) expected)
                          (format nil "~A expected ~A got ~A"
                                  sql expected (collate-expr-collation ex))))))
  (assert-collate "SELECT 'a' COLLATE \"C\"" "C")
  (assert-collate "SELECT 'a' COLLATE \"POSIX\"" "POSIX")
  (assert-collate "SELECT 'a' COLLATE C" "C")
  (assert-collate "SELECT 'a' COLLATE POSIX" "POSIX")
  (assert-collate "SELECT 'a' COLLATE pg_catalog.\"C\"" "C")
  (assert-collate "SELECT 'a' COLLATE pg_catalog.\"POSIX\"" "POSIX")
  ;; Column def COLLATE "C" / "POSIX"
  (let* ((st (parse-sql "CREATE TABLE t_col (a text COLLATE \"C\", b text COLLATE \"POSIX\")"))
         (cols (stmt-create-table-columns st)))
    (assert-true (string= (col-def-collation (first cols)) "C") "col C")
    (assert-true (string= (col-def-collation (second cols)) "POSIX") "col POSIX"))
  ;; Unknown collation still signals 42704
  (let ((got nil))
    (handler-case (parse-sql "SELECT 'a' COLLATE \"NO_SUCH_COLL\"")
      (asql.util:sql-runtime-error (e)
        (setq got (asql.util:asql-error-code e))))
    (assert-true (and got (string= got "42704")) "unknown collation 42704"))
  (format t "OK~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK", out)

    def test_sqlite_rejects_c_posix_collation(self) -> None:
        expr = r'''
(labels ((assert-42704 (sql)
           (let ((got nil))
             (handler-case (parse-sql sql)
               (asql.util:sql-runtime-error (e)
                 (setq got (asql.util:asql-error-code e))))
             (unless (and got (string= got "42704"))
               (error "ASSERT-FAIL: sqlite ~A expected 42704 got ~S" sql got)))))
  (assert-42704 "SELECT 'a' COLLATE \"C\"")
  (assert-42704 "SELECT 'a' COLLATE \"POSIX\"")
  (assert-42704 "SELECT 'a' COLLATE C")
  (assert-42704 "SELECT 'a' COLLATE POSIX")
  (format t "OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("OK", out)

    def test_pg_partitioning_parse(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; CREATE TABLE ... PARTITION BY RANGE/LIST/HASH
  (let ((st (parse-sql "CREATE TABLE sales (id int, region text) PARTITION BY RANGE (id, region)")))
    (assert-true (stmt-create-table-p st) "range stmt")
    (assert-equal (stmt-create-table-partition-by st)
                  '(:strategy :range :keys ("id" "region"))
                  "range partition-by"))
  (let ((st (parse-sql "CREATE TABLE events (id int, kind text) PARTITION BY LIST (kind)")))
    (assert-equal (stmt-create-table-partition-by st)
                  '(:strategy :list :keys ("kind"))
                  "list partition-by"))
  (let ((st (parse-sql "CREATE TEMP TABLE shards (id int) PARTITION BY HASH (id)")))
    (assert-true (stmt-create-table-temp st) "hash temp")
    (assert-equal (stmt-create-table-partition-by st)
                  '(:strategy :hash :keys ("id"))
                  "hash partition-by"))

  ;; CREATE TABLE ... PARTITION OF ... FOR VALUES ... | DEFAULT
  (let ((st (parse-sql "CREATE TABLE events_a PARTITION OF events FOR VALUES IN ('click', 'view', NULL)")))
    (assert-true (stmt-create-table-p st) "part-of in stmt")
    (assert-equal (stmt-create-table-partition-of st) "events" "part-of parent")
    (assert-equal (stmt-create-table-partition-bound st)
                  '(:kind :in :values ("click" "view" :sql-null))
                  "part-of in bound"))
  (let ((st (parse-sql "CREATE TABLE sales_q1 PARTITION OF sales FOR VALUES FROM (0, MINVALUE) TO (100, MAXVALUE)")))
    (assert-equal (stmt-create-table-partition-bound st)
                  '(:kind :from-to :from (0 :minvalue) :to (100 :maxvalue))
                  "part-of from-to bound"))
  (let ((st (parse-sql "CREATE TABLE shards_1 PARTITION OF shards FOR VALUES WITH (REMAINDER 1, MODULUS 4)")))
    (assert-equal (stmt-create-table-partition-bound st)
                  '(:kind :modulus-remainder :modulus 4 :remainder 1)
                  "part-of hash bound"))
  (let ((st (parse-sql "CREATE TEMP TABLE events_def PARTITION OF events DEFAULT")))
    (assert-true (stmt-create-table-temp st) "part-of def temp")
    (assert-equal (stmt-create-table-partition-bound st)
                  '(:kind :default)
                  "part-of default bound"))

  ;; ALTER TABLE ... ATTACH PARTITION
  (let ((st (parse-sql "ALTER TABLE events ATTACH PARTITION events_b FOR VALUES IN (1, -2, 3)")))
    (assert-true (stmt-attach-partition-p st) "attach stmt")
    (assert-equal (stmt-attach-partition-parent st) "events" "attach parent")
    (assert-equal (stmt-attach-partition-child st) "events_b" "attach child")
    (assert-equal (stmt-attach-partition-bound st)
                  '(:kind :in :values (1 -2 3))
                  "attach bound"))
  (let ((st (parse-sql "ALTER TABLE events ATTACH PARTITION events_d DEFAULT")))
    (assert-equal (stmt-attach-partition-bound st) '(:kind :default) "attach default"))

  ;; ALTER TABLE ... DETACH PARTITION
  (let ((st (parse-sql "ALTER TABLE events DETACH PARTITION events_b")))
    (assert-true (stmt-detach-partition-p st) "detach stmt")
    (assert-equal (stmt-detach-partition-parent st) "events" "detach parent")
    (assert-equal (stmt-detach-partition-child st) "events_b" "detach child")
    (assert-true (null (stmt-detach-partition-concurrently st)) "detach concurrently nil")
    (assert-true (null (stmt-detach-partition-finalize st)) "detach finalize nil"))
  (let ((st (parse-sql "ALTER TABLE events DETACH PARTITION events_b CONCURRENTLY")))
    (assert-true (stmt-detach-partition-concurrently st) "detach concurrently t"))
  (let ((st (parse-sql "ALTER TABLE events DETACH PARTITION events_b FINALIZE")))
    (assert-true (stmt-detach-partition-finalize st) "detach finalize t"))
  (format t "OK~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK", out)

    def test_pg_functions_parse(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; CREATE OR REPLACE TEMP FUNCTION with named/default/typed args, $$ body, IMMUTABLE STRICT
  (let ((st (parse-sql "CREATE OR REPLACE TEMP FUNCTION public.add_it(a int, b integer DEFAULT 1, text) RETURNS int LANGUAGE sql AS $$ SELECT $1 + $2; $$ IMMUTABLE STRICT")))
    (assert-true (stmt-create-function-p st) "create-func stmt")
    (assert-equal (stmt-create-function-name st) "public.add_it" "func name")
    (assert-equal (stmt-create-function-return-type st) "int" "func return type")
    (assert-equal (stmt-create-function-language st) "sql" "func lang")
    (assert-equal (stmt-create-function-body st) " SELECT $1 + $2; " "func body")
    (assert-equal (stmt-create-function-volatility st) :immutable "func volatility")
    (assert-true (stmt-create-function-strict-p st) "func strict")
    (assert-true (stmt-create-function-or-replace-p st) "func or-replace")
    (assert-true (stmt-create-function-temp-p st) "func temp")
    (let ((args (stmt-create-function-args st)))
      (assert-equal (length args) 3 "3 args")
      (assert-equal (getf (first args) :name) "a" "arg0 name")
      (assert-equal (getf (first args) :type) "int" "arg0 type")
      (assert-equal (getf (second args) :name) "b" "arg1 name")
      (assert-equal (getf (second args) :type) "integer" "arg1 type")
      (assert-true (lit-expr-p (getf (second args) :default)) "arg1 default expr")
      (assert-true (null (getf (third args) :name)) "arg2 unnamed")
      (assert-equal (getf (third args) :type) "text" "arg2 type")))

  ;; RETURNS NULL ON NULL INPUT, STABLE, single-quoted body, language after body
  (let ((st (parse-sql "CREATE FUNCTION f2(x double precision, y character varying(20)) RETURNS double precision AS 'SELECT x' LANGUAGE plpgsql STABLE RETURNS NULL ON NULL INPUT")))
    (assert-equal (stmt-create-function-language st) "plpgsql" "f2 lang")
    (assert-equal (stmt-create-function-volatility st) :stable "f2 stable")
    (assert-true (stmt-create-function-strict-p st) "f2 strict")
    (assert-equal (getf (first (stmt-create-function-args st)) :type) "double precision" "f2 arg0")
    (assert-equal (getf (second (stmt-create-function-args st)) :type) "character varying(20)" "f2 arg1"))

  ;; DROP FUNCTION variants
  (let ((st (parse-sql "DROP FUNCTION f")))
    (assert-true (stmt-drop-function-p st) "drop-func stmt")
    (assert-equal (stmt-drop-function-name st) "f" "drop name")
    (assert-true (null (stmt-drop-function-arg-types-p st)) "drop no parens")
    (assert-true (null (stmt-drop-function-if-exists st)) "drop no if-exists")
    (assert-true (null (stmt-drop-function-cascade st)) "drop no cascade"))
  (let ((st (parse-sql "DROP FUNCTION IF EXISTS public.f() CASCADE")))
    (assert-equal (stmt-drop-function-name st) "public.f" "drop2 name")
    (assert-true (stmt-drop-function-arg-types-p st) "drop2 parens")
    (assert-equal (stmt-drop-function-arg-types st) nil "drop2 empty args")
    (assert-true (stmt-drop-function-if-exists st) "drop2 if-exists")
    (assert-true (stmt-drop-function-cascade st) "drop2 cascade"))
  (let ((st (parse-sql "DROP FUNCTION add_it(a int, text) RESTRICT")))
    (assert-equal (stmt-drop-function-arg-types st) '("int" "text") "drop3 arg-types")
    (assert-true (null (stmt-drop-function-cascade st)) "drop3 restrict"))
  (format t "OK~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK", out)

    def test_sqlite_rejects_pg_partition_and_func(self) -> None:
        expr = r'''
(labels ((assert-syntax-err (sql)
           (let ((got nil))
             (handler-case (parse-sql sql)
               (error (e) (declare (ignore e)) (setq got t)))
             (unless got
               (error "ASSERT-FAIL: sqlite should reject ~A" sql)))))
  (assert-syntax-err "CREATE TABLE p PARTITION OF parent FOR VALUES IN (1)")
  (assert-syntax-err "CREATE TABLE p (id int) PARTITION BY RANGE (id)")
  (assert-syntax-err "ALTER TABLE p ATTACH PARTITION c FOR VALUES IN (1)")
  (assert-syntax-err "ALTER TABLE p DETACH PARTITION c")
  (assert-syntax-err "CREATE FUNCTION f() RETURNS int LANGUAGE sql AS 'SELECT 1'")
  (assert-syntax-err "DROP FUNCTION f")
  (format t "OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
