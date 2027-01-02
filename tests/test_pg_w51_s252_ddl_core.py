#!/usr/bin/env python3
"""Wave 51 S252 tests: ALTER CONSTRAINT, SET/DROP DEFAULT, ALTER COLUMN TYPE.

Exercises S251's locked AST cons shapes directly through `exec-statement-1`
(both standalone and inside `(:alter-multi . actions)`):
  - `(:alter-constraint table name deferrable-p init-deferred-p)`
  - `(:set-default table col-name expr expr-text)`
  - `(:drop-default table col-name)`
  - `(:alter-type table col-name new-type-str using-expr)`
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_test(body: str, dialect: str = "pg") -> str:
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
        f'(let* ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'       (db (open-db ":memory:")))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (pexpr (sql)\n'
        f'           (let ((s (p1 (format nil "SELECT ~A" sql))))\n'
        f'             (asql.sql::select-item-expr (first (asql.sql::stmt-select-columns s)))))\n'
        f'         (ex (sql) (exec-statement-1 db (p1 sql) nil))\n'
        f'         (q (sql) (exec-result-rows (exec-statement-1 db (p1 sql) nil)))\n'
        f'         (ex-ast (ast) (exec-statement-1 db ast nil))\n'
        f'         (assert-true (cond msg)\n'
        f'           (unless cond (error "ASSERT-TRUE failed: ~A" msg)))\n'
        f'         (assert-eq (a b msg)\n'
        f'           (unless (equalp a b) (error "ASSERT-EQ failed (~A): got ~S, expected ~S" msg a b)))\n'
        f'         (assert-err (fn code msg)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-ERR failed (~A): no error raised" msg))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (unless (string= (asql-error-code e) code)\n'
        f'                 (error "ASSERT-ERR failed (~A): got ~A (~A), expected ~A"\n'
        f'                        msg (asql-error-code e) (asql-error-message e) code)))))\n'
        f'         (assert-unsup (fn msg)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-UNSUP failed (~A): no error raised" msg))\n'
        f'             (sql-unsupported-error () t)))\n'
        f'         (col (tname cname)\n'
        f'           (let* ((tbl (find-table-for-query db tname))\n'
        f'                  (pos (position cname (table-col-names tbl) :test #\'string=)))\n'
        f'             (aref (asql-table-columns tbl) pos))))\n'
        f'  (declare (ignorable #\'p1 #\'pexpr #\'ex #\'q #\'ex-ast #\'assert-true #\'assert-eq #\'assert-err #\'assert-unsup #\'col))\n'
        f'{body}\n'
        f'  (format t "OK~%")))\n'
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
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


class TestPgW51S252DdlCore(unittest.TestCase):
    def test_predicates_and_non_pg_rejection(self) -> None:
        out = _run_test('''
(ex "CREATE TABLE p (id INT PRIMARY KEY)")
(ex "CREATE TEMP TABLE tp (id INT PRIMARY KEY)")
(let ((a1 (list :alter-constraint "p" "c" t t))
      (a2 (list :set-default "p" "id" (pexpr "1") "1"))
      (a3 (list :drop-default "p" "id"))
      (a4 (list :alter-type "p" "id" "bigint" nil))
      (t1 (list :alter-constraint "tp" "c" t t))
      (t2 (list :set-default "tp" "id" (pexpr "1") "1"))
      (t3 (list :drop-default "tp" "id"))
      (t4 (list :alter-type "tp" "id" "bigint" nil)))
  (dolist (a (list a1 a2 a3 a4))
    (assert-true (stmt-schema-mutating-p a) "schema-mutating")
    (assert-true (tx-replayable-p a) "tx-replayable")
    (assert-true (not (stmt-touches-temp-p db a)) "perm not temp"))
  (dolist (a (list t1 t2 t3 t4))
    (assert-true (stmt-touches-temp-p db a) "temp detected"))
  (assert-true (stmt-touches-temp-p db (cons :alter-multi (list t1 t2 t3 t4))) "multi temp")
  (assert-true (not (stmt-touches-temp-p db (cons :alter-multi (list t1 a2)))) "mixed multi not temp-only"))
''')
        self.assertIn("OK", out)

        out_sq = _run_test('''
(ex "CREATE TABLE p (id INT PRIMARY KEY)")
(assert-unsup (lambda () (ex-ast (list :alter-constraint "p" "p_pkey" t t))) "alter-constraint sqlite")
(assert-unsup (lambda () (ex-ast (list :set-default "p" "id" (pexpr "1") "1"))) "set-default sqlite")
(assert-unsup (lambda () (ex-ast (list :drop-default "p" "id"))) "drop-default sqlite")
(assert-unsup (lambda () (ex-ast (list :alter-type "p" "id" "TEXT" nil))) "alter-type sqlite")
''', dialect="sqlite")
        self.assertIn("OK", out_sq)

    def test_alter_constraint_col_and_table_fks(self) -> None:
        out = _run_test('''
(ex "CREATE TABLE p (id INT PRIMARY KEY, a INT, b INT, UNIQUE (a, b), CHECK (id > 0))")
(ex "CREATE TABLE c (id INT PRIMARY KEY, pid INT REFERENCES p(id), a INT, b INT, CHECK (id > 0))")
(ex "ALTER TABLE c ADD CONSTRAINT c_ab_fk FOREIGN KEY (a, b) REFERENCES p(a, b)")
(ex "INSERT INTO p VALUES (1, 10, 20)")
;; Capture original fk-def objects before altering to verify fresh copy (zero in-place mutation).
(let* ((ctbl (find-table-for-query db "c"))
       (orig-col-fk (first (colinfo-fks (col "c" "pid"))))
       (orig-tfk-entry (first (asql-table-foreign-keys ctbl)))
       (orig-tfk (second orig-tfk-entry)))
  (assert-true (not (asql.sql::fk-def-deferrable orig-col-fk)) "col fk initially not deferrable")
  (assert-true (not (asql.sql::fk-def-deferrable orig-tfk)) "tbl fk initially not deferrable")
  ;; Error cases
  (assert-err (lambda () (ex-ast (list :alter-constraint "c" "no_such" t t))) "42704" "missing constraint")
  (assert-err (lambda () (ex-ast (list :alter-constraint "c" "p_pkey" t t))) "42704" "other table constraint")
  (assert-err (lambda () (ex-ast (list :alter-constraint "c" "c_ab_fk" nil t))) "42601" "not deferrable init deferred")
  (assert-err (lambda () (ex-ast (list :alter-constraint "p" "p_pkey" t t))) "55000" "pk not alterable")
  (assert-err (lambda () (ex-ast (list :alter-constraint "p" "p_a_b_key" t t))) "55000" "unique not alterable")
  (%register-table-constraint db ctbl "c_chk" :check (pexpr "id > 0"))
  (assert-err (lambda () (ex-ast (list :alter-constraint "c" "c_chk" t t))) "55000" "check not deferrable")
  ;; Alter column-level default FK to DEFERRABLE INITIALLY DEFERRED
  (let ((res (ex-ast (list :alter-constraint "c" "c_pid_fkey" t t))))
    (assert-eq (exec-result-tag res) "ALTER TABLE" "tag"))
  (let ((new-col-fk (first (colinfo-fks (col "c" "pid")))))
    (assert-true (not (eq new-col-fk orig-col-fk)) "fresh col fk-def")
    (assert-true (not (asql.sql::fk-def-deferrable orig-col-fk)) "old col fk untouched")
    (assert-true (and (asql.sql::fk-def-deferrable new-col-fk)
                      (asql.sql::fk-def-initially-deferred new-col-fk))
                 "new col fk deferred"))
  ;; Runtime check: orphan INSERT succeeds in tx and fails on COMMIT with 23503.
  (ex "BEGIN")
  (ex "INSERT INTO c VALUES (1, 999, 10, 20)")
  (assert-err (lambda () (ex "COMMIT")) "23503" "deferred commit violation")
  (ex "ROLLBACK")
  ;; Alter explicitly registered table-level FK and verify registry stays synced.
  (ex-ast (list :alter-constraint "c" "c_ab_fk" t t))
  (let* ((ctbl-now (find-table-for-query db "c"))
         (new-tfk-entry (first (asql-table-foreign-keys ctbl-now)))
         (new-tfk (second new-tfk-entry))
         (reg (%lookup-table-constraint db ctbl-now "c_ab_fk")))
    (assert-true (not (eq new-tfk orig-tfk)) "fresh tbl fk-def")
    (assert-true (not (asql.sql::fk-def-deferrable orig-tfk)) "old tbl fk untouched")
    (assert-true (eq (third reg) new-tfk-entry) "registry synced to new tfk entry")
    (assert-true (and (asql.sql::fk-def-deferrable new-tfk)
                      (asql.sql::fk-def-initially-deferred new-tfk))
                 "new tbl fk deferred"))
  ;; Toggle back to NOT DEFERRABLE and drop cleanly
  (ex-ast (list :alter-constraint "c" "c_ab_fk" nil nil))
  (let* ((ctbl-now (find-table-for-query db "c"))
         (reg2 (%lookup-table-constraint db ctbl-now "c_ab_fk")))
    (assert-true (not (asql.sql::fk-def-deferrable (second (third reg2)))) "toggled not deferrable"))
  (ex "ALTER TABLE c DROP CONSTRAINT c_ab_fk")
  (assert-eq (asql-table-foreign-keys (find-table-for-query db "c")) nil "dropped after alter"))
''')
        self.assertIn("OK", out)

    def test_alter_constraint_temp_shadow_and_schema_isolation(self) -> None:
        out = _run_test('''
(ex "CREATE TABLE p (id INT PRIMARY KEY)")
(ex "CREATE TABLE c (id INT PRIMARY KEY, pid INT REFERENCES p(id))")
(ex "CREATE TEMP TABLE tp (id INT PRIMARY KEY)")
(ex "CREATE TEMP TABLE c (id INT PRIMARY KEY, pid INT REFERENCES tp(id))")
;; Alter TEMP c's c_pid_fkey -> public.c must stay untouched.
(ex-ast (list :alter-constraint "c" "c_pid_fkey" t t))
(let* ((temp-c (gethash "c" (db-temp-tables db)))
       (perm-c (gethash "c" (asql-db-tables db)))
       (tfk (first (colinfo-fks (aref (asql-table-columns temp-c) 1))))
       (pfk (first (colinfo-fks (aref (asql-table-columns perm-c) 1)))))
  (assert-true (asql.sql::fk-def-deferrable tfk) "temp fk altered")
  (assert-true (not (asql.sql::fk-def-deferrable pfk)) "perm fk untouched"))
;; Now explicitly alter public.c's c_pid_fkey.
(ex-ast (list :alter-constraint "public.c" "c_pid_fkey" t nil))
(let* ((perm-c (gethash "c" (asql-db-tables db)))
       (pfk (first (colinfo-fks (aref (asql-table-columns perm-c) 1)))))
  (assert-true (and (asql.sql::fk-def-deferrable pfk)
                    (not (asql.sql::fk-def-initially-deferred pfk)))
               "perm fk altered deferrable immediate"))
;; Non-public schema table
(ex "CREATE SCHEMA s1")
(ex "CREATE TABLE s1.sp (id INT PRIMARY KEY)")
(ex "CREATE TABLE s1.sc (id INT PRIMARY KEY, pid INT REFERENCES s1.sp(id))")
(ex-ast (list :alter-constraint "s1.sc" "sc_pid_fkey" t t))
(let ((sfk (first (colinfo-fks (col "s1.sc" "pid")))))
  (assert-true (and (asql.sql::fk-def-deferrable sfk)
                    (asql.sql::fk-def-initially-deferred sfk))
               "schema table fk altered"))
''')
        self.assertIn("OK", out)

    def test_set_and_drop_default(self) -> None:
        out = _run_test('''
(ex "CREATE TABLE t (id INT PRIMARY KEY, v INT, g INT GENERATED ALWAYS AS (v * 2) STORED)")
(ex "INSERT INTO t (id, v) VALUES (1, 10)")
(let ((orig-col (col "t" "v"))
      (orig-rows (asql-table-rows (find-table-for-query db "t"))))
  ;; Errors
  (assert-err (lambda () (ex-ast (list :set-default "t" "nope" (pexpr "5") "5"))) "42703" "set missing col")
  (assert-err (lambda () (ex-ast (list :drop-default "t" "nope"))) "42703" "drop missing col")
  (assert-err (lambda () (ex-ast (list :set-default "t" "g" (pexpr "5") "5"))) "42601" "set generated col")
  (assert-err (lambda () (ex-ast (list :drop-default "t" "g"))) "42601" "drop generated col")
  (assert-err (lambda () (ex-ast (list :set-default "t" "v" nil nil))) "42601" "nil expr")
  (assert-err (lambda () (ex-ast (list :set-default "t" "v" (pexpr "id") "id"))) "0A000" "col ref in default")
  (assert-err (lambda () (ex-ast (list :set-default "t" "v" (pexpr "(SELECT 1)") "(SELECT 1)"))) "0A000" "subq in default")
  ;; SET DEFAULT
  (ex-ast (list :set-default "t" "v" (pexpr "42") "42"))
  (assert-true (not (eq (col "t" "v") orig-col)) "fresh colinfo copy")
  (assert-eq (colinfo-default orig-col) nil "old colinfo untouched")
  (assert-eq (colinfo-default-text (col "t" "v")) "42" "default text set")
  (assert-eq (asql-table-rows (find-table-for-query db "t")) orig-rows "existing rows not mutated")
  (ex "INSERT INTO t (id) VALUES (2)")
  (assert-eq (q "SELECT id, v FROM t ORDER BY id") '((1 10) (2 42)) "new row gets default")
  ;; DROP DEFAULT
  (ex-ast (list :drop-default "t" "v"))
  (assert-eq (colinfo-default (col "t" "v")) nil "default cleared")
  (assert-eq (colinfo-default-text (col "t" "v")) nil "default text cleared")
  (ex "INSERT INTO t (id) VALUES (3)")
  (assert-eq (q "SELECT id, v FROM t ORDER BY id")
             (list (list 1 10) (list 2 42) (list 3 +sql-null+))
             "new row gets null after drop default"))
''')
        self.assertIn("OK", out)

    def test_alter_type_coercions_and_atomic_errors(self) -> None:
        out = _run_test('''
;; Basic coercions + USING + generated column recompute
(ex "CREATE TABLE t (id INT PRIMARY KEY, x TEXT, y INT, g INT GENERATED ALWAYS AS (y * 2) STORED)")
(ex "INSERT INTO t (id, x, y) VALUES (1, '10', 2), (2, '20', 3)")
(ex-ast (list :alter-type "t" "x" "INTEGER" nil))
(assert-eq (colinfo-type (col "t" "x")) "INTEGER" "type updated")
(assert-eq (q "SELECT id, x FROM t ORDER BY id") '((1 10) (2 20)) "text->int")
(ex-ast (list :alter-type "t" "x" "TEXT" nil))
(assert-eq (q "SELECT id, x FROM t ORDER BY id") '((1 "10") (2 "20")) "int->text")
(ex-ast (list :alter-type "t" "x" "INTEGER" (pexpr "x::int + y")))
(assert-eq (q "SELECT id, x FROM t ORDER BY id") '((1 12) (2 23)) "using expr")
(ex-ast (list :alter-type "t" "y" "NUMERIC(5,2)" (pexpr "y + 0.5")))
(assert-eq (q "SELECT id, g FROM t ORDER BY id") '((1 5.0d0) (2 7.0d0)) "gen col recomputed")
;; BOOL -> TEXT
(ex "CREATE TABLE bt (id INT PRIMARY KEY, flag BOOL)")
(ex "INSERT INTO bt VALUES (1, true), (2, false)")
(ex-ast (list :alter-type "bt" "flag" "TEXT" nil))
(assert-eq (q "SELECT id, flag FROM bt ORDER BY id") '((1 "true") (2 "false")) "bool->text")
;; Errors: missing col, empty type, generated col, subquery in USING
(assert-err (lambda () (ex-ast (list :alter-type "t" "nope" "INT" nil))) "42703" "missing col")
(assert-err (lambda () (ex-ast (list :alter-type "t" "x" "  " nil))) "42601" "empty type")
(assert-err (lambda () (ex-ast (list :alter-type "t" "g" "BIGINT" nil))) "42601" "generated col")
(assert-err (lambda () (ex-ast (list :alter-type "t" "x" "INT" (pexpr "(SELECT 1)")))) "0A000" "subq in using")
;; Atomic failure on row 3 of 3
(ex "CREATE TABLE atom (id INT PRIMARY KEY, v TEXT)")
(ex "INSERT INTO atom VALUES (1, '1'), (2, '2'), (3, 'bad')")
(let ((orig-cols (asql-table-columns (find-table-for-query db "atom")))
      (orig-rows (asql-table-rows (find-table-for-query db "atom"))))
  (assert-err (lambda () (ex-ast (list :alter-type "atom" "v" "INTEGER" nil))) "22P02" "coercion error")
  (assert-true (eq (asql-table-columns (find-table-for-query db "atom")) orig-cols) "cols unchanged")
  (assert-true (eq (asql-table-rows (find-table-for-query db "atom")) orig-rows) "rows unchanged")
  (assert-eq (q "SELECT id, v FROM atom ORDER BY id")
             '((1 "1") (2 "2") (3 "bad")) "no partial mutation"))
;; Overflow to SMALLINT
(ex "CREATE TABLE ovf (id INT PRIMARY KEY, v INT)")
(ex "INSERT INTO ovf VALUES (1, 10), (2, 40000)")
(assert-err (lambda () (ex-ast (list :alter-type "ovf" "v" "SMALLINT" nil))) "22003" "smallint overflow")
(assert-eq (colinfo-type (col "ovf" "v")) "INT" "type unchanged after overflow")
''')
        self.assertIn("OK", out)

    def test_alter_type_constraints_and_fks(self) -> None:
        out = _run_test('''
;; NOT NULL
(ex "CREATE TABLE nn (id INT PRIMARY KEY, v INT NOT NULL)")
(ex "INSERT INTO nn VALUES (1, 5)")
(assert-err (lambda () (ex-ast (list :alter-type "nn" "v" "BIGINT" (pexpr "NULL")))) "23502" "not null")
(assert-eq (colinfo-type (col "nn" "v")) "INT" "nn untouched")
;; CHECK
(ex "CREATE TABLE ck (id INT PRIMARY KEY, v INT CHECK (v > 0))")
(ex "INSERT INTO ck VALUES (1, 5)")
(assert-err (lambda () (ex-ast (list :alter-type "ck" "v" "BIGINT" (pexpr "-v")))) "23514" "check fail")
(assert-eq (colinfo-type (col "ck" "v")) "INT" "ck untouched")
;; UNIQUE (coercion collision: 1.2 and 1.4 both round to 1)
(ex "CREATE TABLE uq (id INT PRIMARY KEY, v FLOAT8 UNIQUE)")
(ex "INSERT INTO uq VALUES (1, 1.2), (2, 1.4)")
(assert-err (lambda () (ex-ast (list :alter-type "uq" "v" "INTEGER" nil))) "23505" "unique collision")
(assert-eq (colinfo-type (col "uq" "v")) "FLOAT8" "uq untouched")
;; Outgoing FK (even when DEFERRABLE, checked immediately) + unrelated deferred FK untouched
(ex "CREATE TABLE p1 (id INT PRIMARY KEY)")
(ex "CREATE TABLE p2 (id INT PRIMARY KEY)")
(ex "INSERT INTO p1 VALUES (1)")
(ex "INSERT INTO p2 VALUES (1)")
(ex "CREATE TABLE ch (id INT PRIMARY KEY, a INT REFERENCES p1(id) DEFERRABLE INITIALLY DEFERRED, b INT REFERENCES p2(id) DEFERRABLE INITIALLY DEFERRED)")
(ex "INSERT INTO ch VALUES (1, 1, 1)")
(ex "BEGIN")
(ex "UPDATE ch SET b = 999 WHERE id = 1")
;; Altering unrelated column a with valid value must NOT trigger p2's deferred violation.
(ex-ast (list :alter-type "ch" "a" "BIGINT" nil))
;; Altering column a to orphan value MUST fail immediately with 23503.
(assert-err (lambda () (ex-ast (list :alter-type "ch" "a" "BIGINT" (pexpr "a + 10")))) "23503" "outgoing fk")
(ex "ROLLBACK")
;; Incoming FK: incompatible type (42804) and orphaned child row (23503)
(ex "CREATE TABLE par (id INT PRIMARY KEY)")
(ex "CREATE TABLE kid (id INT PRIMARY KEY, pid INT REFERENCES par(id))")
(ex "INSERT INTO par VALUES (1)")
(ex "INSERT INTO kid VALUES (1, 1)")
(assert-err (lambda () (ex-ast (list :alter-type "par" "id" "TEXT" nil))) "42804" "incoming fk type mismatch")
(assert-err (lambda () (ex-ast (list :alter-type "par" "id" "BIGINT" (pexpr "id + 100")))) "23503" "incoming fk orphan")
(assert-eq (colinfo-type (col "par" "id")) "INT" "par type untouched")
(ex-ast (list :alter-type "par" "id" "BIGINT" nil))
(assert-eq (colinfo-type (col "par" "id")) "BIGINT" "compatible widening ok")
;; Self-referencing FK orphaned row via USING on parent PK column
(ex "CREATE TABLE tree (id INT PRIMARY KEY, parent_id INT REFERENCES tree(id))")
(ex "INSERT INTO tree VALUES (1, 1)")
(ex "INSERT INTO tree VALUES (2, 1)")
(assert-err (lambda () (ex-ast (list :alter-type "tree" "id" "BIGINT" (pexpr "id + 100")))) "23503" "self fk orphan")
(assert-eq (colinfo-type (col "tree" "id")) "INT" "tree untouched")
;; TEMP table alter type success and rollback on error
(ex "CREATE TEMP TABLE tt (id INT PRIMARY KEY, v TEXT)")
(ex "INSERT INTO tt VALUES (1, '5'), (2, 'bad')")
(assert-err (lambda () (ex-ast (list :alter-type "tt" "v" "INTEGER" nil))) "22P02" "temp coercion err")
(assert-eq (q "SELECT id, v FROM tt ORDER BY id") '((1 "5") (2 "bad")) "temp untouched")
(ex "DELETE FROM tt WHERE id = 2")
(ex-ast (list :alter-type "tt" "v" "INTEGER" nil))
(assert-eq (q "SELECT id, v FROM tt ORDER BY id") '((1 5)) "temp altered")
''')
        self.assertIn("OK", out)

    def test_alter_type_astra_regressions(self) -> None:
        out = _run_test('''
;; 1. Permanent self-FK uses candidate newcols (never stale old cols) on both empty and non-empty tables.
(ex "CREATE TABLE s_self (id INT PRIMARY KEY, parent_id INT REFERENCES s_self(id))")
(assert-err (lambda () (ex-ast (list :alter-type "s_self" "id" "TEXT" nil))) "42804" "perm self-fk parent->text empty")
(assert-err (lambda () (ex-ast (list :alter-type "s_self" "parent_id" "TEXT" nil))) "42804" "perm self-fk child->text empty")
(assert-eq (colinfo-type (col "s_self" "id")) "INT" "s_self id untouched")
(assert-eq (colinfo-type (col "s_self" "parent_id")) "INT" "s_self parent_id untouched")
(ex "INSERT INTO s_self VALUES (1, 1)")
(assert-err (lambda () (ex-ast (list :alter-type "s_self" "id" "TEXT" nil))) "42804" "perm self-fk parent->text non-empty")
(ex-ast (list :alter-type "s_self" "id" "BIGINT" nil))
(assert-eq (colinfo-type (col "s_self" "id")) "BIGINT" "perm self-fk parent widening ok")
;; 2. Empty child table outgoing FK incompatible type (column-level and table-level) raises 42804.
(ex "CREATE TABLE ep (id INT PRIMARY KEY, a INT, b INT, UNIQUE (a, b))")
(ex "CREATE TABLE ec_col (id INT PRIMARY KEY, pid INT REFERENCES ep(id))")
(assert-err (lambda () (ex-ast (list :alter-type "ec_col" "pid" "TEXT" nil))) "42804" "empty child col fk->text")
(assert-eq (colinfo-type (col "ec_col" "pid")) "INT" "ec_col untouched")
(ex "CREATE TABLE ec_tbl (id INT PRIMARY KEY, a INT, b INT)")
(ex "ALTER TABLE ec_tbl ADD CONSTRAINT ec_ab_fk FOREIGN KEY (a, b) REFERENCES ep(a, b)")
(assert-err (lambda () (ex-ast (list :alter-type "ec_tbl" "a" "TEXT" nil))) "42804" "empty child tbl fk->text")
(assert-eq (colinfo-type (col "ec_tbl" "a")) "INT" "ec_tbl untouched")
;; 3. Recomputed dependent generated column participating in an FK (even when deferrable) is validated.
(ex "CREATE TABLE gp (id INT PRIMARY KEY)")
(ex "CREATE TABLE gp2 (id INT PRIMARY KEY)")
(ex "INSERT INTO gp VALUES (2), (4)")
(ex "INSERT INTO gp2 VALUES (1)")
(ex "CREATE TABLE gc (id INT PRIMARY KEY, x INT, g INT GENERATED ALWAYS AS (x * 2) STORED REFERENCES gp(id) DEFERRABLE INITIALLY DEFERRED, u INT REFERENCES gp2(id) DEFERRABLE INITIALLY DEFERRED)")
(ex "INSERT INTO gc (id, x, u) VALUES (1, 1, 1)")
(ex "BEGIN")
(ex "UPDATE gc SET u = 999 WHERE id = 1")
;; Valid USING x=2 -> g=4 (in gp) must NOT trigger unrelated deferred u->gp2 violation.
(ex-ast (list :alter-type "gc" "x" "BIGINT" (pexpr "x + 1")))
(assert-eq (q "SELECT id, x, g FROM gc") '((1 2 4)) "dep gen recomputed validly")
;; Invalid USING x=5 -> g=10 (not in gp) MUST fail immediately with 23503.
(assert-err (lambda () (ex-ast (list :alter-type "gc" "x" "BIGINT" (pexpr "x + 3")))) "23503" "dep gen fk violation")
(assert-eq (q "SELECT id, x, g FROM gc") '((1 2 4)) "dep gen rolled back cleanly")
(ex "ROLLBACK")
;; 4. Existing DEFAULT automatic/assignment compatibility on TYPE change (matching live PG 17.12).
(ex "CREATE TABLE dt (id INT PRIMARY KEY, v TEXT DEFAULT 'abc', n TEXT DEFAULT '42', nt TEXT DEFAULT '42'::text, i INT DEFAULT 42, ib INT DEFAULT 1, z INT DEFAULT NULL)")
(assert-err (lambda () (ex-ast (list :alter-type "dt" "v" "INTEGER" (pexpr "0")))) "42804" "text 'abc' default->int")
(assert-eq (colinfo-type (col "dt" "v")) "TEXT" "dt.v untouched")
(assert-err (lambda () (ex-ast (list :alter-type "dt" "n" "INTEGER" (pexpr "n::integer")))) "42804" "text '42' default->int")
(assert-eq (colinfo-type (col "dt" "n")) "TEXT" "dt.n untouched")
(assert-err (lambda () (ex-ast (list :alter-type "dt" "nt" "INTEGER" (pexpr "nt::integer")))) "42804" "text '42'::text default->int")
(assert-eq (colinfo-type (col "dt" "nt")) "TEXT" "dt.nt untouched")
(assert-err (lambda () (ex-ast (list :alter-type "dt" "ib" "BOOLEAN" (pexpr "ib <> 0")))) "42804" "int 1 default->bool")
(assert-eq (colinfo-type (col "dt" "ib")) "INT" "dt.ib untouched")
(ex-ast (list :alter-type "dt" "i" "TEXT" nil))
(assert-eq (colinfo-type (col "dt" "i")) "TEXT" "int 42 default->text ok")
(ex-ast (list :alter-type "dt" "z" "TEXT" nil))
(assert-eq (colinfo-type (col "dt" "z")) "TEXT" "int NULL default->text ok")
(ex "CREATE TABLE dz (id INT PRIMARY KEY, z INT DEFAULT NULL)")
(ex-ast (list :alter-type "dz" "z" "BOOLEAN" (pexpr "z <> 0")))
(assert-eq (colinfo-type (col "dz" "z")) "BOOLEAN" "int NULL default->bool ok")
(ex "CREATE SEQUENCE s_def START 1")
(ex "CREATE TABLE ds (id INT PRIMARY KEY, v INT DEFAULT nextval('s_def'))")
(ex-ast (list :alter-type "ds" "v" "BIGINT" nil))
(ex "INSERT INTO ds (id) VALUES (1)")
(assert-eq (q "SELECT id, v FROM ds") '((1 1)) "volatile seq default not consumed by type check")
;; 5. Array element-wise, temporal, and fail-closed unknown/custom type default rules (matching PG 17.12).
(assert-true (%pg-default-assignment-compatible-p '(:array . :int) '(:array . :numeric)) "int[]->numeric[]")
(assert-true (%pg-default-assignment-compatible-p '(:array . :int) '(:array . :text)) "int[]->text[]")
(assert-true (not (%pg-default-assignment-compatible-p '(:array . :text) '(:array . :int))) "text[]->int[] reject")
(assert-true (%pg-default-assignment-compatible-p '(:array . :int) :text) "int[]->text ok")
(assert-true (not (%pg-default-assignment-compatible-p :text '(:array . :int))) "text->int[] reject")
(assert-true (%pg-default-assignment-compatible-p :timestamp :time) "timestamp->time ok")
(assert-true (%pg-default-assignment-compatible-p :date :timestamp) "date->timestamp ok")
(assert-true (not (%pg-default-assignment-compatible-p :time :date)) "time->date reject")
(assert-true (not (%pg-default-assignment-compatible-p :time :timestamp)) "time->timestamp reject")
(assert-true (not (%pg-default-assignment-compatible-p :date :time)) "date->time reject")
(assert-true (%pg-default-assignment-compatible-p nil nil "custom_a" "CUSTOM_A") "same unknown type ok")
(assert-true (not (%pg-default-assignment-compatible-p nil nil "custom_a" "custom_b")) "diff unknown type reject")
(assert-true (not (%pg-default-assignment-compatible-p nil :int "custom_a" "int")) "unknown->int reject")
(assert-true (%pg-default-assignment-compatible-p nil :text "custom_a" "text") "unknown->text ok")
(ex "CREATE TABLE arr_t (id INT PRIMARY KEY, a INT[] DEFAULT '{1,2}', b TEXT[] DEFAULT '{1,2}')")
(ex-ast (list :alter-type "arr_t" "a" "NUMERIC[]" nil))
(assert-eq (colinfo-type (col "arr_t" "a")) "NUMERIC[]" "arr int[]->numeric[] ok")
(assert-err (lambda () (ex-ast (list :alter-type "arr_t" "b" "INTEGER[]" (pexpr "b::integer[]")))) "42804" "arr text[]->int[]")
(ex "CREATE TABLE tm_t (id INT PRIMARY KEY, ts TIMESTAMP DEFAULT '2020-01-01 12:00:00', tz TIMESTAMPTZ DEFAULT '2020-01-01 12:00:00+00', tm TIME DEFAULT '12:00:00')")
(ex-ast (list :alter-type "tm_t" "ts" "TIME" nil))
(assert-eq (colinfo-type (col "tm_t" "ts")) "TIME" "timestamp->time ok")
(ex-ast (list :alter-type "tm_t" "tz" "TIMESTAMP" nil))
(assert-eq (colinfo-type (col "tm_t" "tz")) "TIMESTAMP" "timestamptz->timestamp ok")
(assert-err (lambda () (ex-ast (list :alter-type "tm_t" "tm" "DATE" (pexpr "NULL")))) "42804" "time->date reject")
(ex "CREATE TABLE unk_t (id INT PRIMARY KEY, u CUSTOM_A DEFAULT 'x')")
(assert-err (lambda () (ex-ast (list :alter-type "unk_t" "u" "CUSTOM_B" (pexpr "NULL")))) "42804" "custom_a->custom_b reject")
(assert-err (lambda () (ex-ast (list :alter-type "unk_t" "u" "INTEGER" (pexpr "NULL")))) "42804" "custom_a->int reject")
(ex-ast (list :alter-type "unk_t" "u" "TEXT" nil))
(assert-eq (colinfo-type (col "unk_t" "u")) "TEXT" "custom_a->text ok")
''')
        self.assertIn("OK", out)

    def test_alter_multi_atomicity(self) -> None:
        out = _run_test('''
(ex "CREATE TABLE mp (id INT PRIMARY KEY)")
(ex "INSERT INTO mp VALUES (1)")
(ex "CREATE TABLE mc (id INT PRIMARY KEY, pid INT, v TEXT)")
(ex "ALTER TABLE mc ADD CONSTRAINT mc_fk FOREIGN KEY (pid) REFERENCES mp(id)")
(ex "INSERT INTO mc VALUES (1, 1, '7')")
;; Failing trailing action rolls back ALTER CONSTRAINT + ALTER TYPE + SET DEFAULT.
(assert-err
 (lambda ()
   (ex-ast (list :alter-multi
                 (list :alter-constraint "mc" "mc_fk" t t)
                 (list :alter-type "mc" "v" "INTEGER" nil)
                 (list :set-default "mc" "v" (pexpr "9") "9")
                 (list :drop-default "mc" "no_such_col"))))
 "42703"
 "multi rollback")
(let* ((tbl (find-table-for-query db "mc"))
       (reg (%lookup-table-constraint db tbl "mc_fk")))
  (assert-true (not (asql.sql::fk-def-deferrable (second (third reg)))) "fk rolled back")
  (assert-eq (colinfo-default (col "mc" "v")) nil "default rolled back")
  (assert-eq (colinfo-type (col "mc" "v")) "TEXT" "type rolled back")
  (assert-eq (q "SELECT id, v FROM mc") '((1 "7")) "row rolled back"))
;; Successful multi-action commits all together.
(ex-ast (list :alter-multi
              (list :alter-constraint "mc" "mc_fk" t t)
              (list :alter-type "mc" "v" "INTEGER" nil)
              (list :set-default "mc" "v" (pexpr "99") "99")))
(let* ((tbl (find-table-for-query db "mc"))
       (reg (%lookup-table-constraint db tbl "mc_fk")))
  (assert-true (asql.sql::fk-def-deferrable (second (third reg))) "fk committed")
  (assert-eq (colinfo-default-text (col "mc" "v")) "99" "default committed")
  (assert-eq (colinfo-type (col "mc" "v")) "INTEGER" "type committed")
  (assert-eq (q "SELECT id, v FROM mc") '((1 7)) "row converted"))
''')
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
