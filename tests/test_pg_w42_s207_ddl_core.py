#!/usr/bin/env python3
"""Wave 42 S207 tests: atomic (:alter-multi ...) execution, constraint registry,
DROP CONSTRAINT, and ALTER COLUMN SET/DROP NOT NULL helpers.

Covers:
1. (:alter-multi ...) dispatched via exec-statement-1:
   - ADD COLUMN + ADD COLUMN succeeds atomically.
   - DROP COLUMN + DROP COLUMN succeeds atomically with rows projected.
   - ADD COLUMN + failing DROP COLUMN rolls back the ADD COLUMN.
   - DROP COLUMN + failing DROP COLUMN rolls back the first DROP COLUMN and rows.
   - ADD CONSTRAINT + failing ADD CONSTRAINT rolls back table metadata and
     *db-table-constraints* registry.
2. stmt-schema-mutating-p, tx-replayable-p, and stmt-touches-temp-p handle
   (:alter-multi ...).
3. Named constraint registry & exec-alter-drop-constraint:
   - Duplicate constraint name raises 42710 in PG dialect.
   - Drop named UNIQUE / CHECK / FOREIGN KEY / PRIMARY KEY.
   - Nonexistent constraint raises 42704; :if-exists t succeeds.
   - Default <table>_pkey raises 2BP01 when referenced without CASCADE;
     succeeds with :cascade t and keeps NOT NULL on PK column.
4. exec-alter-column-set-not-null / exec-alter-column-drop-not-null:
   - SET NOT NULL raises 23502 if existing rows contain NULL.
   - SET NOT NULL succeeds on non-null rows and rejects subsequent NULL INSERT.
   - DROP NOT NULL raises 42P16 on PK column.
   - DROP NOT NULL succeeds on non-PK column and allows subsequent NULL INSERT.
5. SQLite dialect parity (ASQL_DIALECT=sqlite).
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
            timeout=60,
        )
    finally:
        try:
            os.unlink(tf_path)
        except OSError:
            pass
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


HELPERS = '''
(defun assert-true (cond msg)
  (unless cond (error "ASSERT-TRUE failed: ~A" msg)))
(defun assert-eq (a b msg)
  (unless (equal a b) (error "ASSERT-EQ failed (~A): got ~S, expected ~S" msg a b)))
(defun assert-sqlstate (fn expected-code msg)
  (handler-case
      (progn (funcall fn) (error "ASSERT-SQLSTATE failed (~A): no error raised" msg))
    (sql-runtime-error (e)
      (unless (string= (asql-error-code e) expected-code)
        (error "ASSERT-SQLSTATE failed (~A): got ~A (~A), expected ~A"
               msg (asql-error-code e) (asql-error-message e) expected-code)))))
(defun parse-one (sql)
  (first (asql.sql:parse-sql-all sql)))
(defun exec-sql (db sql)
  (exec-statement-1 db (parse-one sql) nil))
(defun col-names-list (db tbl-name)
  (let ((tbl (find-table-for-query db tbl-name)))
    (coerce (table-col-name-vec tbl) 'list)))
'''


class TestPgW42S207DdlCore(unittest.TestCase):
    def test_pg_alter_multi_atomic_commit_and_rollback(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE mt (id int PRIMARY KEY, a int, b int, c int)")
  (exec-sql db "INSERT INTO mt VALUES (1, 10, 20, 30)")

  ;; 1. Multi-action predicates
  (let* ((a1 (parse-one "ALTER TABLE mt ADD COLUMN d int"))
         (a2 (parse-one "ALTER TABLE mt ADD COLUMN e text"))
         (multi (cons :alter-multi (list a1 a2))))
    (assert-true (stmt-schema-mutating-p multi) "multi schema mutating")
    (assert-true (tx-replayable-p multi) "multi tx replayable")
    (assert-true (not (stmt-touches-temp-p db multi)) "multi perm not temp")
    (let ((res (exec-statement-1 db multi nil)))
      (assert-eq (exec-result-tag res) "ALTER TABLE" "multi tag"))
    (assert-eq (col-names-list db "mt") '("id" "a" "b" "c" "d" "e") "both cols added"))

  ;; 2. DROP COLUMN, DROP COLUMN succeeds atomically
  (let* ((d1 (parse-one "ALTER TABLE mt DROP COLUMN d"))
         (d2 (parse-one "ALTER TABLE mt DROP COLUMN e"))
         (multi (cons :alter-multi (list d1 d2))))
    (exec-statement-1 db multi nil)
    (assert-eq (col-names-list db "mt") '("id" "a" "b" "c") "both cols dropped")
    (assert-eq (exec-result-rows (exec-sql db "SELECT id, a, b, c FROM mt"))
               '((1 10 20 30)) "rows intact after multi drop"))

  ;; 3. ADD COLUMN + failing DROP COLUMN rolls back ADD COLUMN
  (let* ((a1 (parse-one "ALTER TABLE mt ADD COLUMN tmp_bad int"))
         (d1 (parse-one "ALTER TABLE mt DROP COLUMN no_such_col"))
         (multi (cons :alter-multi (list a1 d1))))
    (assert-sqlstate (lambda () (exec-statement-1 db multi nil))
                     "42703" "second action fails")
    (assert-eq (col-names-list db "mt") '("id" "a" "b" "c")
               "first ADD COLUMN rolled back"))

  ;; 4. DROP COLUMN + failing DROP COLUMN rolls back first DROP COLUMN and row values
  (let* ((d1 (parse-one "ALTER TABLE mt DROP COLUMN c"))
         (d2 (parse-one "ALTER TABLE mt DROP COLUMN no_such_col"))
         (multi (cons :alter-multi (list d1 d2))))
    (assert-sqlstate (lambda () (exec-statement-1 db multi nil))
                     "42703" "second drop fails")
    (assert-eq (col-names-list db "mt") '("id" "a" "b" "c")
               "first DROP COLUMN rolled back")
    (assert-eq (exec-result-rows (exec-sql db "SELECT id, a, b, c FROM mt"))
               '((1 10 20 30)) "row values intact after rollback"))

  ;; 5. ADD CONSTRAINT + failing ADD CONSTRAINT rolls back metadata and registry
  (let* ((c1 (parse-one "ALTER TABLE mt ADD CONSTRAINT uq_a UNIQUE (a)"))
         (c2 (parse-one "ALTER TABLE mt ADD CONSTRAINT bad_ck CHECK (a > 999)"))
         (multi (cons :alter-multi (list c1 c2))))
    (assert-sqlstate (lambda () (exec-statement-1 db multi nil))
                     "23514" "second constraint fails check")
    (assert-true (null (asql-table-uniques (find-table db "mt")))
                 "unique constraint rolled back")
    (assert-true (null (%lookup-table-constraint db (find-table db "mt") "uq_a"))
                 "constraint registry rolled back"))

  ;; 6. stmt-touches-temp-p true when all actions target temp table
  (exec-sql db "CREATE TEMP TABLE tmt (id int, x int, y int)")
  (let* ((td1 (parse-one "ALTER TABLE tmt DROP COLUMN x"))
         (td2 (parse-one "ALTER TABLE tmt DROP COLUMN y"))
         (tmulti (cons :alter-multi (list td1 td2))))
    (assert-true (stmt-touches-temp-p db tmulti) "multi temp detected")
    (exec-statement-1 db tmulti nil)
    (assert-eq (col-names-list db "tmt") '("id") "temp multi drop ok"))

  (format t "PG_S207_MULTI_OK~%"))
''',
            dialect="pg",
        )
        self.assertIn("PG_S207_MULTI_OK", out)

    def test_pg_drop_constraint_and_not_null_helpers(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE par (id int PRIMARY KEY, code int UNIQUE)")
  (exec-sql db "CREATE TABLE ch (id int, pid int, val int)")
  (exec-sql db "INSERT INTO par VALUES (1, 100)")
  (exec-sql db "INSERT INTO ch VALUES (10, 1, 5)")

  ;; Add named UNIQUE, CHECK, FOREIGN KEY constraints
  (exec-sql db "ALTER TABLE ch ADD CONSTRAINT ch_val_uq UNIQUE (val)")
  (exec-sql db "ALTER TABLE ch ADD CONSTRAINT ch_val_ck CHECK (val > 0)")
  (exec-sql db "ALTER TABLE ch ADD CONSTRAINT ch_pid_fk FOREIGN KEY (pid) REFERENCES par(id)")

  ;; Duplicate constraint name raises 42710
  (assert-sqlstate
   (lambda () (exec-sql db "ALTER TABLE ch ADD CONSTRAINT ch_val_uq UNIQUE (id)"))
   "42710" "duplicate constraint name")

  ;; Drop named constraints
  (exec-alter-drop-constraint db "ch" "ch_val_uq")
  (assert-true (null (asql-table-uniques (find-table db "ch"))) "unique dropped")
  (assert-sqlstate (lambda () (exec-alter-drop-constraint db "ch" "ch_val_uq"))
                   "42704" "dropping already-dropped constraint raises 42704")
  (exec-alter-drop-constraint db "ch" "ch_val_uq" :if-exists t)

  (exec-alter-drop-constraint db "ch" "ch_val_ck")
  (assert-true (null (asql-table-checks (find-table db "ch"))) "check dropped")

  ;; Dropping parent pkey while ch_pid_fk exists raises 2BP01 without CASCADE
  (assert-sqlstate (lambda () (exec-alter-drop-constraint db "par" "par_pkey"))
                   "2BP01" "referenced pkey cannot drop without cascade")
  (exec-alter-drop-constraint db "par" "par_pkey" :cascade t)
  (assert-true (not (colinfo-primary-key (aref (asql-table-columns (find-table db "par")) 0)))
               "pkey cleared with cascade")
  (assert-true (colinfo-not-null (aref (asql-table-columns (find-table db "par")) 0))
               "NOT NULL preserved after DROP CONSTRAINT pkey")
  ;; Dependent FK was removed by CASCADE
  (assert-true (null (asql-table-foreign-keys (find-table db "ch"))) "fk removed by cascade")
  (assert-sqlstate (lambda () (exec-alter-drop-constraint db "ch" "ch_pid_fk"))
                   "42704" "cascaded fk no longer registered")

  ;; Self-referencing FK blocks DROP CONSTRAINT pkey without CASCADE
  (exec-sql db "CREATE TABLE sref (id int PRIMARY KEY, parent_id int REFERENCES sref(id))")
  (assert-sqlstate (lambda () (exec-alter-drop-constraint db "sref" "sref_pkey"))
                   "2BP01" "self-referencing fk blocks drop pkey without cascade")
  (exec-alter-drop-constraint db "sref" "sref_pkey" :cascade t)
  (assert-true (null (colinfo-fks (aref (asql-table-columns (find-table db "sref")) 1)))
               "self-referencing col fk removed by cascade")

  ;; Explicitly named PK does not match default <table>_pkey name
  (exec-sql db "CREATE TABLE epk (id int)")
  (exec-sql db "ALTER TABLE epk ADD CONSTRAINT custom_pk PRIMARY KEY (id)")
  (assert-sqlstate (lambda () (exec-alter-drop-constraint db "epk" "epk_pkey"))
                   "42704" "explicitly named pk must not match default _pkey")
  (exec-alter-drop-constraint db "epk" "custom_pk")
  (assert-true (not (colinfo-primary-key (aref (asql-table-columns (find-table db "epk")) 0)))
               "explicitly named pk dropped")

  ;; FK referencing UNIQUE overlapping composite PK does NOT block dropping composite PK
  (exec-sql db "CREATE TABLE comp (a int, b int, PRIMARY KEY (a, b), UNIQUE (a))")
  (exec-sql db "CREATE TABLE comp_ch (a int REFERENCES comp(a))")
  (exec-alter-drop-constraint db "comp" "comp_pkey")
  (assert-true (not (colinfo-primary-key (aref (asql-table-columns (find-table db "comp")) 0)))
               "composite pk dropped without spurious 2BP01")
  (assert-true (not (null (colinfo-fks (aref (asql-table-columns (find-table db "comp_ch")) 0))))
               "unrelated unique fk preserved")

  ;; Default UNIQUE constraint name <table>_<col>_key
  (exec-alter-drop-constraint db "par" "par_code_key")
  (assert-true (not (colinfo-unique (aref (asql-table-columns (find-table db "par")) 1)))
               "default unique constraint dropped")

  ;; SET NOT NULL / DROP NOT NULL
  (exec-sql db "CREATE TABLE nn (id int PRIMARY KEY, v int)")
  (exec-sql db "INSERT INTO nn VALUES (1, NULL)")
  (assert-sqlstate (lambda () (exec-alter-column-set-not-null db "nn" "v"))
                   "23502" "SET NOT NULL rejects existing NULL")
  (exec-sql db "DELETE FROM nn")
  (exec-alter-column-set-not-null db "nn" "v")
  (assert-sqlstate (lambda () (exec-sql db "INSERT INTO nn VALUES (2, NULL)"))
                   "23502" "INSERT NULL rejected after SET NOT NULL")
  (assert-sqlstate (lambda () (exec-alter-column-drop-not-null db "nn" "id"))
                   "42P16" "DROP NOT NULL on PK raises 42P16")
  (exec-alter-column-drop-not-null db "nn" "v")
  (exec-sql db "INSERT INTO nn VALUES (2, NULL)")
  (assert-eq (length (asql-table-rows (find-table db "nn"))) 1
             "INSERT NULL allowed after DROP NOT NULL")

  (format t "PG_S207_CON_NN_OK~%"))
''',
            dialect="pg",
        )
        self.assertIn("PG_S207_CON_NN_OK", out)

    def test_sqlite_dialect_parity(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE sq (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)")
  (exec-sql db "INSERT INTO sq VALUES (1, 2, 'hi')")
  (exec-sql db "ALTER TABLE sq ADD COLUMN c INTEGER")
  (exec-sql db "ALTER TABLE sq DROP COLUMN b")
  (exec-sql db "ALTER TABLE sq RENAME COLUMN a TO a2")
  (exec-sql db "ALTER TABLE sq RENAME TO sq2")
  (assert-eq (col-names-list db "sq2") '("id" "a2" "c") "sqlite alter parity")
  (assert-eq (exec-result-rows (exec-sql db "SELECT id, a2 FROM sq2"))
             '((1 2)) "sqlite row parity")
  (format t "SQLITE_S207_OK~%"))
''',
            dialect="sqlite",
        )
        self.assertIn("SQLITE_S207_OK", out)


if __name__ == "__main__":
    unittest.main()
