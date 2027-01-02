#!/usr/bin/env python3
"""Wave 43 S210 tests: wire S209 parsed ALTER TABLE action conses to S207
exec-alter-drop-constraint and exec-alter-column-{set,drop}-not-null helpers.

Covers:
1. Predicates:
   - stmt-schema-mutating-p returns T for all three cons forms.
   - tx-replayable-p returns T for all three cons forms.
   - stmt-touches-temp-p distinguishes permanent vs temp tables for all three
     cons forms (standalone and inside :alter-multi).
2. Standalone exec-statement-1 dispatch:
   - (:alter-drop-constraint tname cname if-exists cascade):
     * drops named UNIQUE and CHECK constraints.
     * missing constraint raises 42704; with if-exists=t succeeds.
     * referenced PK raises 2BP01 without cascade; with cascade=t succeeds
       and drops dependent FK while preserving NOT NULL.
   - (:alter-col-set-not-null tname col):
     * raises 23502 on existing NULL row.
     * succeeds on non-null rows and rejects subsequent NULL INSERT.
   - (:alter-col-drop-not-null tname col):
     * raises 42P16 on PK column.
     * succeeds on non-PK column and allows subsequent NULL INSERT.
3. Atomic (:alter-multi ...) dispatch:
   - Combined DROP CONSTRAINT + SET NOT NULL + DROP NOT NULL commits atomically.
   - Failing trailing action rolls back prior DROP CONSTRAINT, SET NOT NULL,
     and DROP NOT NULL changes (including constraint registry).
4. SQLite dialect parity (ASQL_DIALECT=sqlite).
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
(defun col-not-null-p (db tbl-name col-name)
  (let* ((tbl (find-table-for-query db tbl-name))
         (cols (asql-table-columns tbl)))
    (loop for i below (length cols)
          when (string= (colinfo-name (aref cols i)) col-name)
            return (not (null (colinfo-not-null (aref cols i)))))))
'''


class TestPgW43S210DdlCore(unittest.TestCase):
    def test_pg_predicates_and_standalone_dispatch(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE p210 (id int PRIMARY KEY, code int UNIQUE)")
  (exec-sql db "CREATE TABLE c210 (id int, pid int, val int, note text NOT NULL)")
  (exec-sql db "CREATE TEMP TABLE t210 (id int, x int)")
  (exec-sql db "INSERT INTO p210 VALUES (1, 100)")
  (exec-sql db "INSERT INTO c210 VALUES (10, 1, 5, 'ok')")
  (exec-sql db "ALTER TABLE c210 ADD CONSTRAINT c210_val_uq UNIQUE (val)")
  (exec-sql db "ALTER TABLE c210 ADD CONSTRAINT c210_val_ck CHECK (val > 0)")
  (exec-sql db "ALTER TABLE c210 ADD CONSTRAINT c210_pid_fk FOREIGN KEY (pid) REFERENCES p210(id)")

  (let ((s-drop-c (list :alter-drop-constraint "c210" "c210_val_uq" nil nil))
        (s-drop-ie (list :alter-drop-constraint "c210" "c210_val_uq" t nil))
        (s-drop-pk-no (list :alter-drop-constraint "p210" "p210_pkey" nil nil))
        (s-drop-pk-cas (list :alter-drop-constraint "p210" "p210_pkey" nil t))
        (s-set-nn (list :alter-col-set-not-null "c210" "val"))
        (s-drop-nn (list :alter-col-drop-not-null "c210" "note"))
        (s-drop-nn-pk (list :alter-col-drop-not-null "p210" "id"))
        (ts-drop-c (list :alter-drop-constraint "t210" "t210_x_key" t nil))
        (ts-set-nn (list :alter-col-set-not-null "t210" "x"))
        (ts-drop-nn (list :alter-col-drop-not-null "t210" "x")))

    ;; Predicates: schema-mutating & tx-replayable
    (dolist (s (list s-drop-c s-set-nn s-drop-nn))
      (assert-true (stmt-schema-mutating-p s) "stmt-schema-mutating-p")
      (assert-true (tx-replayable-p s) "tx-replayable-p")
      (assert-true (not (stmt-touches-temp-p db s)) "perm not temp"))
    (dolist (s (list ts-drop-c ts-set-nn ts-drop-nn))
      (assert-true (stmt-touches-temp-p db s) "temp detected"))

    ;; DROP CONSTRAINT standalone
    (let ((res (exec-statement-1 db s-drop-c nil)))
      (assert-eq (exec-result-tag res) "ALTER TABLE" "drop constraint tag"))
    (assert-true (null (asql-table-uniques (find-table db "c210"))) "unique dropped")
    (assert-sqlstate (lambda () (exec-statement-1 db s-drop-c nil))
                     "42704" "missing constraint without IF EXISTS")
    (exec-statement-1 db s-drop-ie nil)

    (exec-statement-1 db (list :alter-drop-constraint "c210" "c210_val_ck" nil nil) nil)
    (assert-true (null (asql-table-checks (find-table db "c210"))) "check dropped")

    ;; Referenced PK requires CASCADE
    (assert-sqlstate (lambda () (exec-statement-1 db s-drop-pk-no nil))
                     "2BP01" "referenced pk without cascade")
    (exec-statement-1 db s-drop-pk-cas nil)
    (assert-true (not (colinfo-primary-key (aref (asql-table-columns (find-table db "p210")) 0)))
                 "pk cleared with cascade")
    (assert-true (col-not-null-p db "p210" "id") "NOT NULL kept after pk drop")
    (assert-true (null (asql-table-foreign-keys (find-table db "c210"))) "dependent fk dropped")

    ;; SET NOT NULL standalone
    (exec-sql db "INSERT INTO c210 VALUES (11, 1, NULL, 'has-null')")
    (assert-sqlstate (lambda () (exec-statement-1 db s-set-nn nil))
                     "23502" "SET NOT NULL rejects existing NULL")
    (exec-sql db "DELETE FROM c210 WHERE id = 11")
    (exec-statement-1 db s-set-nn nil)
    (assert-true (col-not-null-p db "c210" "val") "val now NOT NULL")
    (assert-sqlstate (lambda () (exec-sql db "INSERT INTO c210 VALUES (12, 1, NULL, 'bad')"))
                     "23502" "INSERT NULL rejected after SET NOT NULL")

    ;; DROP NOT NULL standalone
    (exec-sql db "CREATE TABLE pk210 (id int PRIMARY KEY, v int)")
    (assert-sqlstate (lambda () (exec-statement-1 db (list :alter-col-drop-not-null "pk210" "id") nil))
                     "42P16" "DROP NOT NULL on active PK raises 42P16")
    (exec-statement-1 db s-drop-nn nil)
    (assert-true (not (col-not-null-p db "c210" "note")) "note now nullable")
    (exec-sql db "INSERT INTO c210 VALUES (13, 1, 9, NULL)"))

  (format t "PG_S210_STANDALONE_OK~%"))
''',
            dialect="pg",
        )
        self.assertIn("PG_S210_STANDALONE_OK", out)

    def test_pg_alter_multi_atomic_wire(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE m210 (id int PRIMARY KEY, a int, b int NOT NULL)")
  (exec-sql db "INSERT INTO m210 VALUES (1, 10, 20)")
  (exec-sql db "ALTER TABLE m210 ADD CONSTRAINT m210_a_uq UNIQUE (a)")

  ;; 1. Failing trailing action rolls back prior DROP CONSTRAINT, SET NOT NULL, DROP NOT NULL
  (let ((multi-fail
          (cons :alter-multi
                (list (list :alter-drop-constraint "m210" "m210_a_uq" nil nil)
                      (list :alter-col-set-not-null "m210" "a")
                      (list :alter-col-drop-not-null "m210" "b")
                      (list :alter-col-drop-not-null "m210" "id")))))
    (assert-true (stmt-schema-mutating-p multi-fail) "multi-fail schema mutating")
    (assert-true (tx-replayable-p multi-fail) "multi-fail replayable")
    (assert-sqlstate (lambda () (exec-statement-1 db multi-fail nil))
                     "42P16" "trailing DROP NOT NULL on PK fails")
    (assert-true (not (null (asql-table-uniques (find-table db "m210"))))
                 "unique constraint restored on rollback")
    (assert-true (not (null (%lookup-table-constraint db (find-table db "m210") "m210_a_uq")))
                 "constraint registry restored on rollback")
    (assert-true (not (col-not-null-p db "m210" "a")) "a SET NOT NULL rolled back")
    (assert-true (col-not-null-p db "m210" "b") "b DROP NOT NULL rolled back"))

  ;; 2. Valid multi-action commits all three atomically
  (let ((multi-ok
          (cons :alter-multi
                (list (list :alter-drop-constraint "m210" "m210_a_uq" nil nil)
                      (list :alter-col-set-not-null "m210" "a")
                      (list :alter-col-drop-not-null "m210" "b")))))
    (let ((res (exec-statement-1 db multi-ok nil)))
      (assert-eq (exec-result-tag res) "ALTER TABLE" "multi-ok tag"))
    (assert-true (null (asql-table-uniques (find-table db "m210"))) "unique dropped")
    (assert-true (null (%lookup-table-constraint db (find-table db "m210") "m210_a_uq"))
                 "registry entry dropped")
    (assert-true (col-not-null-p db "m210" "a") "a now NOT NULL")
    (assert-true (not (col-not-null-p db "m210" "b")) "b now nullable"))

  ;; 3. Temp table multi-action predicate
  (exec-sql db "CREATE TEMP TABLE tm210 (id int, x int)")
  (let ((tmulti (cons :alter-multi
                      (list (list :alter-col-set-not-null "tm210" "x")
                            (list :alter-col-drop-not-null "tm210" "x")))))
    (assert-true (stmt-touches-temp-p db tmulti) "tmulti touches temp")
    (exec-statement-1 db tmulti nil)
    (assert-true (not (col-not-null-p db "tm210" "x")) "tmulti executed ok"))

  (format t "PG_S210_MULTI_OK~%"))
''',
            dialect="pg",
        )
        self.assertIn("PG_S210_MULTI_OK", out)

    def test_sqlite_dialect_parity(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE sq210 (id INTEGER PRIMARY KEY, a INTEGER, b TEXT)")
  (exec-sql db "INSERT INTO sq210 VALUES (1, 2, 'hi')")
  (exec-sql db "ALTER TABLE sq210 ADD COLUMN c INTEGER")
  (exec-sql db "ALTER TABLE sq210 DROP COLUMN b")
  (exec-sql db "ALTER TABLE sq210 RENAME COLUMN a TO a2")
  (assert-eq (col-names-list db "sq210") '("id" "a2" "c") "sqlite alter parity")
  (assert-eq (exec-result-rows (exec-sql db "SELECT id, a2 FROM sq210"))
             '((1 2)) "sqlite row parity")
  (format t "SQLITE_S210_OK~%"))
''',
            dialect="sqlite",
        )
        self.assertIn("SQLITE_S210_OK", out)


if __name__ == "__main__":
    unittest.main()
