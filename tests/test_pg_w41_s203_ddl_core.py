#!/usr/bin/env python3
"""Wave 41 S203 tests: PG 17.12 DROP TABLE FK dependency error (2BP01 vs 23503).

Covers:
1. PG dialect: DROP TABLE parent without CASCADE raises SQLSTATE 2BP01
   ("cannot drop table ... because other objects depend on it") when another
   table holds a FOREIGN KEY referencing parent:
   - non-empty parent referenced by child row (previously 23503)
   - empty parent referenced by child FK (previously silently dropped)
   - child FK with ON DELETE CASCADE (previously silently dropped / cascaded)
   - parent and child rows/tables remain untouched after 2BP01
2. PG dialect: multi-table DROP TABLE parent, child succeeds.
3. PG dialect: DROP TABLE parent CASCADE succeeds and leaves child intact.
4. PG dialect: self-referencing FK does not block DROP TABLE without CASCADE.
5. SQLite dialect parity (ASQL_DIALECT=sqlite):
   - empty referenced parent can still be dropped
   - non-empty referenced parent with foreign_keys=ON raises 23503 (not 2BP01)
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
(defun exec-sql (db sql)
  (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
'''


class TestPgW41S203DdlCore(unittest.TestCase):
    def test_pg_drop_table_fk_raises_2bp01(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  ;; 1. Non-empty parent referenced by child FK -> 2BP01 (not 23503)
  (exec-sql db "CREATE TABLE pk_tbl (id int PRIMARY KEY)")
  (exec-sql db "CREATE TABLE fk_tbl (id int REFERENCES pk_tbl(id))")
  (exec-sql db "INSERT INTO pk_tbl VALUES (1)")
  (exec-sql db "INSERT INTO fk_tbl VALUES (1)")
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE pk_tbl"))
                   "2BP01" "non-empty parent with FK child")
  (assert-true (find-table db "pk_tbl") "pk_tbl still exists after 2BP01")
  (assert-eq (length (asql-table-rows (find-table db "pk_tbl"))) 1 "pk_tbl row intact")
  (assert-eq (length (asql-table-rows (find-table db "fk_tbl"))) 1 "fk_tbl row intact")

  ;; 2. Empty parent referenced by child FK -> 2BP01
  (exec-sql db "CREATE TABLE empty_pk (id int PRIMARY KEY)")
  (exec-sql db "CREATE TABLE empty_fk (id int REFERENCES empty_pk(id))")
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE empty_pk"))
                   "2BP01" "empty parent with FK child")
  (assert-true (find-table db "empty_pk") "empty_pk still exists after 2BP01")

  ;; 3. Child FK with ON DELETE CASCADE still blocks DROP TABLE without CASCADE -> 2BP01
  (exec-sql db "CREATE TABLE casc_pk (id int PRIMARY KEY)")
  (exec-sql db "CREATE TABLE casc_fk (id int REFERENCES casc_pk(id) ON DELETE CASCADE)")
  (exec-sql db "INSERT INTO casc_pk VALUES (1)")
  (exec-sql db "INSERT INTO casc_fk VALUES (1)")
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE casc_pk"))
                   "2BP01" "ON DELETE CASCADE child still blocks DROP TABLE")
  (assert-eq (length (asql-table-rows (find-table db "casc_pk"))) 1 "casc_pk row intact")
  (assert-eq (length (asql-table-rows (find-table db "casc_fk"))) 1 "casc_fk row intact")

  ;; 4. Multi-table DROP TABLE parent, child succeeds
  (exec-sql db "DROP TABLE pk_tbl, fk_tbl")
  (assert-true (null (find-table db "pk_tbl")) "pk_tbl dropped in multi-table DROP")
  (assert-true (null (find-table db "fk_tbl")) "fk_tbl dropped in multi-table DROP")

  ;; 5. DROP TABLE parent CASCADE succeeds and leaves child intact
  (exec-sql db "DROP TABLE casc_pk CASCADE")
  (assert-true (null (find-table db "casc_pk")) "casc_pk dropped with CASCADE")
  (assert-true (find-table db "casc_fk") "casc_fk remains after CASCADE")

  ;; 6. Self-referencing FK does not block DROP TABLE without CASCADE
  (exec-sql db "CREATE TABLE self_fk (id int PRIMARY KEY, p int REFERENCES self_fk(id))")
  (exec-sql db "INSERT INTO self_fk VALUES (1, 1)")
  (exec-sql db "DROP TABLE self_fk")
  (assert-true (null (find-table db "self_fk")) "self_fk dropped without CASCADE")

  (format t "PG_S203_OK~%"))
''',
            dialect="pg",
        )
        self.assertIn("PG_S203_OK", out)

    def test_pg_drop_table_fk_partition_raises_2bp01(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE droppk (a int PRIMARY KEY) PARTITION BY RANGE (a)")
  (exec-sql db "CREATE TABLE droppk1 PARTITION OF droppk FOR VALUES FROM (1) TO (10)")
  (exec-sql db "CREATE TABLE dropfk (a int REFERENCES droppk1(a))")
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE droppk1"))
                   "2BP01" "referenced partition cannot be dropped without CASCADE")
  (assert-true (find-table db "droppk1") "droppk1 still exists after 2BP01")
  (assert-true (find-table db "droppk") "droppk still exists after 2BP01")
  (exec-sql db "DROP TABLE dropfk")
  (exec-sql db "DROP TABLE droppk1")
  (assert-true (null (find-table db "droppk1")) "droppk1 dropped after dropfk removed")
  (format t "PG_PART_S203_OK~%"))
''',
            dialect="pg",
        )
        self.assertIn("PG_PART_S203_OK", out)

    def test_pg_insert_returning_alias(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE ins_alias_t (id int, val text)")
  (let ((st (first (asql.sql:parse-sql-all "INSERT INTO ins_alias_t VALUES (7, 'ok') RETURNING a.id, a.val"))))
    (setf (asql.sql:stmt-insert-alias st) "a")
    (let ((res (exec-statement-1 db st nil)))
      (assert-eq (exec-result-rows res) '((7 "ok")) "RETURNING uses stmt-insert-alias")))
  (format t "PG_INS_ALIAS_OK~%"))
''',
            dialect="pg",
        )
        self.assertIn("PG_INS_ALIAS_OK", out)

    def test_sqlite_dialect_parity(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (setf (asql-db-foreign-keys db) t)
  ;; Non-empty referenced parent in SQLite raises 23503 (not 2BP01)
  (exec-sql db "CREATE TABLE spk (id INTEGER PRIMARY KEY)")
  (exec-sql db "CREATE TABLE sfk (id INTEGER REFERENCES spk(id))")
  (exec-sql db "INSERT INTO spk VALUES (1)")
  (exec-sql db "INSERT INTO sfk VALUES (1)")
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE spk"))
                   "23503" "sqlite keeps 23503 on non-empty referenced parent")
  ;; Empty referenced parent in SQLite can still be dropped
  (exec-sql db "CREATE TABLE sempty_pk (id INTEGER PRIMARY KEY)")
  (exec-sql db "CREATE TABLE sempty_fk (id INTEGER REFERENCES sempty_pk(id))")
  (exec-sql db "DROP TABLE sempty_pk")
  (assert-true (null (find-table db "sempty_pk")) "sqlite drops empty referenced parent")
  (format t "SQLITE_S203_OK~%"))
''',
            dialect="sqlite",
        )
        self.assertIn("SQLITE_S203_OK", out)


if __name__ == "__main__":
    unittest.main()
