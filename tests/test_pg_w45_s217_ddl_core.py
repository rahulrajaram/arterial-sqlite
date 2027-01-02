#!/usr/bin/env python3
"""Wave 45 S217 tests: wire INHERITS execution in src/exec/engine-ddl-core.lisp
using S214's stmt-create-table-inherits and S216's locked catalog contract:
  - (register-inherits db child-name parent-names &key temp)
  - (merge-inherited-columns db child-cols parent-tbls)
  - (cleanup-inherits-on-drop db rel-name &key temp cascade)
  - (collect-inherits-descendants db rel-name &key temp)

Covers:
1. exec-create-table with INHERITS:
   - Missing parent raises 42P01.
   - Multi-parent resolution in declaration order.
   - merge-inherited-columns runs before PK/UNIQUE/FK/CHECK validation so
     deferred UNIQUE and FOREIGN KEY refs on inherited columns succeed.
   - Invalid deferred UNIQUE ref against merged columns raises 42703.
   - merge-inherited-columns 42804 error leaves no table entry.
   - register-inherits failure (42P17 / 42P16) rolls back table entry atomically.
   - Empty child column list INHERITS works cleanly.
   - IF NOT EXISTS / 42P07 behavior preserved.
2. exec-drop-table with INHERITS:
   - RESTRICT drop of parent with child raises 2BP01; tables stay intact.
   - CASCADE drop of parent drops all descendants (including grandchild) and
     views depending on descendants.
   - Explicit DROP TABLE parent, child (RESTRICT) succeeds when all descendants
     are listed.
   - Dropping leaf child cleans up its inheritance entry without affecting parent.
   - Fallback when only cleanup-inherits-on-drop is fboundp (without
     collect-inherits-descendants): RESTRICT raises 2BP01 intact; CASCADE drops.
3. Unmocked fboundp guards + SQLite dialect parity (ASQL_DIALECT=sqlite) where
   INHERITS raises sql-unsupported-error.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg", prelude: str = "") -> str:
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
        f'{prelude}\n'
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
(defun assert-unsupported (fn msg)
  (handler-case
      (progn (funcall fn) (error "ASSERT-UNSUPPORTED failed (~A): no error raised" msg))
    (sql-unsupported-error () t)))
(defun parse-one (sql)
  (first (asql.sql:parse-sql-all sql)))
(defun exec-sql (db sql)
  (exec-statement-1 db (parse-one sql) nil))
(defun col-names-list (db tbl-name)
  (let ((tbl (find-table-for-query db tbl-name)))
    (coerce (table-col-name-vec tbl) 'list)))
'''

MOCK_S214_S216 = '''
;; Minimal faithful mock of S214 stmt-create-table-inherits and S216 catalog helpers.
(defvar *mock-inherits-map* (make-hash-table :test 'equal))   ; stmt -> parent list
(defvar *mock-parents* (make-hash-table :test 'equal))        ; (temp-p . lower-child) -> list of (temp-p . lower-parent)
(defvar *mock-children* (make-hash-table :test 'equal))       ; (temp-p . lower-parent) -> list of (temp-p . lower-child)
(defvar *mock-register-error* nil)
(defvar *mock-merge-error* nil)
(defvar *mock-cleanup-calls* nil)

(setf (fdefinition 'asql.sql::stmt-create-table-inherits)
      (lambda (stmt) (gethash stmt *mock-inherits-map*)))

(defun mock-set-inherits (stmt parents)
  (setf (gethash stmt *mock-inherits-map*) parents)
  stmt)

(defun merge-inherited-columns (db child-cols parent-tbls)
  (declare (ignore db))
  (when *mock-merge-error*
    (error 'sql-runtime-error :code *mock-merge-error*
           :message "mock merge error"))
  (let ((c-list (if (vectorp child-cols) (coerce child-cols 'list) child-cols))
        (merged nil)
        (seen (make-hash-table :test 'equal))
        (checks nil))
    (dolist (pt parent-tbls)
      (let ((pcols (asql-table-columns pt)))
        (dotimes (i (length pcols))
          (let* ((pc (copy-colinfo (aref pcols i)))
                 (cn (colinfo-name pc)))
            (if (gethash cn seen)
                (let ((prev (gethash cn seen)))
                  (setf (colinfo-not-null prev)
                        (or (colinfo-not-null prev) (colinfo-not-null pc))))
                (progn
                  (setf (gethash cn seen) pc)
                  (push pc merged))))))
      (dolist (ck (asql-table-checks pt))
        (push ck checks)))
    (dolist (cc c-list)
      (let ((cn (colinfo-name cc)))
        (if (gethash cn seen)
            (let ((prev (gethash cn seen)))
              (setf (colinfo-not-null prev)
                    (or (colinfo-not-null prev) (colinfo-not-null cc)))
              (when (and (null (colinfo-default prev)) (colinfo-default cc))
                (setf (colinfo-default prev) (colinfo-default cc))))
            (let ((copy (copy-colinfo cc)))
              (setf (gethash cn seen) copy)
              (push copy merged)))))
    (values (nreverse merged) (nreverse checks))))

(defun register-inherits (db child-name parent-names &key temp)
  (declare (ignore db))
  (when *mock-register-error*
    (error 'sql-runtime-error :code *mock-register-error*
           :message "mock register error"))
  (let ((ckey (cons (not (null temp)) (string-downcase child-name)))
        (pkeys nil))
    (dolist (pn parent-names)
      (let ((pkey (cons (not (null temp)) (string-downcase pn))))
        (push pkey pkeys)
        (pushnew ckey (gethash pkey *mock-children*) :test #'equal)))
    (setf (gethash ckey *mock-parents*) (nreverse pkeys))
    t))

(defun collect-inherits-descendants (db rel-name &key temp)
  (declare (ignore db))
  (let ((root (cons (not (null temp)) (string-downcase rel-name)))
        (visited (make-hash-table :test 'equal))
        (out nil))
    (labels ((dfs (node)
               (dolist (ch (gethash node *mock-children*))
                 (unless (or (equal ch root) (gethash ch visited))
                   (setf (gethash ch visited) t)
                   (push (cons (cdr ch) (car ch)) out)
                   (dfs ch)))))
      (dfs root))
    (nreverse out)))

(defun cleanup-inherits-on-drop (db rel-name &key temp cascade)
  (push (list rel-name (not (null temp)) (not (null cascade))) *mock-cleanup-calls*)
  (let* ((root (cons (not (null temp)) (string-downcase rel-name)))
         (direct (gethash root *mock-children*)))
    (when (and direct (not cascade))
      (error 'sql-runtime-error :code "2BP01"
             :message (format nil "cannot drop table ~A because other objects depend on it"
                              rel-name)))
    (let ((descs (if cascade
                     (collect-inherits-descendants db rel-name :temp temp)
                     nil)))
      ;; Detach root from its parents
      (dolist (pk (gethash root *mock-parents*))
        (setf (gethash pk *mock-children*)
              (remove root (gethash pk *mock-children*) :test #'equal)))
      (remhash root *mock-parents*)
      ;; Remove descendants if cascading
      (dolist (spec descs)
        (let ((dkey (cons (not (null (cdr spec))) (car spec))))
          (dolist (pk (gethash dkey *mock-parents*))
            (setf (gethash pk *mock-children*)
                  (remove dkey (gethash pk *mock-children*) :test #'equal)))
          (remhash dkey *mock-parents*)
          (remhash dkey *mock-children*)))
      (remhash root *mock-children*)
      descs)))
'''


class TestPgW45S217DdlCore(unittest.TestCase):
    def test_pg_exec_create_table_inherits_and_rollback(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE pktable_base (base1 int NOT NULL, base2 text, CHECK (base1 > 0))")
  (exec-sql db "CREATE TABLE other_parent (op1 int PRIMARY KEY)")
  (exec-sql db "INSERT INTO other_parent VALUES (10)")
  (exec-sql db "CREATE TABLE p2 (extra text)")

  ;; 1. Missing parent raises 42P01
  (let ((s-miss (mock-set-inherits
                 (asql.sql::make-stmt-create-table
                  :name "bad_miss"
                  :columns (list (asql.sql::make-col-def :name "x" :type "integer" :type-given t)))
                 '("no_such_parent"))))
    (assert-sqlstate (lambda () (exec-statement-1 db s-miss nil))
                     "42P01" "missing parent table"))

  ;; 2. merge-inherited-columns with deferred UNIQUE & FK referencing inherited column base1
  (let* ((fk (asql.sql::make-fk-def :parent "other_parent" :cols '("op1")))
         (s-ok (mock-set-inherits
                (asql.sql::make-stmt-create-table
                 :name "pktable"
                 :columns (list (asql.sql::make-col-def :name "ptest1" :type "integer" :type-given t))
                 :uniques '(("base1"))
                 :foreign-keys (list (list '("base1") fk)))
                '("pktable_base"))))
    (let ((res (exec-statement-1 db s-ok nil)))
      (assert-eq (exec-result-tag res) "CREATE TABLE" "inherits create tag"))
    (assert-eq (col-names-list db "pktable") '("base1" "base2" "ptest1")
               "parent cols first then child col")
    (assert-eq (length (asql-table-checks (find-table db "pktable"))) 1
               "inherited table-level CHECK attached")
    ;; Valid insert works; CHECK and UNIQUE enforced on inherited column base1
    (exec-sql db "INSERT INTO pktable VALUES (10, 'ok', 99)")
    (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pktable VALUES (-1, 'bad', 1)"))
                     "23514" "inherited CHECK enforced")
    (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pktable VALUES (10, 'dup', 2)"))
                     "23505" "deferred UNIQUE on inherited column enforced")
    (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pktable VALUES (NULL, 'null', 3)"))
                     "23502" "inherited NOT NULL enforced"))

  ;; 3. Invalid deferred UNIQUE column name against merged columns raises 42703
  (let ((s-bad-uq (mock-set-inherits
                   (asql.sql::make-stmt-create-table
                    :name "bad_uq"
                    :columns (list (asql.sql::make-col-def :name "ptest1" :type "integer" :type-given t))
                    :uniques '(("no_such_col")))
                   '("pktable_base"))))
    (assert-sqlstate (lambda () (exec-statement-1 db s-bad-uq nil))
                     "42703" "invalid UNIQUE column ref on inherited table")
    (assert-true (null (find-table db "bad_uq")) "bad_uq not registered"))

  ;; 4. Multi-parent INHERITS with empty child column list
  (let ((s-multi (mock-set-inherits
                  (asql.sql::make-stmt-create-table :name "multi_child" :columns nil)
                  '("pktable_base" "p2"))))
    (exec-statement-1 db s-multi nil)
    (assert-eq (col-names-list db "multi_child") '("base1" "base2" "extra")
               "multi-parent merged columns"))

  ;; 5. merge-inherited-columns error (42804) leaves no table entry
  (let ((*mock-merge-error* "42804")
        (s-bad-type (mock-set-inherits
                     (asql.sql::make-stmt-create-table
                      :name "bad_type_child"
                      :columns (list (asql.sql::make-col-def :name "base1" :type "text" :type-given t)))
                     '("pktable_base"))))
    (assert-sqlstate (lambda () (exec-statement-1 db s-bad-type nil))
                     "42804" "merge type mismatch")
    (assert-true (null (find-table db "bad_type_child")) "bad_type_child not registered"))

  ;; 6. register-inherits failure (42P17) rolls back permanent table entry atomically
  (let ((*mock-register-error* "42P17")
        (s-cycle (mock-set-inherits
                  (asql.sql::make-stmt-create-table
                   :name "cycle_child"
                   :columns (list (asql.sql::make-col-def :name "z" :type "integer" :type-given t)))
                  '("pktable_base"))))
    (assert-sqlstate (lambda () (exec-statement-1 db s-cycle nil))
                     "42P17" "register-inherits failure propagated")
    (assert-true (null (find-table db "cycle_child"))
                 "cycle_child rolled back from catalog"))

  ;; 7. register-inherits failure (42P16) rolls back TEMP table entry atomically
  (let ((*mock-register-error* "42P16")
        (s-temp-fail (mock-set-inherits
                      (asql.sql::make-stmt-create-table
                       :name "tmp_child"
                       :temp t
                       :columns (list (asql.sql::make-col-def :name "z" :type "integer" :type-given t)))
                      '("pktable_base"))))
    (assert-sqlstate (lambda () (exec-statement-1 db s-temp-fail nil))
                     "42P16" "temp register-inherits failure propagated")
    (assert-true (null (gethash "tmp_child" (db-temp-tables db)))
                 "tmp_child rolled back from temp catalog"))

  ;; 8. IF NOT EXISTS / 42P07 preserved
  (let ((s-dup (mock-set-inherits
                (asql.sql::make-stmt-create-table :name "pktable" :columns nil :if-not-exists t)
                '("no_such_parent"))))
    (assert-eq (exec-result-tag (exec-statement-1 db s-dup nil)) "CREATE TABLE"
               "IF NOT EXISTS skips existing table"))
  (let ((s-dup-err (mock-set-inherits
                    (asql.sql::make-stmt-create-table :name "pktable" :columns nil)
                    '("pktable_base"))))
    (assert-sqlstate (lambda () (exec-statement-1 db s-dup-err nil))
                     "42P07" "existing table without IF NOT EXISTS"))

  (format t "PG_S217_CREATE_OK~%"))
''',
            dialect="pg",
            prelude=MOCK_S214_S216,
        )
        self.assertIn("PG_S217_CREATE_OK", out)

    def test_pg_exec_drop_table_inherits(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE gp (id int)")
  (exec-statement-1 db
    (mock-set-inherits (asql.sql::make-stmt-create-table :name "pc" :columns nil) '("gp"))
    nil)
  (exec-statement-1 db
    (mock-set-inherits (asql.sql::make-stmt-create-table :name "pgc" :columns nil) '("pc"))
    nil)
  (exec-sql db "CREATE VIEW v_pgc AS SELECT id FROM pgc")

  ;; 1. DROP parent without CASCADE raises 2BP01 and keeps everything intact
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE gp"))
                   "2BP01" "drop parent with descendants without CASCADE")
  (assert-true (not (null (find-table db "gp"))) "gp kept")
  (assert-true (not (null (find-table db "pc"))) "pc kept")
  (assert-true (not (null (find-table db "pgc"))) "pgc kept")

  ;; 2. DROP parent, pc without CASCADE still raises 2BP01 because pgc is omitted
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE gp, pc"))
                   "2BP01" "partial drop omitting grandchild")
  (assert-true (not (null (find-table db "gp"))) "gp still kept")

  ;; 3. DROP parent CASCADE drops parent, child, grandchild, and view on grandchild
  (exec-sql db "DROP TABLE gp CASCADE")
  (assert-true (null (find-table db "gp")) "gp dropped")
  (assert-true (null (find-table db "pc")) "pc dropped")
  (assert-true (null (find-table db "pgc")) "pgc dropped")
  (assert-true (null (gethash "v_pgc" (db-main-views db))) "v_pgc dropped via CASCADE")

  ;; 4. Explicit DROP TABLE p2, c2 (RESTRICT) succeeds when all descendants are listed
  (exec-sql db "CREATE TABLE p2 (id int)")
  (exec-statement-1 db
    (mock-set-inherits (asql.sql::make-stmt-create-table :name "c2" :columns nil) '("p2"))
    nil)
  (exec-sql db "DROP TABLE p2, c2")
  (assert-true (null (find-table db "p2")) "p2 dropped")
  (assert-true (null (find-table db "c2")) "c2 dropped")

  ;; 5. Dropping leaf child cleans up entry with :cascade nil and keeps parent
  (exec-sql db "CREATE TABLE p3 (id int)")
  (exec-statement-1 db
    (mock-set-inherits (asql.sql::make-stmt-create-table :name "c3" :columns nil) '("p3"))
    nil)
  (setf *mock-cleanup-calls* nil)
  (exec-sql db "DROP TABLE c3")
  (assert-true (null (find-table db "c3")) "c3 dropped")
  (assert-true (not (null (find-table db "p3"))) "p3 kept")
  (assert-true (equal (first *mock-cleanup-calls*) '("c3" nil nil))
               "leaf drop called cleanup-inherits-on-drop with :cascade nil")
  ;; Now p3 has no children and can be dropped without CASCADE
  (exec-sql db "DROP TABLE p3")
  (assert-true (null (find-table db "p3")) "p3 dropped cleanly after child dropped")

  ;; 6. Fallback when collect-inherits-descendants is NOT fboundp
  (exec-sql db "CREATE TABLE p4 (id int)")
  (exec-statement-1 db
    (mock-set-inherits (asql.sql::make-stmt-create-table :name "c4" :columns nil) '("p4"))
    nil)
  (fmakunbound 'collect-inherits-descendants)
  ;; Re-install cleanup helper without calling collect-inherits-descendants
  (let ((saved-children (gethash (cons nil "p4") *mock-children*)))
    (setf (fdefinition 'cleanup-inherits-on-drop)
          (lambda (db rel-name &key temp cascade)
            (declare (ignore db temp))
            (when (and (string-equal rel-name "p4") saved-children)
              (if cascade
                  (progn
                    (setf saved-children nil)
                    '(("c4" . nil)))
                  (error 'sql-runtime-error :code "2BP01"
                         :message "cannot drop p4"))))))
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE p4"))
                   "2BP01" "fallback RESTRICT raises 2BP01")
  (assert-true (not (null (find-table db "p4"))) "p4 untouched on fallback 2BP01")
  (assert-true (not (null (find-table db "c4"))) "c4 untouched on fallback 2BP01")
  (exec-sql db "DROP TABLE p4 CASCADE")
  (assert-true (null (find-table db "p4")) "p4 dropped on fallback CASCADE")
  (assert-true (null (find-table db "c4")) "c4 dropped on fallback CASCADE")

  (format t "PG_S217_DROP_OK~%"))
''',
            dialect="pg",
            prelude=MOCK_S214_S216,
        )
        self.assertIn("PG_S217_DROP_OK", out)

    def test_unmocked_guards_and_sqlite_parity(self):
        pg_out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE plain_pg (id int PRIMARY KEY, v text)")
  (exec-sql db "INSERT INTO plain_pg VALUES (1, 'a')")
  (assert-eq (exec-result-rows (exec-sql db "SELECT id, v FROM plain_pg"))
             '((1 "a")) "plain pg create/select")
  (exec-sql db "DROP TABLE plain_pg")
  (assert-true (null (find-table db "plain_pg")) "plain pg drop")
  (format t "PG_S217_GUARD_OK~%"))
''',
            dialect="pg",
        )
        self.assertIn("PG_S217_GUARD_OK", pg_out)

        sq_out = _run_lisp(
            HELPERS
            + '''
;; Install only S214 accessor to confirm SQLite rejects INHERITS with sql-unsupported-error
(setf (fdefinition 'asql.sql::stmt-create-table-inherits)
      (lambda (stmt)
        (when (string= (stmt-create-table-name stmt) "inh_sq")
          '("base_sq"))))
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE base_sq (id INTEGER PRIMARY KEY, v TEXT)")
  (exec-sql db "INSERT INTO base_sq VALUES (1, 'ok')")
  (assert-unsupported
   (lambda ()
     (exec-statement-1 db
                       (asql.sql::make-stmt-create-table
                        :name "inh_sq"
                        :columns (list (asql.sql::make-col-def :name "x" :type "INTEGER" :type-given t)))
                       nil))
   "SQLite rejects INHERITS")
  (assert-eq (exec-result-rows (exec-sql db "SELECT id, v FROM base_sq"))
             '((1 "ok")) "SQLite parity preserved")
  (exec-sql db "DROP TABLE base_sq")
  (assert-true (null (find-table db "base_sq")) "SQLite drop parity")
  (format t "SQLITE_S217_OK~%"))
''',
            dialect="sqlite",
        )
        self.assertIn("SQLITE_S217_OK", sq_out)


if __name__ == "__main__":
    unittest.main()
