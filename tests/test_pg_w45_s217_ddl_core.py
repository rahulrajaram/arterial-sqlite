#!/usr/bin/env python3
"""Wave 45 S217 tests: wire INHERITS execution in src/exec/engine-ddl-core.lisp
using S214's stmt-create-table-inherits and S216's locked catalog contract:
  - (register-inherits db child-name parent-names &key temp)
  - (merge-inherited-columns db child-cols parent-tbls)
  - (cleanup-inherits-on-drop db rel-name &key temp cascade)
  - (collect-inherits-descendants db rel-name &key temp)

Covers (including all Astra blocking audit regression tests):
1. exec-create-table with INHERITS:
   - Missing parent raises 42P01; view parent raises 42809.
   - INHERITS + PARTITION BY / PARTITION OF raises sql-unsupported-error.
   - Persistent child inheriting temp parent (unqualified shadow or pg_temp.)
     raises 42P16 before merging/mutation; explicit public.p avoids shadowing.
   - Multi-parent resolution in declaration order & empty child col list.
   - merge-inherited-columns runs before PK/UNIQUE/FK/CHECK validation so
     deferred UNIQUE, FK, and (:inherited-pk ...) refs succeed.
   - Inherited single-col PK, composite PK, and mixed local+inherited PK:
     sets colinfo-primary-key / not-null / pk-ordinal, strips (:inherited-pk ...)
     from asql-table-uniques, and enforces uniqueness (23505) + NOT NULL (23502).
   - (:inherited-pk ...) missing col -> 42703, duplicate col -> 42701,
     multiple/duplicate PK -> 42P16.
   - Plain UNIQUE duplicate col -> 42701; missing col -> 42703.
   - merge-inherited-columns 42804 error leaves no table entry.
   - register-inherits failure (42P17 / 42P16) rolls back table entry atomically.
   - IF NOT EXISTS / 42P07 behavior preserved.
2. exec-drop-table with INHERITS:
   - RESTRICT drop of parent with child raises 2BP01; tables stay intact.
   - Multi-target RESTRICT failure (leaf, parent) raises 2BP01 with zero mutation
     and zero cleanup calls.
   - CASCADE drop finalizes target closure in Phase 1b and drops parent, child,
     grandchild, and views depending on descendants (no late Phase 4a expansion).
   - Explicitly listed descendants under RESTRICT succeed in BOTH target orders
     (parent, child) and (child, parent).
   - Dropping leaf child cleans up its inheritance entry with :cascade nil.
   - Phase 4a failure on second target restores snapshot and leaves all tables
     and inheritance catalog entries intact.
   - Temp child inheriting permanent parent (RESTRICT / explicit drop / CASCADE).
3. Coherent capability check:
   - Partial helper set fails explicitly with sql-unsupported-error before
     mutation on CREATE TABLE ... INHERITS and DROP TABLE.
   - Ordinary non-INHERITS tables continue cleanly when helpers are absent.
4. SQLite dialect parity (ASQL_DIALECT=sqlite): INHERITS raises
   sql-unsupported-error while plain DDL/DML remains identical.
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
(defun table-pk-spec (db tbl-name)
  (let* ((tbl (find-table-for-query db tbl-name))
         (cols (asql-table-columns tbl))
         (pks nil))
    (dotimes (i (length cols))
      (let ((c (aref cols i)))
        (when (colinfo-primary-key c)
          (push (list (colinfo-name c) (colinfo-pk-ordinal c) (not (null (colinfo-not-null c))))
                pks))))
    (sort pks #'< :key #'second)))
'''

MOCK_S214_S216 = r'''
;; Minimal faithful mock of S214 stmt-create-table-inherits and S216 catalog helpers,
;; including snapshot/restore hooks for testing Phase 4 atomicity.
(defvar *mock-inherits-map* (make-hash-table :test 'equal))   ; stmt -> parent list
(defvar *mock-parents* (make-hash-table :test 'equal))        ; (temp-p . lower-child) -> list of (temp-p . lower-parent)
(defvar *mock-children* (make-hash-table :test 'equal))       ; (temp-p . lower-parent) -> list of (temp-p . lower-child)
(defvar *mock-register-error* nil)
(defvar *mock-merge-error* nil)
(defvar *mock-cleanup-calls* nil)
(defvar *mock-cleanup-fail-on* nil)
(defvar *mock-restore-count* 0)

(setf (fdefinition 'asql.sql::stmt-create-table-inherits)
      (lambda (stmt) (gethash stmt *mock-inherits-map*)))

(defun mock-set-inherits (stmt parents)
  (setf (gethash stmt *mock-inherits-map*) parents)
  stmt)

(defun mock-copy-edge-ht (ht)
  (let ((out (make-hash-table :test 'equal)))
    (maphash (lambda (k v) (setf (gethash k out) (copy-list v))) ht)
    out))

(defun mock-resolve-parent-spec (db pname)
  (let* ((dot (position #\. pname))
         (sc (and dot (string-downcase (subseq pname 0 dot))))
         (loc (string-downcase (if dot (subseq pname (1+ dot)) pname))))
    (cond
      ((and sc (or (string= sc "temp") (string= sc "pg_temp"))) (cons t loc))
      ((and sc (or (string= sc "main") (string= sc "public"))) (cons nil loc))
      ((gethash loc (db-temp-tables db)) (cons t loc))
      (t (cons nil loc)))))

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
  (when *mock-register-error*
    (error 'sql-runtime-error :code *mock-register-error*
           :message "mock register error"))
  (let ((ckey (cons (not (null temp)) (string-downcase child-name)))
        (pkeys nil))
    (dolist (pn parent-names)
      (let ((pkey (mock-resolve-parent-spec db pn)))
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
  (when (and *mock-cleanup-fail-on* (string-equal rel-name *mock-cleanup-fail-on*))
    (error 'sql-runtime-error :code "XX000"
           :message (format nil "injected cleanup failure on ~A" rel-name)))
  (let* ((root (cons (not (null temp)) (string-downcase rel-name)))
         (direct (gethash root *mock-children*)))
    (when (and direct (not cascade))
      (error 'sql-runtime-error :code "2BP01"
             :message (format nil "cannot drop table ~A because other objects depend on it"
                              rel-name)))
    (let ((descs (if cascade
                     (collect-inherits-descendants db rel-name :temp temp)
                     nil)))
      (dolist (pk (gethash root *mock-parents*))
        (setf (gethash pk *mock-children*)
              (remove root (gethash pk *mock-children*) :test #'equal)))
      (remhash root *mock-parents*)
      (dolist (spec descs)
        (let ((dkey (cons (not (null (cdr spec))) (car spec))))
          (dolist (pk (gethash dkey *mock-parents*))
            (setf (gethash pk *mock-children*)
                  (remove dkey (gethash pk *mock-children*) :test #'equal)))
          (remhash dkey *mock-parents*)
          (remhash dkey *mock-children*)))
      (remhash root *mock-children*)
      descs)))

(let ((orig-snap (symbol-function '%type-catalog-snapshot))
      (orig-restore (symbol-function '%type-catalog-restore)))
  (setf (fdefinition '%type-catalog-snapshot)
        (lambda (db)
          (list (funcall orig-snap db)
                (mock-copy-edge-ht *mock-parents*)
                (mock-copy-edge-ht *mock-children*))))
  (setf (fdefinition '%type-catalog-restore)
        (lambda (db snap)
          (incf *mock-restore-count*)
          (funcall orig-restore db (first snap))
          (setf *mock-parents* (mock-copy-edge-ht (second snap))
                *mock-children* (mock-copy-edge-ht (third snap))))))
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
  (exec-sql db "CREATE VIEW v_base AS SELECT base1 FROM pktable_base")

  ;; 1. Missing parent raises 42P01; view parent raises 42809
  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table
         :name "bad_miss"
         :columns (list (asql.sql::make-col-def :name "x" :type "integer" :type-given t)))
        '("no_such_parent"))
       nil))
   "42P01" "missing parent table")
  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table :name "bad_view" :columns nil)
        '("v_base"))
       nil))
   "42809" "view parent table")

  ;; 2. INHERITS combined with PARTITION BY or PARTITION OF is rejected
  (assert-unsupported
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table
         :name "bad_pby"
         :columns (list (asql.sql::make-col-def :name "x" :type "integer" :type-given t))
         :partition-by '(:strategy :range :keys ("x")))
        '("pktable_base"))
       nil))
   "INHERITS + PARTITION BY rejected")
  (assert-unsupported
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table
         :name "bad_pof"
         :columns nil
         :partition-of "pktable_base"
         :partition-bound '(:kind :default))
        '("pktable_base"))
       nil))
   "INHERITS + PARTITION OF rejected")

  ;; 3. Persistent child inheriting temp parent rejected (42P16) before mutation;
  ;;    explicit public.shadow_p resolves permanent parent without shadowing.
  (exec-sql db "CREATE TABLE shadow_p (a int)")
  (exec-sql db "CREATE TEMP TABLE shadow_p (b int)")
  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table :name "bad_shadow" :columns nil)
        '("shadow_p"))
       nil))
   "42P16" "perm child inheriting unqualified temp-shadowed parent")
  (assert-true (null (find-table db "bad_shadow")) "bad_shadow not created")
  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table :name "bad_pgtemp" :columns nil)
        '("pg_temp.shadow_p"))
       nil))
   "42P16" "perm child inheriting explicit pg_temp parent")
  (exec-statement-1 db
    (mock-set-inherits
     (asql.sql::make-stmt-create-table :name "ok_public" :columns nil)
     '("public.shadow_p"))
    nil)
  (assert-eq (col-names-list db "ok_public") '("a")
             "explicit public.shadow_p bypassed temp shadow")

  ;; Temp view shadowing permanent table raises 42809 for unqualified parent name
  (exec-sql db "CREATE TABLE tv_shadow_p (a int)")
  (exec-sql db "CREATE TEMP VIEW tv_shadow_p AS SELECT 1 AS x")
  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table :name "bad_tv_shadow" :temp t :columns nil)
        '("tv_shadow_p"))
       nil))
   "42809" "temp view shadows permanent parent table")
  (assert-true (null (gethash "bad_tv_shadow" (db-temp-tables db)))
               "bad_tv_shadow not created")

  ;; 4. merge-inherited-columns with deferred UNIQUE & FK referencing inherited column base1
  (let* ((fk (asql.sql::make-fk-def :parent "other_parent" :cols '("op1")))
         (s-ok (mock-set-inherits
                (asql.sql::make-stmt-create-table
                 :name "pktable"
                 :columns (list (asql.sql::make-col-def :name "ptest1" :type "integer" :type-given t))
                 :uniques '(("base1"))
                 :foreign-keys (list (list '("base1") fk)))
                '("pktable_base"))))
    (assert-eq (exec-result-tag (exec-statement-1 db s-ok nil)) "CREATE TABLE"
               "inherits create tag")
    (assert-eq (col-names-list db "pktable") '("base1" "base2" "ptest1")
               "parent cols first then child col")
    (assert-eq (length (asql-table-checks (find-table db "pktable"))) 1
               "inherited table-level CHECK attached")
    (exec-sql db "INSERT INTO pktable VALUES (10, 'ok', 99)")
    (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pktable VALUES (-1, 'bad', 1)"))
                     "23514" "inherited CHECK enforced")
    (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pktable VALUES (10, 'dup', 2)"))
                     "23505" "deferred UNIQUE on inherited column enforced")
    (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pktable VALUES (NULL, 'null', 3)"))
                     "23502" "inherited NOT NULL enforced"))

  ;; 5. Plain UNIQUE missing col -> 42703; duplicate col -> 42701
  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table
         :name "bad_uq_miss"
         :columns (list (asql.sql::make-col-def :name "ptest1" :type "integer" :type-given t))
         :uniques '(("no_such_col")))
        '("pktable_base"))
       nil))
   "42703" "missing UNIQUE column ref")
  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table
         :name "bad_uq_dup"
         :columns (list (asql.sql::make-col-def :name "ptest1" :type "integer" :type-given t))
         :uniques '(("base1" "base1")))
        '("pktable_base"))
       nil))
   "42701" "duplicate UNIQUE column ref")
  (assert-true (null (find-table db "bad_uq_dup")) "bad_uq_dup not registered")

  ;; 6. Multi-parent INHERITS with empty child column list
  (exec-statement-1 db
    (mock-set-inherits
     (asql.sql::make-stmt-create-table :name "multi_child" :columns nil)
     '("pktable_base" "p2"))
    nil)
  (assert-eq (col-names-list db "multi_child") '("base1" "base2" "extra")
             "multi-parent merged columns")

  ;; 7. merge-inherited-columns error (42804) leaves no table entry
  (let ((*mock-merge-error* "42804"))
    (assert-sqlstate
     (lambda ()
       (exec-statement-1 db
         (mock-set-inherits
          (asql.sql::make-stmt-create-table
           :name "bad_type_child"
           :columns (list (asql.sql::make-col-def :name "base1" :type "text" :type-given t)))
          '("pktable_base"))
         nil))
     "42804" "merge type mismatch")
    (assert-true (null (find-table db "bad_type_child")) "bad_type_child not registered"))

  ;; 8. register-inherits failure rolls back perm and temp table entries atomically
  (let ((*mock-register-error* "42P17"))
    (assert-sqlstate
     (lambda ()
       (exec-statement-1 db
         (mock-set-inherits
          (asql.sql::make-stmt-create-table
           :name "cycle_child"
           :columns (list (asql.sql::make-col-def :name "z" :type "integer" :type-given t)))
          '("pktable_base"))
         nil))
     "42P17" "register-inherits failure propagated")
    (assert-true (null (find-table db "cycle_child"))
                 "cycle_child rolled back from catalog"))
  (let ((*mock-register-error* "42P16"))
    (assert-sqlstate
     (lambda ()
       (exec-statement-1 db
         (mock-set-inherits
          (asql.sql::make-stmt-create-table
           :name "tmp_child"
           :temp t
           :columns (list (asql.sql::make-col-def :name "z" :type "integer" :type-given t)))
          '("pktable_base"))
         nil))
     "42P16" "temp register-inherits failure propagated")
    (assert-true (null (gethash "tmp_child" (db-temp-tables db)))
                 "tmp_child rolled back from temp catalog"))

  ;; 9. IF NOT EXISTS / 42P07 preserved
  (assert-eq (exec-result-tag
              (exec-statement-1 db
                (mock-set-inherits
                 (asql.sql::make-stmt-create-table :name "pktable" :columns nil :if-not-exists t)
                 '("no_such_parent"))
                nil))
             "CREATE TABLE" "IF NOT EXISTS skips existing table")
  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table :name "pktable" :columns nil)
        '("pktable_base"))
       nil))
   "42P07" "existing table without IF NOT EXISTS")

  (format t "PG_S217_CREATE_OK~%"))
''',
            dialect="pg",
            prelude=MOCK_S214_S216,
        )
        self.assertIn("PG_S217_CREATE_OK", out)

    def test_pg_inherited_pk_contract(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE pkbase (base1 int, base2 text)")

  ;; 1. Single-column inherited PK: stripped from uniques, sets pk+not-null+ordinal
  (exec-statement-1 db
    (mock-set-inherits
     (asql.sql::make-stmt-create-table
      :name "pkchild_one"
      :columns (list (asql.sql::make-col-def :name "ptest1" :type "integer" :type-given t))
      :uniques '((:inherited-pk ("base1"))))
     '("pkbase"))
    nil)
  (assert-eq (table-pk-spec db "pkchild_one") '(("base1" 1 t)) "single inherited PK metadata")
  (assert-true (null (asql-table-uniques (find-table db "pkchild_one")))
               ":inherited-pk stripped from uniques")
  (exec-sql db "INSERT INTO pkchild_one VALUES (1, 'a', 10)")
  (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pkchild_one VALUES (1, 'b', 20)"))
                   "23505" "single inherited PK rejects duplicate")
  (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pkchild_one VALUES (NULL, 'c', 30)"))
                   "23502" "single inherited PK rejects NULL")

  ;; 2. Composite inherited PK (both inherited)
  (exec-statement-1 db
    (mock-set-inherits
     (asql.sql::make-stmt-create-table
      :name "pkchild_comp"
      :columns nil
      :uniques '((:inherited-pk ("base1" "base2"))))
     '("pkbase"))
    nil)
  (assert-eq (table-pk-spec db "pkchild_comp") '(("base1" 1 t) ("base2" 2 t))
             "composite inherited PK metadata")
  (assert-true (null (asql-table-uniques (find-table db "pkchild_comp")))
               "composite :inherited-pk stripped from uniques")
  (exec-sql db "INSERT INTO pkchild_comp VALUES (1, 'a')")
  (exec-sql db "INSERT INTO pkchild_comp VALUES (1, 'b')")
  (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pkchild_comp VALUES (1, 'a')"))
                   "23505" "composite inherited PK rejects duplicate pair")
  (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pkchild_comp VALUES (2, NULL)"))
                   "23502" "composite inherited PK rejects NULL second col")

  ;; 3. Mixed local + inherited PK preserving plain UNIQUE
  (exec-statement-1 db
    (mock-set-inherits
     (asql.sql::make-stmt-create-table
      :name "pkchild_mix"
      :columns (list (asql.sql::make-col-def :name "ptest1" :type "integer" :type-given t))
      :uniques '((:inherited-pk ("base1" "ptest1")) ("base2")))
     '("pkbase"))
    nil)
  (assert-eq (table-pk-spec db "pkchild_mix") '(("base1" 1 t) ("ptest1" 2 t))
             "mixed local+inherited PK metadata")
  (assert-eq (asql-table-uniques (find-table db "pkchild_mix")) '(("base2"))
             "plain UNIQUE preserved while :inherited-pk stripped")
  (exec-sql db "INSERT INTO pkchild_mix VALUES (1, 'u1', 10)")
  (assert-sqlstate (lambda () (exec-sql db "INSERT INTO pkchild_mix VALUES (2, 'u1', 20)"))
                   "23505" "preserved plain UNIQUE enforced")

  ;; 4. Validation errors on (:inherited-pk ...)
  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table
         :name "pkbad_miss"
         :columns nil
         :uniques '((:inherited-pk ("base1" "missing"))))
        '("pkbase"))
       nil))
   "42703" "inherited PK missing col")
  (assert-true (null (find-table db "pkbad_miss")) "pkbad_miss not created")

  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table
         :name "pkbad_dupcol"
         :columns nil
         :uniques '((:inherited-pk ("base1" "base1"))))
        '("pkbase"))
       nil))
   "42701" "inherited PK duplicate col")

  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table
         :name "pkbad_multi_local"
         :columns (list (asql.sql::make-col-def :name "id" :type "integer" :type-given t :primary-key t :not-null t :pk-ordinal 1))
         :uniques '((:inherited-pk ("base1"))))
        '("pkbase"))
       nil))
   "42P16" "local PK + inherited PK rejected")

  (assert-sqlstate
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table
         :name "pkbad_multi_inh"
         :columns nil
         :uniques '((:inherited-pk ("base1")) (:inherited-pk ("base2"))))
        '("pkbase"))
       nil))
   "42P16" "two inherited PK clauses rejected")

  (format t "PG_S217_INHPK_OK~%"))
''',
            dialect="pg",
            prelude=MOCK_S214_S216,
        )
        self.assertIn("PG_S217_INHPK_OK", out)

    def test_pg_exec_drop_table_inherits(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE gp (id int)")
  (exec-sql db "CREATE TABLE leaf (id int)")
  (exec-statement-1 db
    (mock-set-inherits (asql.sql::make-stmt-create-table :name "pc" :columns nil) '("gp"))
    nil)
  (exec-statement-1 db
    (mock-set-inherits (asql.sql::make-stmt-create-table :name "pgc" :columns nil) '("pc"))
    nil)
  (exec-sql db "CREATE VIEW v_pgc AS SELECT id FROM pgc")

  ;; 1. DROP parent without CASCADE raises 2BP01 and keeps everything intact
  (setf *mock-cleanup-calls* nil)
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE gp"))
                   "2BP01" "drop parent with descendants without CASCADE")
  (assert-true (null *mock-cleanup-calls*) "no cleanup mutation on RESTRICT 2BP01")
  (assert-true (not (null (find-table db "gp"))) "gp kept")
  (assert-true (not (null (find-table db "pc"))) "pc kept")
  (assert-true (not (null (find-table db "pgc"))) "pgc kept")

  ;; 2. Multi-target RESTRICT failure (leaf, gp) leaves BOTH leaf and gp untouched
  (setf *mock-cleanup-calls* nil)
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE leaf, gp"))
                   "2BP01" "multi-target RESTRICT failure")
  (assert-true (null *mock-cleanup-calls*) "zero cleanup calls on multi-target RESTRICT fail")
  (assert-true (not (null (find-table db "leaf"))) "leaf untouched")
  (assert-true (not (null (find-table db "gp"))) "gp untouched")

  ;; 3. DROP parent, pc without CASCADE still raises 2BP01 because pgc is omitted
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE gp, pc"))
                   "2BP01" "partial drop omitting grandchild")
  (assert-true (not (null (find-table db "gp"))) "gp still kept")

  ;; 4. Phase 4a failure on second target rolls back catalog snapshot and tables
  (let ((*mock-cleanup-fail-on* "pc")
        (before-restores *mock-restore-count*))
    (assert-sqlstate (lambda () (exec-sql db "DROP TABLE gp CASCADE"))
                     "XX000" "injected Phase 4a failure propagated")
    (assert-true (> *mock-restore-count* before-restores) "type/inherits snapshot restored")
    (assert-true (not (null (find-table db "gp"))) "gp still present after rollback")
    (assert-true (not (null (find-table db "pc"))) "pc still present after rollback")
    (assert-true (not (null (find-table db "pgc"))) "pgc still present after rollback")
    (assert-true (not (null (gethash "v_pgc" (db-main-views db)))) "v_pgc still present")
    (assert-true (not (null (collect-inherits-descendants db "gp" :temp nil)))
                 "gp inheritance edges restored after Phase 4a rollback"))

  ;; 5. DROP parent CASCADE drops parent, child, grandchild, and view on grandchild
  (exec-sql db "DROP TABLE gp CASCADE")
  (assert-true (null (find-table db "gp")) "gp dropped")
  (assert-true (null (find-table db "pc")) "pc dropped")
  (assert-true (null (find-table db "pgc")) "pgc dropped")
  (assert-true (null (gethash "v_pgc" (db-main-views db))) "v_pgc dropped via CASCADE")

  ;; 6. Explicitly listed descendants under RESTRICT succeed in BOTH target orders
  (exec-sql db "CREATE TABLE p2 (id int)")
  (exec-statement-1 db
    (mock-set-inherits (asql.sql::make-stmt-create-table :name "c2" :columns nil) '("p2"))
    nil)
  (exec-sql db "DROP TABLE p2, c2")
  (assert-true (null (find-table db "p2")) "p2 dropped (parent first)")
  (assert-true (null (find-table db "c2")) "c2 dropped (parent first)")

  (exec-sql db "CREATE TABLE p3 (id int)")
  (exec-statement-1 db
    (mock-set-inherits (asql.sql::make-stmt-create-table :name "c3" :columns nil) '("p3"))
    nil)
  (exec-sql db "DROP TABLE c3, p3")
  (assert-true (null (find-table db "p3")) "p3 dropped (child first)")
  (assert-true (null (find-table db "c3")) "c3 dropped (child first)")

  ;; 7. Dropping leaf child cleans up entry with :cascade nil and keeps parent
  (exec-sql db "CREATE TABLE p4 (id int)")
  (exec-statement-1 db
    (mock-set-inherits (asql.sql::make-stmt-create-table :name "c4" :columns nil) '("p4"))
    nil)
  (setf *mock-cleanup-calls* nil)
  (exec-sql db "DROP TABLE c4")
  (assert-true (null (find-table db "c4")) "c4 dropped")
  (assert-true (not (null (find-table db "p4"))) "p4 kept")
  (assert-true (equal (first *mock-cleanup-calls*) '("c4" nil nil))
               "leaf drop called cleanup-inherits-on-drop with :cascade nil")
  (exec-sql db "DROP TABLE p4")
  (assert-true (null (find-table db "p4")) "p4 dropped after child dropped")

  ;; 8. Temp child inheriting permanent parent (RESTRICT, explicit drop, CASCADE)
  (exec-sql db "CREATE TABLE p5 (id int)")
  (exec-statement-1 db
    (mock-set-inherits
     (asql.sql::make-stmt-create-table :name "tc5" :temp t :columns nil)
     '("public.p5"))
    nil)
  (assert-sqlstate (lambda () (exec-sql db "DROP TABLE p5"))
                   "2BP01" "perm parent with temp child requires CASCADE")
  (exec-sql db "DROP TABLE p5 CASCADE")
  (assert-true (null (find-table db "p5")) "p5 dropped")
  (assert-true (null (gethash "tc5" (db-temp-tables db))) "tc5 dropped via CASCADE")

  ;; 9. Partial helper set fails explicitly before mutation
  (fmakunbound 'collect-inherits-descendants)
  (assert-unsupported (lambda () (exec-sql db "DROP TABLE leaf"))
                      "DROP fails explicitly on partial inheritance helpers")
  (assert-true (not (null (find-table db "leaf"))) "leaf preserved on partial helper error")
  (assert-unsupported
   (lambda ()
     (exec-statement-1 db
       (mock-set-inherits
        (asql.sql::make-stmt-create-table :name "part_fail" :columns nil)
        '("leaf"))
       nil))
   "CREATE INHERITS fails explicitly on partial inheritance helpers")
  (assert-true (null (find-table db "part_fail")) "part_fail not created")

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
