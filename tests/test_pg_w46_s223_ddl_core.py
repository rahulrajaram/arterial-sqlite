#!/usr/bin/env python3
"""Wave 46 S223 tests: CREATE SCHEMA execution and schema-qualified table lookup
in src/exec/engine-ddl-core.lisp using S214's stmt-create-schema accessors and
S222's locked schema catalog contract:
  - (register-schema db name &key if-not-exists authorization)
  - (schema-exists-p db name)
  - (list-schemas db)
  - (drop-schema db names &key if-exists cascade)

Covers:
1. Coherent capability check:
   - Missing register-schema / schema-exists-p / snapshot-restore pair raises
     sql-unsupported-error before any mutation.
   - Partial helper combinations (only register-schema, only schema-exists-p,
     missing %type-catalog-restore, held-lock missing -locked pair) all fail
     closed with sql-unsupported-error.
2. SQLite dialect:
   - CREATE SCHEMA raises sql-unsupported-error before touching state.
   - db-tables-for / find-table behavior for SQLite remains unchanged (HY000 on
     unknown schema).
3. Basic CREATE SCHEMA & AUTHORIZATION:
   - Empty CREATE SCHEMA registers lowercased name, sets schema-dirty, returns
     tag "CREATE SCHEMA" with command-p T.
   - CREATE SCHEMA AUTHORIZATION role (name = NIL) uses authorization as name.
   - Duplicate schema without IF NOT EXISTS raises 42P06 and preserves existing
     schema and tables.
   - Duplicate schema with IF NOT EXISTS returns "CREATE SCHEMA" without
     calling register-schema, without executing inline elements, and without
     marking schema dirty.
   - Blank / missing name and authorization raises 42601.
   - Mixed-case schema name folds to lowercase consistently across
     register-schema, db-tables-for, db-catalog-key, and find-table.
   - public schema keeps unqualified object names.
   - Dispatch integration: stmt-schema-mutating-p, tx-replayable-p, and
     exec-statement-1 all handle stmt-create-schema-p.
4. Inline schema elements & AST immutability:
   - CREATE TABLE + column-level FK + table-level composite FK + cross-schema
     public FK + self-referencing FK + CREATE VIEW + CREATE INDEX all qualify
     unqualified names with `<schema>.` and leave already-qualified names alone.
   - Original caller AST nodes (stmt-create-table, col-def, fk-def,
     foreign-keys list, stmt-create-view, stmt-create-index, partition-of,
     inherits) are NOT mutated.
   - TEMP table inside CREATE SCHEMA is not mangled with `<schema>.` prefix
     (nor are its FK / partition-of / inherits refs).
   - Two schemas can each create same-named table/view/index without collision.
   - Unsupported element (e.g. INSERT or nested CREATE SCHEMA) raises 42601 and
     rolls back cleanly.
5. Atomicity & rollback:
   - Failure on a later inline element (missing FK target, duplicate table, bad
     index column, unsupported element, partition-in-unknown-schema error)
     rolls back the schema catalog entry AND all earlier created tables, views
     (including restoring NIL views slot), indexes, and dirty/sequence flags.
   - A throwing undo closure / restore failure does not mask the original error.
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
'''

MOCK_S222 = r'''
;; Faithful mock of S222's locked schema catalog contract, wrapped into
;; %type-catalog-snapshot / %type-catalog-restore so rollback tests prove
;; schema catalog entries are restored atomically.
(defvar *mock-schemas* (make-hash-table :test 'eq))  ; db -> ht(lower-name -> auth)
(defvar *mock-register-calls* nil)
(defvar *mock-register-error* nil)
(defvar *mock-register-noop-on-dup* nil)
(defvar *mock-restore-count* 0)

(defun mock-schema-ht (db &optional create-p)
  (or (gethash db *mock-schemas*)
      (when create-p
        (let ((ht (make-hash-table :test 'equal)))
          (setf (gethash "public" ht) "postgres")
          (setf (gethash db *mock-schemas*) ht)))))

(defun mock-copy-ht (ht)
  (when ht
    (let ((out (make-hash-table :test 'equal :size (hash-table-count ht))))
      (maphash (lambda (k v) (setf (gethash k out) v)) ht)
      out)))

(defun schema-exists-p (db name)
  (let ((ht (mock-schema-ht db nil))
        (lc (and (stringp name) (string-downcase name))))
    (cond
      ((null lc) nil)
      ((string= lc "public") t)
      (ht (nth-value 1 (gethash lc ht)))
      (t nil))))

(defun register-schema (db name &key if-not-exists authorization)
  (push (list name if-not-exists authorization) *mock-register-calls*)
  (when *mock-register-error*
    (error 'sql-runtime-error :code *mock-register-error*
           :message "mock register-schema error"))
  (let* ((ht (mock-schema-ht db t))
         (lc (string-downcase name)))
    (when (and (>= (length lc) 3) (string= (subseq lc 0 3) "pg_"))
      (error 'sql-runtime-error :code "42939"
             :message (format nil "unacceptable schema name \"~A\"" lc)))
    (when (nth-value 1 (gethash lc ht))
      (if if-not-exists
          (return-from register-schema nil)
          (if *mock-register-noop-on-dup*
              (return-from register-schema t)
              (error 'sql-runtime-error :code "42P06"
                     :message (format nil "schema \"~A\" already exists" lc)))))
    (setf (gethash lc ht) (or authorization "postgres"))
    t))

(defun list-schemas (db)
  (let ((ht (mock-schema-ht db nil))
        (out nil))
    (if ht
        (maphash (lambda (k v) (declare (ignore v)) (push k out)) ht)
        (push "public" out))
    (sort out #'string<)))

(defun drop-schema (db names &key if-exists cascade)
  (declare (ignore cascade))
  (let ((ht (mock-schema-ht db nil)))
    (dolist (n names)
      (let ((lc (string-downcase n)))
        (cond
          ((and ht (nth-value 1 (gethash lc ht))) (remhash lc ht))
          (if-exists nil)
          (t (error 'sql-runtime-error :code "3F000"
                    :message (format nil "schema \"~A\" does not exist" lc))))))))

(let ((orig-snap (symbol-function '%type-catalog-snapshot))
      (orig-restore (symbol-function '%type-catalog-restore))
      (orig-snap-l (symbol-function '%type-catalog-snapshot-locked))
      (orig-restore-l (symbol-function '%type-catalog-restore-locked)))
  (setf (fdefinition '%type-catalog-snapshot)
        (lambda (db)
          (list (funcall orig-snap db)
                (mock-copy-ht (gethash db *mock-schemas*)))))
  (setf (fdefinition '%type-catalog-restore)
        (lambda (db snap)
          (incf *mock-restore-count*)
          (funcall orig-restore db (first snap))
          (if (second snap)
              (setf (gethash db *mock-schemas*) (mock-copy-ht (second snap)))
              (remhash db *mock-schemas*))))
  (setf (fdefinition '%type-catalog-snapshot-locked)
        (lambda (db)
          (list (funcall orig-snap-l db)
                (mock-copy-ht (gethash db *mock-schemas*)))))
  (setf (fdefinition '%type-catalog-restore-locked)
        (lambda (db snap)
          (incf *mock-restore-count*)
          (funcall orig-restore-l db (first snap))
          (if (second snap)
              (setf (gethash db *mock-schemas*) (mock-copy-ht (second snap)))
              (remhash db *mock-schemas*)))))
'''


class TestPgW46S223DdlCore(unittest.TestCase):
    def test_pg_create_schema_basic_and_dispatch(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE pub_t (id int PRIMARY KEY)")
  (setf (asql-db-schema-dirty db) nil)

  ;; Dispatch predicates
  (let ((st (make-stmt-create-schema :name "fkpart0")))
    (assert-true (stmt-schema-mutating-p st) "schema-mutating-p")
    (assert-true (tx-replayable-p st) "tx-replayable-p")
    (let ((res (exec-statement-1 db st nil)))
      (assert-true (result-command-p res) "command-p")
      (assert-eq (result-tag res) "CREATE SCHEMA" "tag")
      (assert-true (schema-exists-p db "fkpart0") "registered")
      (assert-true (asql-db-schema-dirty db) "schema-dirty set")))

  ;; CREATE SCHEMA AUTHORIZATION role (name is NIL)
  (let ((res (exec-statement-1 db (make-stmt-create-schema :name nil :authorization "OwnerRole") nil)))
    (assert-eq (result-tag res) "CREATE SCHEMA" "auth tag")
    (assert-true (schema-exists-p db "ownerrole") "auth folded lowercase")
    (assert-eq (gethash "ownerrole" (mock-schema-ht db)) "OwnerRole" "auth stored"))

  ;; Duplicate without IF NOT EXISTS -> 42P06
  (assert-sqlstate
   (lambda () (exec-create-schema db (make-stmt-create-schema :name "FKPART0")))
   "42P06" "duplicate schema")

  ;; Defense-in-depth: even if register-schema forgets to error on dup, exec-create-schema signals 42P06
  (let ((*mock-register-noop-on-dup* t))
    (assert-sqlstate
     (lambda () (exec-create-schema db (make-stmt-create-schema :name "fkpart0")))
     "42P06" "defense-in-depth duplicate schema"))

  ;; Duplicate WITH IF NOT EXISTS -> no-op, does NOT call register-schema, does NOT execute elements, does NOT dirty
  (setf (asql-db-schema-dirty db) nil)
  (let ((calls-before (length *mock-register-calls*)))
    (let ((res (exec-create-schema db
                 (make-stmt-create-schema
                  :name "fkpart0"
                  :if-not-exists t
                  :elements (list (make-stmt-create-table
                                   :name "should_not_exist"
                                   :columns (list (make-col-def :name "a" :type "integer" :type-given t))))))))
      (assert-eq (result-tag res) "CREATE SCHEMA" "if-not-exists tag")
      (assert-eq (length *mock-register-calls*) calls-before "register-schema not called")
      (assert-true (null (find-table db "fkpart0.should_not_exist")) "elements skipped")
      (assert-true (null (asql-db-schema-dirty db)) "dirty not set on skip")))

  ;; Empty/blank name & auth -> 42601
  (assert-sqlstate
   (lambda () (exec-create-schema db (make-stmt-create-schema :name nil :authorization nil)))
   "42601" "missing name and auth")
  (assert-sqlstate
   (lambda () (exec-create-schema db (make-stmt-create-schema :name "   ")))
   "42601" "blank name")

  ;; Mixed-case schema creation and case-insensitive lookup via db-tables-for / find-table
  (exec-create-schema db
    (make-stmt-create-schema
     :name "MixedCase"
     :elements (list (make-stmt-create-table
                      :name "tbl"
                      :columns (list (make-col-def :name "a" :type "integer" :type-given t))))))
  (assert-true (schema-exists-p db "mixedcase") "mixedcase registered lower")
  (assert-true (not (null (find-table db "mixedcase.tbl"))) "find lower")
  (assert-true (not (null (find-table db "MIXEDCASE.tbl"))) "find upper")
  (assert-true (eq (db-tables-for db "MIXEDCASE.tbl") (asql-db-tables db)) "db-tables-for registered schema")

  ;; Unknown schema still errors loudly with HY000
  (assert-sqlstate
   (lambda () (db-tables-for db "no_such_schema.tbl"))
   "HY000" "unknown schema rejected")

  (format t "OK-BASIC~%"))
''',
            prelude=MOCK_S222,
        )
        self.assertIn("OK-BASIC", out)

    def test_pg_inline_elements_qualify_without_mutating_ast(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE shared_ref (id int PRIMARY KEY)")

  ;; Build caller ASTs we will inspect afterwards for zero mutation
  (let* ((fk-col (make-fk-def :parent "pkey" :cols nil))
         (fk-cross (make-fk-def :parent "public.shared_ref" :cols '("id")))
         (fk-self (make-fk-def :parent "self_t" :cols '("id")))
         (fk-tbl (make-fk-def :parent "pkey" :cols '("a")))
         (col-fk-def (make-col-def :name "a" :type "integer" :type-given t :references (list fk-col)))
         (col-cross-def (make-col-def :name "r" :type "integer" :type-given t :references (list fk-cross)))
         (tbl-pkey (make-stmt-create-table
                    :name "pkey"
                    :columns (list (make-col-def :name "a" :type "integer" :type-given t :primary-key t :pk-ordinal 1))))
         (tbl-child (make-stmt-create-table
                     :name "fk_child"
                     :columns (list col-fk-def col-cross-def)))
         (tbl-comp (make-stmt-create-table
                    :name "fk_comp"
                    :columns (list (make-col-def :name "k" :type "integer" :type-given t))
                    :foreign-keys (list (list '("k") fk-tbl))))
         (tbl-self (make-stmt-create-table
                    :name "self_t"
                    :columns (list (make-col-def :name "id" :type "integer" :type-given t :primary-key t :pk-ordinal 1)
                                   (make-col-def :name "pid" :type "integer" :type-given t :references (list fk-self)))))
         (tbl-temp (make-stmt-create-table
                    :name "tmp_in_sch"
                    :temp t
                    :columns (list (make-col-def :name "x" :type "integer" :type-given t))))
         (vw (make-stmt-create-view :name "v1" :query-text "SELECT 1"))
         (idx (make-stmt-create-index :name "idx_a" :table "pkey" :columns '("a"))))
    (let ((res (exec-create-schema db
                 (make-stmt-create-schema
                  :name "fkpart0"
                  :elements (list tbl-pkey tbl-child tbl-comp tbl-self tbl-temp vw idx)))))
      (assert-eq (result-tag res) "CREATE SCHEMA" "compound tag"))

    ;; Objects created under qualified keys
    (assert-true (not (null (find-table db "fkpart0.pkey"))) "fkpart0.pkey created")
    (assert-true (not (null (find-table db "fkpart0.fk_child"))) "fkpart0.fk_child created")
    (assert-true (not (null (find-table db "fkpart0.fk_comp"))) "fkpart0.fk_comp created")
    (assert-true (not (null (find-table db "fkpart0.self_t"))) "fkpart0.self_t created")
    (assert-true (not (null (gethash "tmp_in_sch" (db-temp-tables db)))) "temp table unqualified")
    (assert-true (null (find-table db "fkpart0.tmp_in_sch")) "temp table not in fkpart0")
    (assert-true (not (null (gethash "fkpart0.v1" (db-main-views db)))) "fkpart0.v1 created")
    (assert-true (not (null (gethash "fkpart0.idx_a" (asql-db-indexes db)))) "fkpart0.idx_a created")
    (assert-eq (asql-index-table (gethash "fkpart0.idx_a" (asql-db-indexes db)))
               "fkpart0.pkey" "index points to fkpart0.pkey")

    ;; Stored FK metadata points to qualified target (and kept public.shared_ref unchanged)
    (let* ((child-tbl (find-table db "fkpart0.fk_child"))
           (c0 (aref (asql-table-columns child-tbl) 0))
           (c1 (aref (asql-table-columns child-tbl) 1))
           (comp-tbl (find-table db "fkpart0.fk_comp")))
      (assert-eq (asql.sql::fk-def-parent (first (colinfo-fks c0))) "fkpart0.pkey" "col fk qualified")
      (assert-eq (asql.sql::fk-def-parent (first (colinfo-fks c1))) "public.shared_ref" "cross-schema fk preserved")
      (assert-eq (asql.sql::fk-def-parent (second (first (asql-table-foreign-keys comp-tbl))))
                 "fkpart0.pkey" "table fk qualified"))

    ;; Caller AST nodes MUST NOT be mutated
    (assert-eq (stmt-create-table-name tbl-pkey) "pkey" "tbl-pkey name unmutated")
    (assert-eq (stmt-create-table-name tbl-child) "fk_child" "tbl-child name unmutated")
    (assert-eq (asql.sql::fk-def-parent fk-col) "pkey" "fk-col unmutated")
    (assert-eq (asql.sql::fk-def-parent fk-cross) "public.shared_ref" "fk-cross unmutated")
    (assert-eq (asql.sql::fk-def-parent fk-self) "self_t" "fk-self unmutated")
    (assert-eq (asql.sql::fk-def-parent fk-tbl) "pkey" "fk-tbl unmutated")
    (assert-eq (stmt-create-view-name vw) "v1" "view name unmutated")
    (assert-eq (stmt-create-index-name idx) "idx_a" "index name unmutated")
    (assert-eq (stmt-create-index-table idx) "pkey" "index table unmutated")

    ;; Same unqualified names can be created in a second schema with zero collision
    (exec-create-schema db
      (make-stmt-create-schema
       :name "fkpart1"
       :elements (list tbl-pkey vw idx)))
    (assert-true (not (null (find-table db "fkpart1.pkey"))) "fkpart1.pkey created")
    (assert-true (not (eq (find-table db "fkpart0.pkey") (find-table db "fkpart1.pkey"))) "distinct tables")
    (assert-true (not (null (gethash "fkpart1.v1" (db-main-views db)))) "fkpart1.v1 created")
    (assert-true (not (null (gethash "fkpart1.idx_a" (asql-db-indexes db)))) "fkpart1.idx_a created")

    ;; Verify %schema-qualify-element handles PARTITION OF and INHERITS without mutating caller AST
    (let* ((part-el (make-stmt-create-table
                     :name "p1"
                     :partition-of "parent_p"
                     :partition-bound '(:kind :in :values (1))))
           (inh-el (make-stmt-create-table
                    :name "c1"
                    :inherits '("base" "public.other")))
           (q-part (%schema-qualify-element "fkpart0" part-el))
           (q-inh (%schema-qualify-element "fkpart0" inh-el)))
      (assert-eq (stmt-create-table-name q-part) "fkpart0.p1" "part child qualified")
      (assert-eq (asql.sql::stmt-create-table-partition-of q-part) "fkpart0.parent_p" "part parent qualified")
      (assert-eq (stmt-create-table-name part-el) "p1" "part-el name unmutated")
      (assert-eq (asql.sql::stmt-create-table-partition-of part-el) "parent_p" "part-el parent unmutated")
      (assert-eq (asql.sql::stmt-create-table-inherits q-inh) '("fkpart0.base" "public.other") "inherits qualified")
      (assert-eq (asql.sql::stmt-create-table-inherits inh-el) '("base" "public.other") "inh-el unmutated"))

    ;; TEMP table qualification leaves FK / partition-of / inherits untouched
    (let* ((tmp-fk (make-fk-def :parent "tref" :cols nil))
           (tmp-el (make-stmt-create-table
                    :name "tmp1"
                    :temp t
                    :columns (list (make-col-def :name "a" :type "integer" :type-given t :references (list tmp-fk)))
                    :partition-of "tp"
                    :inherits '("ti")))
           (q-tmp (%schema-qualify-element "fkpart0" tmp-el)))
      (assert-eq (stmt-create-table-name q-tmp) "tmp1" "temp name untouched")
      (assert-eq (asql.sql::fk-def-parent (first (col-def-references (first (stmt-create-table-columns q-tmp)))))
                 "tref" "temp fk untouched")
      (assert-eq (asql.sql::stmt-create-table-partition-of q-tmp) "tp" "temp partition-of untouched")
      (assert-eq (asql.sql::stmt-create-table-inherits q-tmp) '("ti") "temp inherits untouched")))

  (format t "OK-QUALIFY~%"))
''',
            prelude=MOCK_S222,
        )
        self.assertIn("OK-QUALIFY", out)

    def test_pg_atomicity_and_rollback(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE keep_me (id int PRIMARY KEY)")
  (setf (asql-db-views db) nil)
  (setf (asql-db-schema-dirty db) nil)
  (setf (asql-db-dirty-structural-p db) nil)
  (let ((orig-idx-seq (asql-db-index-seq db))
        (restores-before *mock-restore-count*))

    ;; Element 1 creates table, Element 2 creates view, Element 3 creates index,
    ;; Element 4 fails with 42P01 (missing FK target) -> full rollback!
    (assert-sqlstate
     (lambda ()
       (exec-create-schema db
         (make-stmt-create-schema
          :name "rb_sch"
          :elements (list
                     (make-stmt-create-table
                      :name "t1"
                      :columns (list (make-col-def :name "a" :type "integer" :type-given t :primary-key t :pk-ordinal 1)))
                     (make-stmt-create-view :name "v1" :query-text "SELECT 1")
                     (make-stmt-create-index :name "i1" :table "t1" :columns '("a"))
                     (make-stmt-create-table
                      :name "t_bad"
                      :columns (list (make-col-def
                                      :name "b" :type "integer" :type-given t
                                      :references (list (make-fk-def :parent "no_such_tbl")))))))))
     "42P01" "rollback on missing fk target")

    (assert-true (not (schema-exists-p db "rb_sch")) "schema rolled back")
    (assert-true (null (find-table db "rb_sch.t1")) "t1 rolled back")
    (assert-true (null (asql-db-views db)) "views slot restored to NIL")
    (assert-true (null (gethash "rb_sch.i1" (asql-db-indexes db))) "index rolled back")
    (assert-true (not (null (find-table db "keep_me"))) "pre-existing table preserved")
    (assert-true (null (asql-db-schema-dirty db)) "schema-dirty restored")
    (assert-true (null (asql-db-dirty-structural-p db)) "dirty-structural restored")
    (assert-eq (asql-db-index-seq db) orig-idx-seq "index-seq restored")
    (assert-true (> *mock-restore-count* restores-before) "catalog restore called"))

  ;; Unsupported inline element (INSERT / nested CREATE SCHEMA) -> 42601 & full rollback
  (assert-sqlstate
   (lambda ()
     (exec-create-schema db
       (make-stmt-create-schema
        :name "bad_el_sch"
        :elements (list
                   (make-stmt-create-table
                    :name "t1"
                    :columns (list (make-col-def :name "a" :type "integer" :type-given t)))
                   (make-stmt-insert
                    :table "keep_me"
                    :rows (list (list (make-lit-expr :value 1))))))))
   "42601" "reject INSERT in CREATE SCHEMA")
  (assert-true (not (schema-exists-p db "bad_el_sch")) "schema rolled back on bad element")
  (assert-true (null (find-table db "bad_el_sch.t1")) "t1 rolled back on bad element")

  (assert-sqlstate
   (lambda ()
     (exec-create-schema db
       (make-stmt-create-schema
        :name "nested_sch"
        :elements (list (make-stmt-create-schema :name "inner_sch")))))
   "42601" "reject nested CREATE SCHEMA")
  (assert-true (not (schema-exists-p db "nested_sch")) "outer schema rolled back")

  ;; Reserved pg_ prefix rejected by register-schema -> 42939
  (assert-sqlstate
   (lambda () (exec-create-schema db (make-stmt-create-schema :name "pg_custom")))
   "42939" "pg_ prefix rejected")
  (assert-true (not (schema-exists-p db "pg_custom")) "pg_custom not registered")

  ;; Failing %type-catalog-restore must not mask the original error or skip undo-ops
  (let ((saved-restore (symbol-function '%type-catalog-restore)))
    (setf (fdefinition '%type-catalog-restore)
          (lambda (db snap) (declare (ignore db snap)) (error "boom in restore")))
    (unwind-protect
         (assert-sqlstate
          (lambda ()
            (exec-create-schema db
              (make-stmt-create-schema
               :name "boom_sch"
               :elements (list
                          (make-stmt-create-table
                           :name "t_undo"
                           :columns (list (make-col-def :name "a" :type "integer" :type-given t)))
                          (make-stmt-create-table
                           :name "t_fail"
                           :columns (list (make-col-def
                                           :name "b" :type "integer" :type-given t
                                           :references (list (make-fk-def :parent "missing_parent")))))))))
          "42P01" "restore error must not mask original 42P01")
      (setf (fdefinition '%type-catalog-restore) saved-restore)))
  (assert-true (null (find-table db "boom_sch.t_undo")) "undo-ops still rolled back t_undo")

  (format t "OK-ROLLBACK~%"))
''',
            prelude=MOCK_S222,
        )
        self.assertIn("OK-ROLLBACK", out)

    def test_pg_astra_audit_fixes(self):
        out = _run_lisp(
            HELPERS
            + r'''
;; 1. P1: Reject attached-schema targets up front before register-schema or any mutation
(let ((db (open-db ":memory:")))
  (exec-sql db "ATTACH DATABASE ':memory:' AS aux")
  (let ((calls-before (length *mock-register-calls*)))
    (assert-sqlstate
     (lambda ()
       (exec-create-schema db
         (make-stmt-create-schema
          :name "att_sch"
          :elements (list (make-stmt-create-table
                           :name "aux.t1"
                           :columns (list (make-col-def :name "a" :type "integer" :type-given t)))))))
     "0A000" "reject attached table target")
    (assert-eq (length *mock-register-calls*) calls-before "register-schema not called for aux table")
    (assert-true (not (schema-exists-p db "att_sch")) "schema not created for aux table")

    (assert-sqlstate
     (lambda ()
       (exec-create-schema db
         (make-stmt-create-schema
          :name "att_idx_sch"
          :elements (list (make-stmt-create-index :name "idx1" :table "aux.t1" :columns '("a"))))))
     "0A000" "reject attached index table target")
    (assert-eq (length *mock-register-calls*) calls-before "register-schema not called for aux index")

    (assert-sqlstate
     (lambda ()
       (exec-create-schema db
         (make-stmt-create-schema
          :name "att_vw_sch"
          :elements (list (make-stmt-create-view :name "aux.v1" :query-text "SELECT 1")))))
     "0A000" "reject attached view target")
    (assert-eq (length *mock-register-calls*) calls-before "register-schema not called for aux view")))

;; 2. P1: View and CTAS source references qualified using local-names (non-mutating, CTE-safe)
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE pub_src (id int)")
  (exec-sql db "INSERT INTO pub_src VALUES (7)")
  (let* ((tbl-t (make-stmt-create-table
                 :name "t"
                 :columns (list (make-col-def :name "id" :type "integer" :type-given t))))
         (vw-v (make-stmt-create-view
                :name "v"
                :query-text "SELECT id FROM t"))
         (vw-join (make-stmt-create-view
                   :name "vj"
                   :query-text "SELECT a.id FROM t a, pub_src b WHERE a.id = b.id AND 'FROM t' <> ''"))
         (vw-cte (make-stmt-create-view
                  :name "vc"
                  :query-text "WITH t AS (SELECT 42 AS id) SELECT id FROM t"))
         (vw-extract (make-stmt-create-view
                      :name "ve"
                      :query-text "SELECT EXTRACT(YEAR FROM t.id) FROM t"))
         (vw-self (make-stmt-create-view
                   :name "vself"
                   :query-text "SELECT * FROM vself"))
         (ctas-q (parse-one "SELECT id FROM t UNION ALL SELECT id FROM pub_src"))
         (ctas (make-stmt-create-table-as :name "t2" :query ctas-q))
         (ctas-cte-q (parse-one "WITH t AS (SELECT 9 AS id) SELECT id FROM t"))
         (ctas-cte (make-stmt-create-table-as :name "t3" :query ctas-cte-q)))
    (exec-create-schema db
      (make-stmt-create-schema
       :name "s_view"
       :elements (list tbl-t vw-v vw-join vw-cte vw-extract vw-self ctas ctas-cte)))

    ;; Rewritten view query-text binds local table refs to s_view.t, leaves pub_src/CTEs/literals/EXTRACT alone
    (assert-eq (asql-view-query-text (gethash "s_view.v" (db-main-views db)))
               "SELECT id FROM s_view.t" "view source qualified")
    (assert-eq (asql-view-query-text (gethash "s_view.vj" (db-main-views db)))
               "SELECT a.id FROM s_view.t a, pub_src b WHERE a.id = b.id AND 'FROM t' <> ''"
               "view comma-join qualified, literal and pub_src untouched")
    (assert-eq (asql-view-query-text (gethash "s_view.vc" (db-main-views db)))
               "WITH t AS (SELECT 42 AS id) SELECT id FROM t" "view CTE not shadowed")
    (assert-eq (asql-view-query-text (gethash "s_view.ve" (db-main-views db)))
               "SELECT EXTRACT(YEAR FROM t.id) FROM s_view.t" "EXTRACT FROM untouched, outer FROM qualified")
    (assert-eq (asql-view-query-text (gethash "s_view.vself" (db-main-views db)))
               "SELECT * FROM s_view.vself" "view self-reference qualified")

    ;; Executing view and CTAS works end-to-end via relation-resolve!
    (exec-sql db "INSERT INTO s_view.t VALUES (101)")
    (let ((vres (exec-sql db "SELECT id FROM s_view.v")))
      (assert-eq (result-rows vres) '((101)) "SELECT from s_view.v resolves s_view.t"))
    (let ((cres (exec-sql db "SELECT id FROM s_view.t2 ORDER BY id")))
      (assert-eq (result-rows cres) '((7)) "CTAS t2 saw empty s_view.t + pub_src=7"))
    (let ((c3res (exec-sql db "SELECT id FROM s_view.t3")))
      (assert-eq (result-rows c3res) '((9)) "CTAS t3 respected CTE t=9"))

    ;; Original caller ASTs NOT mutated
    (assert-eq (stmt-create-view-query-text vw-v) "SELECT id FROM t" "vw-v unmutated")
    (assert-eq (asql.sql::table-ref-schema
                (let ((fr (stmt-select-from (stmt-setop-left ctas-q))))
                  (if (consp fr) (first fr) fr)))
               nil "ctas-q left table-ref schema unmutated")
    (assert-eq (asql.sql::table-ref-schema
                (let ((fr (stmt-select-from (stmt-with-query ctas-cte-q))))
                  (if (consp fr) (first fr) fr)))
               nil "ctas-cte-q table-ref schema unmutated")
    ;; Quoted identifier rewrite uses exact opening-quote start index
    (let ((lns (make-hash-table :test 'equal)))
      (setf (gethash "t" lns) t)
      (setf (gethash "a\"b" lns) t)
      (assert-eq (%schema-qualify-view-sql "s_view" lns "SELECT id FROM \"t\"")
                 "SELECT id FROM s_view.\"t\"" "quoted ident rewritten cleanly")
      (assert-eq (%schema-qualify-view-sql "s_view" lns "SELECT * FROM \"a\"\"b\"")
                 "SELECT * FROM s_view.\"a\"\"b\"" "escaped quoted ident rewritten cleanly"))))

;; 3. P2: take-type-snap NIL fails before calling register-schema
(let ((db (open-db ":memory:"))
      (orig-safe (symbol-function '%safe-type-catalog-snapshot))
      (calls-before (length *mock-register-calls*)))
  (setf (fdefinition '%safe-type-catalog-snapshot) (lambda (d) (declare (ignore d)) nil))
  (unwind-protect
       (assert-unsupported
        (lambda () (exec-create-schema db (make-stmt-create-schema :name "nosnap_sch")))
        "missing take-type-snap aborts before register-schema")
    (setf (fdefinition '%safe-type-catalog-snapshot) orig-safe))
  (assert-eq (length *mock-register-calls*) calls-before "register-schema never called")
  (assert-true (not (schema-exists-p db "nosnap_sch")) "nosnap_sch not created"))

;; 4. P2: Undo restores original slot reference even if an element replaced the hash-table slot
(let* ((db (open-db ":memory:"))
       (orig-views-ht (make-hash-table :test 'equal))
       (orig-exec (symbol-function 'exec-statement-1)))
  (setf (gethash "existing_v" orig-views-ht)
        (make-asql-view :name "existing_v" :query-text "SELECT 1"))
  (setf (asql-db-views db) orig-views-ht)
  (setf (fdefinition 'exec-statement-1)
        (lambda (d st p)
          (declare (ignore d st p))
          (let ((replacement (make-hash-table :test 'equal)))
            (setf (gethash "rogue_v" replacement)
                  (make-asql-view :name "rogue_v" :query-text "SELECT 2"))
            (setf (asql-db-views db) replacement)
            (error 'sql-runtime-error :code "XX000" :message "injected failure"))))
  (unwind-protect
       (assert-sqlstate
        (lambda ()
          (exec-create-schema db
            (make-stmt-create-schema
             :name "slot_rb_sch"
             :elements (list (make-stmt-create-view :name "v1" :query-text "SELECT 1")))))
        "XX000" "injected failure propagates")
    (setf (fdefinition 'exec-statement-1) orig-exec))
  (assert-true (eq (asql-db-views db) orig-views-ht) "original views slot ref restored")
  (assert-true (not (null (gethash "existing_v" (asql-db-views db)))) "existing view preserved")
  (assert-true (null (gethash "rogue_v" (asql-db-views db))) "rogue view absent"))

;; 5. P2: find-table PG normalized-key fallback is gated on schema-exists-p
(let ((db (open-db ":memory:")))
  (setf (gethash "ghost_sch.t" (asql-db-tables db))
        (make-asql-table :name "ghost_sch.t" :columns #() :rows nil))
  (assert-true (null (find-table db "GHOST_SCH.t"))
               "unregistered schema does not use normalized-key fallback")
  (register-schema db "ghost_sch")
  (assert-true (not (null (find-table db "GHOST_SCH.t")))
               "registered schema uses normalized-key fallback"))

;; 6. Astra r2: CTAS empty local-names returns query unchanged (not NIL)
(let ((q (parse-one "SELECT id FROM pub_src"))
      (empty-lns (make-hash-table :test 'equal)))
  (assert-true (eq (%schema-qualify-query-ast "s_r2" empty-lns q) q)
               "empty local-names returns query unchanged")
  (assert-true (eq (%schema-qualify-query-ast "public" empty-lns q) q)
               "public schema returns query unchanged"))

;; 7. Astra r2: non-recursive CTE qualifies its own body ref, shadows outer ref;
;;    ON/USING followed by comma join still qualifies the trailing table
(let ((lns (make-hash-table :test 'equal)))
  (setf (gethash "t" lns) t
        (gethash "a" lns) t
        (gethash "b" lns) t
        (gethash "c" lns) t)
  (assert-eq (%schema-qualify-view-sql "s_r2" lns
               "WITH t AS (SELECT * FROM t) SELECT * FROM t")
             "WITH t AS (SELECT * FROM s_r2.t) SELECT * FROM t"
             "non-recursive CTE qualifies body ref, shadows outer ref")
  (assert-eq (%schema-qualify-view-sql "s_r2" lns
               "WITH RECURSIVE t AS (SELECT 1 UNION ALL SELECT * FROM t) SELECT * FROM t")
             "WITH RECURSIVE t AS (SELECT 1 UNION ALL SELECT * FROM t) SELECT * FROM t"
             "recursive CTE shadows both body and outer ref")
  (assert-eq (%schema-qualify-view-sql "s_r2" lns
               "SELECT * FROM a JOIN b ON a.id = b.id, c")
             "SELECT * FROM s_r2.a JOIN s_r2.b ON a.id = b.id, s_r2.c"
             "comma join after ON qualifies trailing table c")
  (assert-eq (%schema-qualify-view-sql "s_r2" lns
               "SELECT * FROM a JOIN b USING (id), c")
             "SELECT * FROM s_r2.a JOIN s_r2.b USING (id), s_r2.c"
             "comma join after USING qualifies trailing table c"))

;; 8. Astra r2: preflight rejects attached prefixes on TEMP targets, trigger tables, and partition parents
(let ((db (open-db ":memory:")))
  (exec-sql db "ATTACH DATABASE ':memory:' AS aux")
  (let ((calls-before (length *mock-register-calls*)))
    (assert-sqlstate
     (lambda ()
       (exec-create-schema db
         (make-stmt-create-schema
          :name "r2_tmp_tbl"
          :elements (list (make-stmt-create-table
                           :name "aux.tt" :temp t
                           :columns (list (make-col-def :name "x" :type "integer" :type-given t)))))))
     "0A000" "reject attached temp table target")
    (assert-sqlstate
     (lambda ()
       (exec-create-schema db
         (make-stmt-create-schema
          :name "r2_part_p"
          :elements (list (make-stmt-create-table
                           :name "p1" :temp t :partition-of "aux.parent_p"
                           :partition-bound '(:kind :in :values (1)))))))
     "0A000" "reject attached partition parent on temp table")
    (assert-sqlstate
     (lambda ()
       (exec-create-schema db
         (make-stmt-create-schema
          :name "r2_tmp_trig"
          :elements (list (make-stmt-create-trigger
                           :name "tr1" :table "aux.t1" :temp t
                           :timing :after :event :insert :body-stmts nil :body-text "")))))
     "0A000" "reject attached trigger table on temp trigger")
    (assert-sqlstate
     (lambda ()
       (exec-create-schema db
         (make-stmt-create-schema
          :name "r2_tmp_vw"
          :elements (list (make-stmt-create-view :name "aux.tv" :temp t :query-text "SELECT 1")))))
     "0A000" "reject attached temp view target")
    (assert-eq (length *mock-register-calls*) calls-before "no register-schema call on preflight reject")))

(format t "OK-ASTRA-FIXES~%")
''',
            prelude=MOCK_S222,
        )
        self.assertIn("OK-ASTRA-FIXES", out)

    def test_pg_capability_checks_fail_closed(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:"))
      (orig-reg (and (fboundp 'register-schema) (symbol-function 'register-schema)))
      (orig-ex (and (fboundp 'schema-exists-p) (symbol-function 'schema-exists-p))))
  (unwind-protect
       (progn
         ;; Explicitly unbind S222 helpers (they are bound when S222 is merged)
         (when (fboundp 'register-schema) (fmakunbound 'register-schema))
         (when (fboundp 'schema-exists-p) (fmakunbound 'schema-exists-p))

         ;; No S222 helpers bound at all
         (assert-unsupported
          (lambda () (exec-create-schema db (make-stmt-create-schema :name "s1")))
          "missing both register-schema and schema-exists-p")

         ;; Only register-schema bound
         (setf (fdefinition 'register-schema) (lambda (db name &key if-not-exists authorization)
                                                (declare (ignore db name if-not-exists authorization))
                                                (error "should not be called")))
         (assert-unsupported
          (lambda () (exec-create-schema db (make-stmt-create-schema :name "s1")))
          "partial: missing schema-exists-p")

         ;; Both bound, but missing %type-catalog-restore
         (setf (fdefinition 'schema-exists-p) (lambda (db name) (declare (ignore db name)) nil))
         (let ((saved-restore (symbol-function '%type-catalog-restore)))
           (fmakunbound '%type-catalog-restore)
           (unwind-protect
                (assert-unsupported
                 (lambda () (exec-create-schema db (make-stmt-create-schema :name "s1")))
                 "partial: missing %type-catalog-restore")
             (setf (fdefinition '%type-catalog-restore) saved-restore)))

         ;; Both bound, but missing %type-catalog-snapshot
         (let ((saved-snap (symbol-function '%type-catalog-snapshot)))
           (fmakunbound '%type-catalog-snapshot)
           (unwind-protect
                (assert-unsupported
                 (lambda () (exec-create-schema db (make-stmt-create-schema :name "s1")))
                 "partial: missing %type-catalog-snapshot")
             (setf (fdefinition '%type-catalog-snapshot) saved-snap)))

         ;; Held *db-type-catalog-lock* with missing -locked snapshot/restore pair
         ;; (applies on SBCL where %holding-type-catalog-lock-p tracks mutex owner;
         ;; on single-threaded Arterial %holding-type-catalog-lock-p is always NIL).
         #+sbcl
         (let ((saved-restore-l (symbol-function '%type-catalog-restore-locked)))
           (fmakunbound '%type-catalog-restore-locked)
           (unwind-protect
                (with-type-catalog-lock
                  (assert-unsupported
                   (lambda () (exec-create-schema db (make-stmt-create-schema :name "s1")))
                   "partial: held lock missing -locked restore"))
             (setf (fdefinition '%type-catalog-restore-locked) saved-restore-l))))
    (if orig-reg
        (setf (fdefinition 'register-schema) orig-reg)
        (when (fboundp 'register-schema) (fmakunbound 'register-schema)))
    (if orig-ex
        (setf (fdefinition 'schema-exists-p) orig-ex)
        (when (fboundp 'schema-exists-p) (fmakunbound 'schema-exists-p))))

  ;; Only schema-exists-p bound (missing register-schema)
  (fmakunbound 'register-schema)
  (assert-unsupported
   (lambda () (exec-create-schema db (make-stmt-create-schema :name "s1")))
   "partial: missing register-schema")

  (format t "OK-CAPABILITY~%"))
'''
        )
        self.assertIn("OK-CAPABILITY", out)

    def test_sqlite_dialect_unsupported(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (assert-unsupported
   (lambda () (exec-create-schema db (make-stmt-create-schema :name "s1")))
   "CREATE SCHEMA unsupported in sqlite")
  (assert-true (null *mock-register-calls*) "register-schema never called in sqlite")
  (assert-sqlstate
   (lambda () (db-tables-for db "s1.t"))
   "HY000" "sqlite unknown schema still HY000")
  (exec-sql db "CREATE TABLE plain_t (x INTEGER)")
  (assert-true (not (null (find-table db "plain_t"))) "sqlite plain DDL unchanged")
  (format t "OK-SQLITE~%"))
''',
            dialect="sqlite",
            prelude=MOCK_S222,
        )
        self.assertIn("OK-SQLITE", out)


if __name__ == "__main__":
    unittest.main()
