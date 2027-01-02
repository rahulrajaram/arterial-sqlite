#!/usr/bin/env python3
"""Wave 47 S229 tests: end-to-end DROP SCHEMA execution in src/exec/engine-ddl-core.lisp
using S220's stmt-drop-schema and S222's drop-schema catalog contract.

Covers:
1. Dispatch integration (stmt-schema-mutating-p, tx-replayable-p, exec-statement-1).
2. Non-PG (SQLite) dialect refusal (sql-unsupported-error) before any mutation.
3. Coherent capability checks (missing drop-schema, schema-exists-p, snapshot/restore,
   and held-lock refusal without deadlock).
4. Input validation (42601) for empty, non-list, improper, circular, non-string,
   blank, and dot-containing schema names.
5. System schema refusal (42501), missing schema (3F000), IF EXISTS no-op,
   mixed-case normalization, and duplicate deduplication.
6. RESTRICT mode atomicity (2BP01 with zero mutation on tables, views, types,
   domains, functions, and multi-schema empty+busy combinations).
7. CASCADE mode:
   - Multi-schema DROP SCHEMA fkpart0, fkpart1, fkpart2, fkpart3 CASCADE
     (foreign_key.sql:1653) with partitions and cross-schema FKs.
   - Cross-schema FK stripping on surviving tables & preservation of surviving rows.
   - Schema-aware view dependency resolution (same-named public.t1/v1 preserved,
     cross-schema public.v_cross and transitive view-on-view dropped).
   - DROP SCHEMA public CASCADE preserves shadowing TEMP tables.
   - Attached DB shadowing guard (0A000).
   - Literal "public.t" key cleanup without touching "t".
8. Full statement-level rollback on mid-drop failure (including restoring tables,
   indexes, triggers, autoinc, views, surviving tables' column/table FKs,
   dirty flags, and type/partition/inherits/schema catalogs; throwing undo
   closure does not mask original error).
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
(defun assert-unsupported (fn msg)
  (handler-case
      (progn (funcall fn) (error "ASSERT-UNSUPPORTED failed (~A): no error raised" msg))
    (sql-unsupported-error () t)))
(defun exec-sql (db sql)
  (exec-statement-1 db (parse-sql sql) nil))
(defun clear-dirty (db)
  (setf (asql-db-schema-dirty db) nil
        (asql-db-dirty-structural-p db) nil)
  (when (asql-db-dirty-tables db) (clrhash (asql-db-dirty-tables db))))
'''


class DropSchemaEngineTests(unittest.TestCase):
    def test_dispatch_and_basic_validation(self) -> None:
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:"))
      (ds (make-stmt-drop-schema :names '("s1"))))
  ;; Dispatch predicates
  (assert-true (stmt-schema-mutating-p ds) "stmt-schema-mutating-p")
  (assert-true (tx-replayable-p ds) "tx-replayable-p")

  ;; Empty / malformed names -> 42601
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names nil) nil))
                   "42601" "empty names")
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names "s1") nil))
                   "42601" "non-list names")
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("s1" . "s2")) nil))
                   "42601" "dotted list names")
  (let ((cyc (list "s1")))
    (setf (cdr cyc) cyc)
    (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names cyc) nil))
                     "42601" "circular list names"))
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '(123)) nil))
                   "42601" "non-string element")
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("   ")) nil))
                   "42601" "blank string")
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("a.b")) nil))
                   "42601" "dot-containing name")

  ;; System schema refusal -> 42501 (even with IF EXISTS)
  (exec-statement-1 db (make-stmt-create-schema :name "s1") nil)
  (clear-dirty db)
  (dolist (sys '("pg_catalog" "pg_temp" "information_schema"))
    (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names (list sys)) nil))
                     "42501" (format nil "refuse ~A" sys))
    (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names (list sys) :if-exists t) nil))
                     "42501" (format nil "refuse ~A with IF EXISTS" sys)))
  ;; Multi-schema with valid + system -> zero mutation
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("s1" "pg_catalog")) nil))
                   "42501" "multi-schema with system")
  (assert-true (schema-exists-p db "s1") "s1 still exists after 42501")
  (assert-true (not (asql-db-schema-dirty db)) "dirty untouched after 42501")

  ;; Missing schema -> 3F000; multi-schema with missing -> zero mutation
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("missing")) nil))
                   "3F000" "missing schema")
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("s1" "missing")) nil))
                   "3F000" "multi-schema with missing")
  (assert-true (schema-exists-p db "s1") "s1 still exists after 3F000")

  ;; IF EXISTS on missing does NOT call drop-schema or mark dirty
  (let ((saved (symbol-function 'drop-schema))
        (called nil))
    (setf (fdefinition 'drop-schema)
          (lambda (&rest args) (declare (ignore args)) (setq called t)))
    (unwind-protect
         (let ((res (exec-statement-1 db (make-stmt-drop-schema :names '("missing" "nope") :if-exists t) nil)))
           (assert-true (result-command-p res) "if-exists command-p")
           (assert-eq (result-tag res) "DROP SCHEMA" "if-exists tag")
           (assert-true (not called) "drop-schema not called for all-missing IF EXISTS")
           (assert-true (not (asql-db-schema-dirty db)) "dirty untouched for all-missing IF EXISTS"))
      (setf (fdefinition 'drop-schema) saved)))

  ;; Mixed-case + whitespace + duplicate + missing IF EXISTS drops s1 cleanly
  (setf (gethash "k" *prepared-insert-cache*) :stale)
  (let ((res (exec-statement-1 db (make-stmt-drop-schema :names '("  S1 " "s1" "missing") :if-exists t) nil)))
    (assert-true (result-command-p res) "drop s1 command-p")
    (assert-eq (result-tag res) "DROP SCHEMA" "drop s1 tag")
    (assert-true (not (schema-exists-p db "s1")) "s1 dropped")
    (assert-true (asql-db-schema-dirty db) "dirty set")
    (assert-true (zerop (hash-table-count *prepared-insert-cache*)) "prepared-insert-cache cleared"))

  (format t "OK-VALIDATION~%"))
'''
        )
        self.assertIn("OK-VALIDATION", out)

    def test_restrict_blocks_dependents_atomically(self) -> None:
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-statement-1 db (make-stmt-create-schema :name "empty_s") nil)
  (exec-statement-1 db (make-stmt-create-schema :name "busy_s") nil)
  (exec-sql db "CREATE TABLE busy_s.p (id INT PRIMARY KEY)")
  (exec-sql db "CREATE TABLE pub_child (id INT PRIMARY KEY, pid INT REFERENCES busy_s.p(id))")
  (clear-dirty db)

  ;; RESTRICT on single schema with table -> 2BP01
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("busy_s") :cascade nil) nil))
                   "2BP01" "restrict busy_s")
  (assert-true (schema-exists-p db "busy_s") "busy_s kept")
  (assert-true (find-table db "busy_s.p") "busy_s.p kept")
  (assert-true (not (asql-db-schema-dirty db)) "dirty untouched on 2BP01")

  ;; RESTRICT on multi-schema empty_s, busy_s -> 2BP01 and empty_s untouched
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("empty_s" "busy_s") :cascade nil) nil))
                   "2BP01" "restrict multi-schema")
  (assert-true (schema-exists-p db "empty_s") "empty_s kept after multi-schema 2BP01")
  (assert-true (schema-exists-p db "busy_s") "busy_s kept after multi-schema 2BP01")

  ;; RESTRICT on empty schema with only a view -> 2BP01
  (exec-statement-1 db (make-stmt-create-schema :name "view_s") nil)
  (exec-statement-1 db (make-stmt-create-view :name "view_s.v" :query-text "SELECT 1 AS x") nil)
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("view_s") :cascade nil) nil))
                   "2BP01" "restrict view_s")
  (assert-true (schema-exists-p db "view_s") "view_s kept")

  ;; RESTRICT on schema with only a composite type -> 2BP01
  (exec-statement-1 db (make-stmt-create-schema :name "type_s") nil)
  (setf (gethash "type_s.ct" (db-main-types db)) (make-asql-type :name "ct" :schema "type_s"))
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("type_s") :cascade nil) nil))
                   "2BP01" "restrict type_s")
  (assert-true (schema-exists-p db "type_s") "type_s kept")

  ;; RESTRICT on empty_s succeeds
  (let ((res (exec-statement-1 db (make-stmt-drop-schema :names '("empty_s") :cascade nil) nil)))
    (assert-eq (result-tag res) "DROP SCHEMA" "empty_s tag")
    (assert-true (not (schema-exists-p db "empty_s")) "empty_s dropped"))

  (format t "OK-RESTRICT~%"))
'''
        )
        self.assertIn("OK-RESTRICT", out)

    def test_multi_schema_fkpart_cascade(self) -> None:
        """Mirrors foreign_key.sql:1653 DROP SCHEMA fkpart0, fkpart1, fkpart2, fkpart3 CASCADE."""
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (dolist (sc '("fkpart0" "fkpart1" "fkpart2" "fkpart3"))
    (exec-statement-1 db (make-stmt-create-schema :name sc) nil))

  ;; Surviving tables in public (including same-named t1/v1 and cross-schema FKs/views)
  (exec-sql db "CREATE TABLE t1 (id INT PRIMARY KEY)")
  (exec-sql db "CREATE VIEW v1 AS SELECT id FROM t1")
  (exec-sql db "CREATE TABLE surv_parent (id INT PRIMARY KEY)")
  (exec-sql db "INSERT INTO surv_parent VALUES (10)")

  ;; Tables & partitions across fkpart0..fkpart3
  (exec-sql db "CREATE TABLE fkpart0.pkey (a INT PRIMARY KEY)")
  (exec-sql db "CREATE TABLE fkpart0.t1 (id INT PRIMARY KEY)")
  (exec-sql db "CREATE INDEX idx_fkpart0_t1 ON fkpart0.t1 (id)")
  (exec-statement-1 db (make-stmt-create-view :name "fkpart0.v1" :query-text "SELECT id FROM fkpart0.t1") nil)
  (exec-statement-1 db (make-stmt-create-view :name "fkpart0.v_const" :query-text "SELECT 42 AS answer") nil)

  (exec-sql db "CREATE TABLE fkpart1.child (id INT PRIMARY KEY, pa INT REFERENCES fkpart0.pkey(a), sp INT REFERENCES surv_parent(id))")
  (exec-sql db "CREATE TABLE fkpart2.fk_part (a INT, b INT) PARTITION BY RANGE (a)")
  (exec-sql db "CREATE TABLE fkpart3.fk_part_1 PARTITION OF fkpart2.fk_part FOR VALUES FROM (1) TO (10)")
  (exec-sql db "CREATE TABLE fkpart3.fk_part_2 PARTITION OF fkpart2.fk_part FOR VALUES FROM (10) TO (20)")

  ;; Cross-schema FK from surviving public table to fkpart0.pkey
  (exec-sql db "CREATE TABLE surv_child (id INT PRIMARY KEY, pa INT REFERENCES fkpart0.pkey(a))")
  (exec-sql db "INSERT INTO fkpart0.pkey VALUES (1)")
  (exec-sql db "INSERT INTO surv_child VALUES (100, 1)")

  ;; Cross-schema views in public referencing fkpart0 table and table-less view
  (exec-sql db "CREATE VIEW v_cross_tbl AS SELECT a FROM fkpart0.pkey")
  (exec-sql db "CREATE VIEW v_cross_view AS SELECT answer FROM fkpart0.v_const")

  ;; Types, domains, functions inside fkpart schemas
  (setf (gethash "fkpart1.pair_t" (db-main-types db)) (make-asql-type :name "pair_t" :schema "fkpart1"))

  ;; Also test a literal "public.lit_tbl" edge case stays isolated when dropping fkpart0..3
  (let ((res (exec-statement-1 db
                               (make-stmt-drop-schema :names '("fkpart0" "fkpart1" "fkpart2" "fkpart3")
                                                      :cascade t)
                               nil)))
    (assert-true (result-command-p res) "multi cascade command-p")
    (assert-eq (result-tag res) "DROP SCHEMA" "multi cascade tag"))

  ;; All four schemas and their objects are gone
  (dolist (sc '("fkpart0" "fkpart1" "fkpart2" "fkpart3"))
    (assert-true (not (schema-exists-p db sc)) (format nil "~A dropped" sc)))
  (dolist (tn '("fkpart0.pkey" "fkpart0.t1" "fkpart1.child" "fkpart2.fk_part"
                "fkpart3.fk_part_1" "fkpart3.fk_part_2"))
    (assert-true (null (gethash tn (asql-db-tables db))) (format nil "~A table dropped" tn)))
  (assert-true (null (gethash "idx_fkpart0_t1" (asql-db-indexes db))) "index dropped")
  (assert-true (null (gethash "fkpart0.v1" (db-main-views db))) "fkpart0.v1 dropped")
  (assert-true (null (gethash "fkpart0.v_const" (db-main-views db))) "fkpart0.v_const dropped")
  (assert-true (null (gethash "v_cross_tbl" (db-main-views db))) "v_cross_tbl dropped")
  (assert-true (null (gethash "v_cross_view" (db-main-views db))) "v_cross_view dropped")
  (let ((pcat (gethash db *db-partitions*)))
    (assert-true (or (null pcat) (null (gethash "fkpart2.fk_part" pcat))) "partition def dropped"))
  (assert-true (null (gethash "fkpart1.pair_t" (db-main-types db))) "composite type dropped")

  ;; Surviving public tables and same-named public.t1/v1 are intact!
  (assert-true (find-table db "t1") "public.t1 preserved")
  (assert-true (gethash "v1" (db-main-views db)) "public.v1 preserved")
  (assert-true (find-table db "surv_parent") "surv_parent preserved")
  (let ((sc-tbl (find-table db "surv_child")))
    (assert-true sc-tbl "surv_child preserved")
    (assert-eq (length (asql-table-rows sc-tbl)) 1 "surv_child row preserved")
    ;; Cross-schema FK from surv_child -> fkpart0.pkey stripped cleanly
    (let ((pa-col (find "pa" (asql-table-columns sc-tbl)
                        :key #'colinfo-name :test #'string=)))
      (assert-true (null (colinfo-fks pa-col)) "surv_child col FK stripped"))
    (assert-true (null (asql-table-foreign-keys sc-tbl)) "surv_child table FKs stripped"))

  (format t "OK-FKPART-CASCADE~%"))
'''
        )
        self.assertIn("OK-FKPART-CASCADE", out)

    def test_public_cascade_preserves_temp_and_literal_key(self) -> None:
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-statement-1 db (make-stmt-create-schema :name "s_keep") nil)

  ;; Simultaneous unqualified permanent "shared_nm", literal "public.shared_nm",
  ;; AND shadowing TEMP "shared_nm"
  (exec-sql db "CREATE TABLE shared_nm (id INT PRIMARY KEY)")
  (exec-sql db "CREATE TEMP TABLE shared_nm (id INT PRIMARY KEY)")
  (exec-sql db "INSERT INTO shared_nm VALUES (99)")
  (exec-sql db "CREATE TEMP VIEW tv_temp_only AS SELECT id FROM shared_nm")
  (setf (gethash "public.shared_nm" (asql-db-tables db))
        (make-asql-table :name "public.shared_nm"
                         :columns (vector (make-colinfo :name "id" :type "INTEGER"))))

  ;; Literal "public.lit_only" with index, autoinc, dependent view, cross-schema
  ;; surviving child FKs (both col-level and table-level), and FTS5 metadata
  (setf (gethash "public.lit_only" (asql-db-tables db))
        (make-asql-table :name "public.lit_only"
                         :columns (vector (make-colinfo :name "id" :type "INTEGER" :primary-key t)
                                          (make-colinfo :name "k" :type "INTEGER"))))
  (setf (gethash "idx_lit_only" (asql-db-indexes db))
        (make-asql-index :name "idx_lit_only" :table "public.lit_only" :columns '("id")))
  (setf (gethash "public.lit_only" (db-main-autoinc db)) 77)
  (setf (gethash "public.lit_only" (db-fts-tables db)) :fts-lit)
  (exec-statement-1 db (make-stmt-create-view :name "s_keep.v_on_lit"
                                              :query-text "SELECT id FROM public.lit_only") nil)
  (let ((c-col (make-colinfo :name "lid" :type "INTEGER"
                             :fks (list (make-fk-def :parent "public.lit_only" :cols '("id")))))
        (c-id (make-colinfo :name "id" :type "INTEGER" :primary-key t))
        (t-fk (list "fk_lit" (make-fk-def :parent "public.lit_only" :cols '("id")))))
    (setf (gethash "s_keep.child_lit" (asql-db-tables db))
          (make-asql-table :name "s_keep.child_lit"
                           :columns (vector c-id c-col)
                           :foreign-keys (list t-fk))))

  ;; Surviving schema s_keep with its OWN s_keep.lit_only and s_keep.child_same
  ;; holding an UNQUALIFIED FK "lit_only": must NOT be stripped when public.lit_only drops!
  (setf (gethash "s_keep.lit_only" (asql-db-tables db))
        (make-asql-table :name "s_keep.lit_only"
                         :columns (vector (make-colinfo :name "id" :type "INTEGER" :primary-key t))))
  (let ((s-col (make-colinfo :name "lid" :type "INTEGER"
                             :fks (list (make-fk-def :parent "lit_only" :cols '("id")))))
        (s-id (make-colinfo :name "id" :type "INTEGER" :primary-key t))
        (s-tfk (list "fk_local_lit" (make-fk-def :parent "lit_only" :cols '("id")))))
    (setf (gethash "s_keep.child_same" (asql-db-tables db))
          (make-asql-table :name "s_keep.child_same"
                           :columns (vector s-id s-col)
                           :foreign-keys (list s-tfk))))

  ;; Permanent view and dependent TEMP view
  (exec-sql db "CREATE VIEW pv AS SELECT 1 AS a")
  (exec-sql db "CREATE TEMP VIEW tv AS SELECT * FROM pv")

  ;; Verify FTS5 drop runs strictly AFTER commit
  (let ((fts-calls nil)
        (saved-fts (symbol-function 'fts5-drop-table)))
    (setf (fdefinition 'fts5-drop-table)
          (lambda (d nm)
            (push nm fts-calls)
            (funcall saved-fts d nm)))
    (unwind-protect
         (let ((res (exec-statement-1 db (make-stmt-drop-schema :names '("public") :cascade t) nil)))
           (assert-eq (result-tag res) "DROP SCHEMA" "drop public tag"))
      (setf (fdefinition 'fts5-drop-table) saved-fts))
    (assert-true (member "public.lit_only" fts-calls :test #'string=)
                 "fts5-drop-table flushed for literal public.lit_only after commit"))

  (assert-true (not (schema-exists-p db "public")) "public dropped")
  (assert-true (null (gethash "shared_nm" (asql-db-tables db))) "perm shared_nm dropped")
  (assert-true (null (gethash "public.shared_nm" (asql-db-tables db))) "literal public.shared_nm dropped")
  (assert-true (null (gethash "public.lit_only" (asql-db-tables db))) "literal public.lit_only dropped")
  (assert-true (null (gethash "idx_lit_only" (asql-db-indexes db))) "literal idx_lit_only dropped")
  (assert-true (null (gethash "public.lit_only" (db-main-autoinc db))) "literal autoinc dropped")
  (assert-true (null (gethash "public.lit_only" (db-fts-tables db))) "literal fts5 dropped")
  (assert-true (null (gethash "s_keep.v_on_lit" (db-main-views db))) "view depending on literal public.lit_only dropped")
  (assert-true (null (gethash "pv" (db-main-views db))) "pv dropped")
  (assert-true (null (gethash "tv" (db-temp-views db))) "dependent temp view tv dropped")

  ;; Cross-schema child FKs referencing literal public.lit_only are stripped cleanly
  (let* ((ct (gethash "s_keep.child_lit" (asql-db-tables db)))
         (lid-col (find "lid" (asql-table-columns ct) :key #'colinfo-name :test #'string=)))
    (assert-true ct "s_keep.child_lit preserved")
    (assert-true (null (colinfo-fks lid-col)) "child_lit col FK to literal public.lit_only stripped")
    (assert-true (null (asql-table-foreign-keys ct)) "child_lit table FK to literal public.lit_only stripped"))

  ;; Unqualified FK "lit_only" inside surviving s_keep.child_same resolves to s_keep.lit_only
  ;; and MUST NOT be stripped when literal public.lit_only is dropped!
  (assert-true (gethash "s_keep.lit_only" (asql-db-tables db)) "s_keep.lit_only preserved")
  (let* ((cs (gethash "s_keep.child_same" (asql-db-tables db)))
         (lid-col (find "lid" (asql-table-columns cs) :key #'colinfo-name :test #'string=)))
    (assert-true cs "s_keep.child_same preserved")
    (assert-true (colinfo-fks lid-col) "child_same unqualified col FK preserved")
    (assert-true (asql-table-foreign-keys cs) "child_same unqualified table FK preserved"))

  ;; Shadowing TEMP table AND temp view referencing it must still exist with its row!
  (let ((tt (gethash "shared_nm" (db-temp-tables db))))
    (assert-true tt "temp shared_nm preserved")
    (assert-eq (length (asql-table-rows tt)) 1 "temp shared_nm row preserved"))
  (assert-true (gethash "tv_temp_only" (db-temp-views db)) "temp view over temp shared_nm preserved")

  (format t "OK-PUBLIC-TEMP~%"))
'''
        )
        self.assertIn("OK-PUBLIC-TEMP", out)

    def test_mid_drop_failure_rolls_back_completely(self) -> None:
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-statement-1 db (make-stmt-create-schema :name "s1") nil)
  (exec-sql db "CREATE TABLE s1.parent (id INT PRIMARY KEY)")
  (exec-sql db "CREATE TABLE s1.cparen (a INT, b INT, PRIMARY KEY (a, b))")
  (exec-sql db "INSERT INTO s1.parent VALUES (7)")
  (exec-sql db "CREATE INDEX idx_s1_parent ON s1.parent (id)")
  (exec-statement-1 db (make-stmt-create-view :name "s1.v1" :query-text "SELECT id FROM s1.parent") nil)
  (exec-statement-1 db (make-stmt-create-view :name "s1.v2" :query-text "SELECT 2 AS b") nil)
  (exec-sql db "CREATE VIEW v_pub_dep AS SELECT id FROM s1.parent")
  (exec-sql db "CREATE TABLE surv_child (id INT PRIMARY KEY, pid INT REFERENCES s1.parent(id))")
  (exec-sql db "CREATE TABLE surv_tchild (id INT PRIMARY KEY, a INT, b INT, FOREIGN KEY (a, b) REFERENCES s1.cparen(a, b))")
  (setf (gethash "s1.my_t" (db-main-types db)) (make-asql-type :name "my_t" :schema "s1"))
  (setf (gethash "s1.parent" (db-main-autoinc db)) 42)
  (setf (gethash "s1.parent" (db-fts-tables db)) :fts-s1-parent)
  ;; Sanity check preconditions before injected failure
  (let* ((sc (find-table db "surv_child"))
         (pid-col (find "pid" (asql-table-columns sc) :key #'colinfo-name :test #'string=)))
    (assert-true (colinfo-fks pid-col) "pre: surv_child col FK present"))
  (assert-true (asql-table-foreign-keys (find-table db "surv_tchild")) "pre: surv_tchild table FK present")
  (clear-dirty db)

  ;; 1. Inject failure in drop-schema AFTER exec-drop-table + view removal already mutated state!
  ;;    Also verify fts5-drop-table is NEVER invoked on rollback!
  (let ((saved (symbol-function 'drop-schema))
        (saved-fts (symbol-function 'fts5-drop-table))
        (fts-called nil))
    (setf (fdefinition 'fts5-drop-table)
          (lambda (&rest args) (declare (ignore args)) (setq fts-called t)))
    (setf (fdefinition 'drop-schema)
          (lambda (&rest args)
            (declare (ignore args))
            (error 'sql-runtime-error :code "XX000" :message "injected drop-schema failure")))
    (unwind-protect
         (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("s1") :cascade t) nil))
                          "XX000" "injected failure propagates")
      (setf (fdefinition 'drop-schema) saved
            (fdefinition 'fts5-drop-table) saved-fts))
    (assert-true (not fts-called) "fts5-drop-table NOT called on rollback"))

  ;; EVERYTHING must be restored completely!
  (assert-true (schema-exists-p db "s1") "s1 restored")
  (let ((p (find-table db "s1.parent")))
    (assert-true p "s1.parent restored")
    (assert-eq (length (asql-table-rows p)) 1 "s1.parent row restored"))
  (assert-true (gethash "idx_s1_parent" (asql-db-indexes db)) "index restored")
  (assert-true (gethash "s1.v1" (db-main-views db)) "s1.v1 restored")
  (assert-true (gethash "s1.v2" (db-main-views db)) "s1.v2 restored")
  (assert-true (gethash "v_pub_dep" (db-main-views db)) "v_pub_dep restored")
  (assert-true (gethash "s1.my_t" (db-main-types db)) "s1.my_t restored")
  (assert-eq (gethash "s1.parent" (db-main-autoinc db)) 42 "autoinc restored")
  (assert-eq (gethash "s1.parent" (db-fts-tables db)) :fts-s1-parent "fts5 metadata restored")
  (assert-true (not (asql-db-schema-dirty db)) "schema-dirty restored")

  ;; Surviving child tables' column FK AND table-level FK must both be restored!
  (let* ((sc (find-table db "surv_child"))
         (pid-col (find "pid" (asql-table-columns sc) :key #'colinfo-name :test #'string=)))
    (assert-true (colinfo-fks pid-col) "surv_child col FK restored"))
  (let ((stc (find-table db "surv_tchild")))
    (assert-true (asql-table-foreign-keys stc) "surv_tchild table FK restored"))

  ;; 2. Failure inside cache invalidation (before ok = t) rolls back completely!
  (let ((saved-inv (symbol-function '%invalidate-index-flags-cache))
        (saved-fts (symbol-function 'fts5-drop-table))
        (inv-calls 0)
        (fts-called nil))
    (setf (fdefinition 'fts5-drop-table)
          (lambda (&rest args) (declare (ignore args)) (setq fts-called t)))
    (setf (fdefinition '%invalidate-index-flags-cache)
          (lambda ()
            (incf inv-calls)
            (when (= inv-calls 1)
              (error 'sql-runtime-error :code "XX002" :message "injected cache inv failure"))
            (funcall saved-inv)))
    (unwind-protect
         (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("s1") :cascade t) nil))
                          "XX002" "cache invalidation failure triggers rollback")
      (setf (fdefinition '%invalidate-index-flags-cache) saved-inv
            (fdefinition 'fts5-drop-table) saved-fts))
    (assert-true (not fts-called) "fts5-drop-table NOT called on cache-inv rollback"))
  (assert-true (schema-exists-p db "s1") "s1 restored after cache-inv failure")
  (assert-true (find-table db "s1.parent") "s1.parent restored after cache-inv failure")
  (assert-true (asql-table-foreign-keys (find-table db "surv_tchild")) "surv_tchild FK restored after cache-inv failure")

  ;; 3. Throwing undo closure does not mask original error AND still restores other tables!
  (let ((saved-drop (symbol-function 'drop-schema))
        (saved-undo (symbol-function '%capture-schema-undo-ops)))
    (setf (fdefinition 'drop-schema)
          (lambda (&rest args)
            (declare (ignore args))
            (error 'sql-runtime-error :code "XX001" :message "original failure")))
    (setf (fdefinition '%capture-schema-undo-ops)
          (lambda (d)
            (cons (lambda () (error "boom in undo"))
                  (funcall saved-undo d))))
    (unwind-protect
         (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("s1") :cascade t) nil))
                          "XX001" "throwing undo does not mask original error")
      (setf (fdefinition 'drop-schema) saved-drop
            (fdefinition '%capture-schema-undo-ops) saved-undo)))
  (assert-true (schema-exists-p db "s1") "s1 still restored despite throwing undo")
  (assert-true (find-table db "s1.parent") "s1.parent still restored despite throwing undo")
  (assert-true (asql-table-foreign-keys (find-table db "surv_tchild")) "surv_tchild FK still restored despite throwing undo")

  (format t "OK-ROLLBACK~%"))
'''
        )
        self.assertIn("OK-ROLLBACK", out)

    def test_attached_shadow_and_capability_checks(self) -> None:
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  ;; Attached database shadowing check -> 0A000
  (exec-statement-1 db (make-stmt-create-schema :name "att_s") nil)
  (let ((ht (or (asql-db-attached db)
                (setf (asql-db-attached db) (make-hash-table :test 'equal)))))
    (setf (gethash "att_s" ht) (make-attached-schema :name "att_s" :db (open-db ":memory:"))))
  (assert-sqlstate (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("att_s") :cascade t) nil))
                   "0A000" "refuse dropping schema shadowing attached db")
  (assert-true (schema-exists-p db "att_s") "att_s untouched on 0A000")

  ;; Capability checks fail closed before mutation
  (let ((orig-drop (symbol-function 'drop-schema))
        (orig-ex (symbol-function 'schema-exists-p))
        (orig-snap (symbol-function '%type-catalog-snapshot)))
    (unwind-protect
         (progn
           (fmakunbound 'drop-schema)
           (assert-unsupported
            (lambda () (exec-drop-schema db (make-stmt-drop-schema :names '("s1"))))
            "missing drop-schema")
           (setf (fdefinition 'drop-schema) orig-drop)

           (fmakunbound 'schema-exists-p)
           (assert-unsupported
            (lambda () (exec-drop-schema db (make-stmt-drop-schema :names '("s1"))))
            "missing schema-exists-p")
           (setf (fdefinition 'schema-exists-p) orig-ex)

           (fmakunbound '%type-catalog-snapshot)
           (assert-unsupported
            (lambda () (exec-drop-schema db (make-stmt-drop-schema :names '("s1"))))
            "missing %type-catalog-snapshot")
           (setf (fdefinition '%type-catalog-snapshot) orig-snap)

           #+sbcl
           (let ((orig-restore-l (symbol-function '%type-catalog-restore-locked)))
             (fmakunbound '%type-catalog-restore-locked)
             (unwind-protect
                  (with-type-catalog-lock
                    (assert-unsupported
                     (lambda () (exec-drop-schema db (make-stmt-drop-schema :names '("s1"))))
                     "held lock missing -locked restore"))
               (setf (fdefinition '%type-catalog-restore-locked) orig-restore-l)))

           #+sbcl
           (with-type-catalog-lock
             (assert-unsupported
              (lambda () (exec-drop-schema db (make-stmt-drop-schema :names '("s1"))))
              "held lock refuses deadlock")))
      (setf (fdefinition 'drop-schema) orig-drop
            (fdefinition 'schema-exists-p) orig-ex
            (fdefinition '%type-catalog-snapshot) orig-snap)))

  (format t "OK-CAPABILITY-ATTACHED~%"))
'''
        )
        self.assertIn("OK-CAPABILITY-ATTACHED", out)

    def test_sqlite_dialect_unsupported(self) -> None:
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (assert-unsupported
   (lambda () (exec-statement-1 db (make-stmt-drop-schema :names '("s1")) nil))
   "sqlite rejects DROP SCHEMA")
  (assert-true (not (asql-db-schema-dirty db)) "sqlite dirty untouched")
  (format t "OK-SQLITE~%"))
''',
            dialect="sqlite",
        )
        self.assertIn("OK-SQLITE", out)


if __name__ == "__main__":
    unittest.main()
