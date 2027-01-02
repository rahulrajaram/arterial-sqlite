#!/usr/bin/env python3
"""Wave 45 S216 tests: PostgreSQL table inheritance catalog helpers.

Covers src/exec/ddl.lisp (including all Astra audit hardening fixes):
1. *db-inherits* / *db-temp-inherits* weak maps & atomic immutable register-inherits
   - schema scoping (42501/3F000/42601), missing parent (42P01)
   - non-table view parent & partitioned parent (42809), temp view shadows perm table (42809)
   - duplicate parent (42710), cross-persistence (perm->temp 42P16; temp->perm allowed)
   - self-inheritance & multi-hop cycle rejection (42P17)
   - atomic rollback-free failure when a later parent in list fails validation
   - db-mark-schema-dirty set for permanent entries, untouched for temp entries
2. find-inherits-parents & collect-inherits-descendants
   - deep-copy immutability (mutating returned conses and string chars does not alias)
   - returns (lower-name . temp-p) conses, excludes root, cycle-safe DFS
   - strict topological post-order on diamonds (descendant strictly before all ancestors)
     tested under both parent registration orders
3. merge-inherited-columns
   - accepts list OR vector of colinfo; returns (VALUES merged-colinfo-list inherited-checks)
   - rejects NIL parents (42P01) and non-table parents (42809)
   - parent columns before child's own columns (PG 17.12 ordering)
   - strict PG 17.12 canonical type + typmod matching (42804) & collation matching (42P21)
   - genuine PG aliases accepted (int/int4/integer, int8/bigint, varchar/character varying, etc.)
   - NOT NULL OR'd, conflicting inherited defaults -> 42P16 unless child overrides
   - generated-column rules & invariants (no default+generated combo, conflicts -> 42P16)
   - PK/UNIQUE/FK/identity (autoincrement) not inherited; CHECKs merged without duplicates
   - duplicate child column -> 42701; parent colinfo immutability
4. cleanup-inherits-on-drop
   - rejects dropping parent with children without CASCADE -> 2BP01 (atomic)
   - removes child entry on drop without CASCADE
   - removes descendant entries and returns (lower-name . temp-p) conses with CASCADE
5. Transaction ROLLBACK, SAVEPOINT / ROLLBACK TO SAVEPOINT / COMMIT atomicity
   - 10-element snapshot deep-copy isolation when inherits entries exist
   - backwards compatibility restoring dotted pair and 2/4/6/8-element snapshots
6. SQLite dialect parity (sql-unsupported-error on mutators; NIL on lookups)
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


class TestW45S216InheritsCatalog(unittest.TestCase):
    def test_register_validation_lookup_and_descendants(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-sqlstate (fn expected msg)
           (let ((got nil))
             (handler-case (funcall fn)
               (sql-runtime-error (e)
                 (setq got (asql.util:asql-error-code e))))
             (unless (and got (string= got expected))
               (error "ASSERT-FAIL: ~A (expected ~A got ~S)" msg expected got))))
         (exec-sql (db sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil))
         (idx-of (spec list)
           (position spec list :test #'equal)))
  (let ((db (open-db ":memory:")))
    ;; Physical tables for inheritance tests
    (dolist (tbl '("p" "base" "mid_a" "mid_b" "leaf" "perm_ok" "shadow_tbl" "part_p"))
      (exec-sql db (format nil "CREATE TABLE ~A (id INT)" tbl)))
    (exec-sql db "CREATE TEMP TABLE temp_child (id INT)")
    (exec-sql db "CREATE TEMP TABLE tparent (id INT)")
    (exec-sql db "CREATE VIEW v_parent AS SELECT 1 AS id")
    (exec-sql db "CREATE TEMP VIEW shadow_tbl AS SELECT 1 AS id")
    (register-partitioned-table db "part_p" :range '("id"))

    ;; 1. Schema / argument / existence validation
    (assert-sqlstate
     (lambda () (register-inherits db "pg_catalog.c" '("p")))
     "42501" "pg_catalog child denied")
    (assert-sqlstate
     (lambda () (register-inherits db "c" '("pg_catalog.p")))
     "42501" "pg_catalog parent denied")
    (assert-sqlstate
     (lambda () (register-inherits db "bogus.c" '("p")))
     "3F000" "unknown child schema denied")
    (assert-sqlstate
     (lambda () (register-inherits db "c" '("bogus.p")))
     "3F000" "unknown parent schema denied")
    (assert-sqlstate
     (lambda () (register-inherits db "public.c" '("p") :temp t))
     "42601" "temp child in public denied")
    (assert-sqlstate
     (lambda () (register-inherits db "  " '("p")))
     "42601" "empty child name denied")
    (assert-sqlstate
     (lambda () (register-inherits db "c" "p"))
     "42601" "non-list parent-names denied")
    (assert-sqlstate
     (lambda () (register-inherits db "c" '("")))
     "42601" "empty parent name denied")
    (assert-sqlstate
     (lambda () (register-inherits db "c" '("missing_parent")))
     "42P01" "missing parent rejected with 42P01")
    (assert-sqlstate
     (lambda () (register-inherits db "c" '("pg_temp.missing_temp")))
     "42P01" "missing temp parent rejected with 42P01")
    (assert-sqlstate
     (lambda () (register-inherits db "c_view" '("v_parent")))
     "42809" "cannot inherit from view")
    (assert-sqlstate
     (lambda () (register-inherits db "c_shadow" '("shadow_tbl")))
     "42809" "temp view shadows perm table on unqualified parent")
    (assert-sqlstate
     (lambda () (register-inherits db "c_part" '("part_p")))
     "42809" "cannot inherit from partitioned table")
    (assert-sqlstate
     (lambda () (register-inherits db "c" '("p" "P")))
     "42710" "duplicate parent rejected")
    (assert-sqlstate
     (lambda () (register-inherits db "p" '("p")))
     "42P17" "self-inheritance rejected")
    (assert-sqlstate
     (lambda () (register-inherits db "nonexistent_self" '("nonexistent_self")))
     "42P01" "missing self parent rejected with 42P01")

    ;; Atomicity: valid first parent + invalid second parent leaves catalog untouched
    (setf (asql-db-schema-dirty db) nil)
    (assert-sqlstate
     (lambda () (register-inherits db "atomic_c" '("p" "missing_second")))
     "42P01" "second parent missing fails")
    (assert-true (null (find-inherits-parents db "atomic_c")) "atomic_c not stored")
    (assert-true (null (asql-db-schema-dirty db)) "schema not dirtied on failure")

    ;; Empty parent list is a safe no-op
    (assert-true (null (register-inherits db "noop" nil)) "empty parent list no-op")
    (assert-true (null (find-inherits-parents db "noop")) "noop not stored")

    ;; Explicit public. bypasses temp view shadow
    (register-inherits db "perm_ok" '("public.shadow_tbl"))
    (assert-true (equal (find-inherits-parents db "perm_ok") '(("shadow_tbl" . nil)))
                 "explicit public. selects perm table over temp view")

    ;; 2. Permanent entries mark schema dirty; temp entries do not
    (setf (asql-db-schema-dirty db) nil)
    (register-inherits db "TEMP_CHILD" '("BASE") :temp t)
    (assert-true (null (asql-db-schema-dirty db)) "temp inherits does not dirty schema")
    (assert-true (equal (find-inherits-parents db "temp_child" :temp t)
                        '(("base" . nil)))
                 "temp child can inherit perm parent")

    (let ((ret (register-inherits db "Mid_A" '("BASE"))))
      (assert-true (asql-db-schema-dirty db) "perm inherits marks schema dirty")
      ;; Deep-copy immutability on register-inherits return value (cons + string char)
      (setf (char (car (first ret)) 0) #\Z)
      (setf (cdr (first ret)) t))
    (assert-true (equal (find-inherits-parents db "mid_a") '(("base" . nil)))
                 "mutating register-inherits return does not corrupt catalog")

    ;; Deep-copy immutability on find-inherits-parents return value (cons + string char)
    (let ((ps (find-inherits-parents db "mid_a")))
      (setf (char (car (first ps)) 0) #\X)
      (setf (cdr ps) '(("junk" . t))))
    (assert-true (equal (find-inherits-parents db "mid_a") '(("base" . nil)))
                 "mutating find-inherits-parents return does not corrupt catalog")

    ;; 3. Cross-persistence checks
    (assert-sqlstate
     (lambda () (register-inherits db "perm_bad" '("pg_temp.tparent")))
     "42P16" "perm cannot inherit explicit pg_temp parent")
    (assert-sqlstate
     (lambda () (register-inherits db "perm_bad" '("tparent")))
     "42P16" "perm cannot inherit resolved temp parent")
    (exec-sql db "CREATE TABLE tparent (id INT)")
    (register-inherits db "perm_bad" '("public.tparent"))
    (assert-true (equal (find-inherits-parents db "perm_bad") '(("tparent" . nil)))
                 "explicit public. selects perm over temp shadow")

    ;; 4. Multi-hop cycles rejected with 42P17
    (register-inherits db "mid_b" '("base"))
    (register-inherits db "leaf" '("mid_a" "mid_b"))
    (assert-sqlstate
     (lambda () (register-inherits db "base" '("leaf")))
     "42P17" "3-hop cycle rejected")
    (assert-sqlstate
     (lambda () (register-inherits db "mid_a" '("leaf")))
     "42P17" "2-hop cycle rejected")

    ;; 5. Diamond & cross-persistence collect-inherits-descendants (topological order!)
    (let ((desc (collect-inherits-descendants db "base")))
      (assert-true (not (member '("base" . nil) desc :test #'equal)) "root excluded")
      (assert-true (= (length desc) 4) "4 unique descendants across perm+temp")
      (assert-true (member '("temp_child" . t) desc :test #'equal) "temp_child present")
      (let ((i-leaf (idx-of '("leaf" . nil) desc))
            (i-a (idx-of '("mid_a" . nil) desc))
            (i-b (idx-of '("mid_b" . nil) desc)))
        (assert-true (and i-leaf i-a i-b (< i-leaf i-a) (< i-leaf i-b))
                     "diamond order: leaf strictly precedes mid_a and mid_b")))

    ;; Test diamond under BOTH parent registration orders in fresh DBs
    (dolist (parent-order '(("d_b" "d_c") ("d_c" "d_b")))
      (let ((d2 (open-db ":memory:")))
        (dolist (n '("d_a" "d_b" "d_c" "d_d"))
          (exec-sql d2 (format nil "CREATE TABLE ~A (id INT)" n)))
        (register-inherits d2 (first parent-order) '("d_a"))
        (register-inherits d2 (second parent-order) '("d_a"))
        (register-inherits d2 "d_d" parent-order)
        (let* ((desc (collect-inherits-descendants d2 "d_a"))
               (i-d (idx-of '("d_d" . nil) desc))
               (i-b (idx-of '("d_b" . nil) desc))
               (i-c (idx-of '("d_c" . nil) desc)))
          (assert-true (and (= (length desc) 3) i-d i-b i-c (< i-d i-b) (< i-d i-c))
                       (format nil "diamond topo order failed for ~S: ~S" parent-order desc)))))

    ;; 6. Cycle-safe DFS even if catalog contains a pre-existing cycle
    (let ((mht (db-main-inherits db)))
      (setf (gethash "cyc_a" mht) '(("cyc_b" . nil)))
      (setf (gethash "cyc_b" mht) '(("cyc_a" . nil))))
    (let ((desc (collect-inherits-descendants db "cyc_a")))
      (assert-true (equal desc '(("cyc_b" . nil))) "cycle-safe DFS excludes root"))

    (format t "INHERITS_REG_LOOKUP_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("INHERITS_REG_LOOKUP_OK", out)

    def test_merge_inherited_columns_strict_pg17(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-sqlstate (fn expected msg)
           (let ((got nil))
             (handler-case (funcall fn)
               (sql-runtime-error (e)
                 (setq got (asql.util:asql-error-code e))))
             (unless (and got (string= got expected))
               (error "ASSERT-FAIL: ~A (expected ~A got ~S)" msg expected got)))))
  (let ((db (open-db ":memory:")))
    ;; 1. NIL / non-table parents rejected
    (assert-sqlstate
     (lambda () (merge-inherited-columns db nil (list nil)))
     "42P01" "NIL parent rejected")
    (assert-sqlstate
     (lambda () (merge-inherited-columns db nil (list "not-a-table")))
     "42809" "non-table parent rejected")

    ;; 2. Full merge with aliases, PG 17 ordering, checks, PK/UNIQUE/identity cleared
    (let* ((p1 (make-asql-table
                :name "p1"
                :columns (vector
                          (make-colinfo :name "id" :type "INT" :type-given t
                                        :primary-key t :pk-ordinal 1 :unique t
                                        :autoincrement t :not-null t)
                          (make-colinfo :name "label" :type "VARCHAR(40)" :type-given t
                                        :default "anon" :default-text "'anon'"
                                        :checks '((chk-p1-label)))
                          (make-colinfo :name "tags" :type "INT[]" :type-given t)
                          (make-colinfo :name "amt" :type "NUMERIC(10, 2)" :type-given t)
                          (make-colinfo :name "flag" :type "CHAR" :type-given t))
                :checks '((tbl-chk-shared) (tbl-chk-p1))))
           (p2 (make-asql-table
                :name "p2"
                :columns (vector
                          (make-colinfo :name "LABEL" :type "character varying(40)" :type-given t
                                        :not-null t :default "anon" :default-text "'anon'"
                                        :checks '((chk-p1-label) (chk-p2-label)))
                          (make-colinfo :name "score" :type "INTEGER" :type-given t
                                        :default 10 :default-text "10")
                          (make-colinfo :name "ts" :type "TIMESTAMPTZ" :type-given t))
                :checks '((tbl-chk-shared) (tbl-chk-p2))))
           (child-vec (vector
                       (make-colinfo :name "label" :type "varchar(40)" :type-given t
                                     :not-null nil :checks '((chk-child-label)))
                       (make-colinfo :name "score" :type "INT4" :type-given t
                                     :default 42 :default-text "42")
                       (make-colinfo :name "tags" :type "_int4" :type-given t)
                       (make-colinfo :name "amt" :type "decimal(10,2)" :type-given t)
                       (make-colinfo :name "flag" :type "character(1)" :type-given t)
                       (make-colinfo :name "ts" :type "timestamp with time zone" :type-given t)
                       (make-colinfo :name "own_col" :type "BOOL" :type-given t :unique t))))
      (multiple-value-bind (merged checks)
          (merge-inherited-columns db child-vec (list p1 p2))
        (assert-true (equal (mapcar #'colinfo-name merged)
                            '("id" "label" "tags" "amt" "flag" "score" "ts" "own_col"))
                     "PG 17.12 column ordering")
        (assert-true (equal checks '((tbl-chk-shared) (tbl-chk-p1) (tbl-chk-p2)))
                     "deduplicated inherited table checks")
        (let ((cid (first merged))
              (clabel (second merged))
              (cscore (sixth merged))
              (cown (eighth merged)))
          (assert-true (null (colinfo-primary-key cid)) "PK not inherited")
          (assert-true (null (colinfo-unique cid)) "UNIQUE not inherited")
          (assert-true (null (colinfo-autoincrement cid)) "identity not inherited")
          (assert-true (colinfo-not-null cid) "NOT NULL inherited on id")
          (assert-true (colinfo-not-null clabel) "NOT NULL OR'd")
          (assert-true (equal (colinfo-default clabel) "anon") "matching parent default preserved")
          (assert-true (equal (colinfo-checks clabel)
                              '((chk-p1-label) (chk-p2-label) (chk-child-label)))
                       "column checks merged without duplicates")
          (assert-true (eql (colinfo-default cscore) 42) "child default overrides parent")
          (assert-true (colinfo-unique cown) "child unique preserved"))
        (let ((orig-label (aref (asql-table-columns p1) 1)))
          (assert-true (null (colinfo-not-null orig-label)) "p1 colinfo not mutated")
          (assert-true (equal (colinfo-checks orig-label) '((chk-p1-label)))
                       "p1 checks not mutated"))))

    ;; 3. Strict PG 17.12 type & typmod mismatches -> 42804
    (flet ((check-mismatch (t1 t2 msg)
             (assert-sqlstate
              (lambda ()
                (merge-inherited-columns
                 db
                 (list (make-colinfo :name "x" :type t2))
                 (list (make-asql-table :name "pt"
                                        :columns (vector (make-colinfo :name "x" :type t1))))))
              "42804" msg)))
      (check-mismatch "integer" "bigint" "integer vs bigint")
      (check-mismatch "smallint" "integer" "smallint vs integer")
      (check-mismatch "text" "varchar" "text vs varchar")
      (check-mismatch "real" "double precision" "real vs double precision")
      (check-mismatch "timestamp" "timestamptz" "timestamp vs timestamptz")
      (check-mismatch "macaddr" "macaddr8" "macaddr vs macaddr8")
      (check-mismatch "varchar(10)" "varchar(20)" "varchar(10) vs varchar(20)")
      (check-mismatch "varchar" "varchar(10)" "varchar vs varchar(10)")
      (check-mismatch "char" "char(5)" "char vs char(5)")
      (check-mismatch "numeric(10,2)" "numeric(12,2)" "numeric typmod mismatch")
      (check-mismatch "timestamp(3)" "timestamp(6)" "timestamp precision mismatch")
      (check-mismatch "int[]" "bigint[]" "int[] vs bigint[]")
      (check-mismatch "int[]" "int" "int[] vs int")
      (check-mismatch "my_enum" "other_enum" "custom enum mismatch")
      ;; R2-01 / R2-02 mismatches
      (check-mismatch "bpchar" "char(1)" "bpchar vs char(1)")
      (check-mismatch "numeric(10)" "numeric(10,2)" "numeric(10) vs numeric(10,2)")
      (check-mismatch "float(24)" "double precision" "float(24) vs double precision")
      (check-mismatch "float(25)" "real" "float(25) vs real")
      (check-mismatch "serial2" "integer" "serial2 vs integer")
      (check-mismatch "serial4" "bigint" "serial4 vs bigint"))

    ;; R2-01 / R2-02 valid aliases & effective modifiers
    (flet ((check-match (t1 t2 msg)
             (handler-case
                 (merge-inherited-columns
                  db
                  (list (make-colinfo :name "x" :type t2))
                  (list (make-asql-table :name "pt"
                                         :columns (vector (make-colinfo :name "x" :type t1)))))
               (error (e)
                 (error "ASSERT-FAIL: ~A (unexpected error ~A)" msg e)))))
      (check-match "char" "char(1)" "char == char(1)")
      (check-match "character" "char(1)" "character == char(1)")
      (check-match "bpchar(1)" "char(1)" "bpchar(1) == char(1)")
      (check-match "numeric(10)" "numeric(10,0)" "numeric(10) == numeric(10,0)")
      (check-match "decimal(10)" "numeric(10, 0)" "decimal(10) == numeric(10, 0)")
      (check-match "float(1)" "real" "float(1) == real")
      (check-match "float(24)" "real" "float(24) == real")
      (check-match "float(25)" "double precision" "float(25) == double precision")
      (check-match "float(53)" "double precision" "float(53) == double precision")
      (check-match "serial2" "smallint" "serial2 == smallint")
      (check-match "serial4" "integer" "serial4 == integer")
      (check-match "serial8" "bigint" "serial8 == bigint")
      (check-match "numeric(10)[]" "numeric(10,0)[]" "numeric(10)[] == numeric(10,0)[]"))

    ;; Collation mismatch -> 42P21
    (assert-sqlstate
     (lambda ()
       (merge-inherited-columns
        db
        (list (make-colinfo :name "s" :type "TEXT" :collation "NOCASE"))
        (list (make-asql-table :name "pc"
                               :columns (vector (make-colinfo :name "s" :type "TEXT"
                                                              :collation "BINARY"))))))
     "42P21" "collation mismatch")

    ;; 4. Conflicting inherited defaults -> 42P16 unless child overrides
    (let ((pd1 (make-asql-table :name "pd1"
                                :columns (vector (make-colinfo :name "d" :type "INT"
                                                               :default 1 :default-text "1"))))
          (pd2 (make-asql-table :name "pd2"
                                :columns (vector (make-colinfo :name "d" :type "INT"
                                                               :default 2 :default-text "2")))))
      (assert-sqlstate
       (lambda () (merge-inherited-columns db nil (list pd1 pd2)))
       "42P16" "conflicting inherited defaults without child default")
      (multiple-value-bind (merged _)
          (merge-inherited-columns
           db
           (list (make-colinfo :name "d" :type "INT" :default 3 :default-text "3"))
           (list pd1 pd2))
        (declare (ignore _))
        (assert-true (eql (colinfo-default (first merged)) 3)
                     "child default resolves conflicting parent defaults")))

    ;; 5. Generated column inheritance rules & invariants
    (let ((pg1 (make-asql-table
                :name "pg1"
                :columns (vector (make-colinfo :name "g" :type "INT"
                                               :generated-expr '(+ a 1)
                                               :generated-text "a + 1"
                                               :generated-stored-p t))))
          (pg2 (make-asql-table
                :name "pg2"
                :columns (vector (make-colinfo :name "g" :type "INT"
                                               :generated-expr '(+ a 2)
                                               :generated-text "a + 2"
                                               :generated-stored-p t))))
          (pd1 (make-asql-table
                :name "pd1"
                :columns (vector (make-colinfo :name "g" :type "INT"
                                               :default 9 :default-text "9"))))
          (pr1 (make-asql-table
                :name "pr1"
                :columns (vector (make-colinfo :name "g" :type "INT")))))
      ;; Conflicting parent generation expressions -> 42P16 unless child overrides
      (assert-sqlstate
       (lambda () (merge-inherited-columns db nil (list pg1 pg2)))
       "42P16" "conflicting parent gen exprs")
      ;; Parent generated + other parent default -> 42P16
      (assert-sqlstate
       (lambda () (merge-inherited-columns db nil (list pg1 pd1)))
       "42P16" "generated parent mixed with default parent")
      ;; Parent generated + child default -> 42P16
      (assert-sqlstate
       (lambda ()
         (merge-inherited-columns
          db
          (list (make-colinfo :name "g" :type "INT" :default 5 :default-text "5"))
          (list pg1)))
       "42P16" "child default cannot override generated parent")
      ;; Child generated overrides parent default cleanly (no stale default left behind)
      (multiple-value-bind (merged _)
          (merge-inherited-columns
           db
           (list (make-colinfo :name "g" :type "INT"
                               :generated-expr '(+ a 3)
                               :generated-text "a + 3"
                               :generated-stored-p t))
           (list pd1))
        (declare (ignore _))
        (let ((cg (first merged)))
          (assert-true (string= (colinfo-generated-text cg) "a + 3") "child gen expr kept")
          (assert-true (null (colinfo-default cg)) "parent default cleared")
          (assert-true (null (colinfo-default-text cg)) "parent default-text cleared")))
      ;; Regular parent (no default) + generated parent -> generated preserved, no default
      (multiple-value-bind (merged _)
          (merge-inherited-columns db nil (list pr1 pg1))
        (declare (ignore _))
        (let ((cg (first merged)))
          (assert-true (string= (colinfo-generated-text cg) "a + 1") "gen expr inherited")
          (assert-true (null (colinfo-default cg)) "no default on inherited gen col")))
      ;; Single child col with both default and generated -> 42P16
      (assert-sqlstate
       (lambda ()
         (merge-inherited-columns
          db
          (list (make-colinfo :name "g" :type "INT"
                              :default 1 :default-text "1"
                              :generated-expr '(+ a 1) :generated-text "a + 1"))
          nil))
       "42P16" "col cannot have both default and generated")
      ;; R2-03: Parent with both default and generated raises 42P16 in BOTH orders
      (let ((p-bad (make-asql-table
                    :name "p_bad"
                    :columns (vector (make-colinfo :name "g" :type "INT"
                                                   :default 1 :default-text "1"
                                                   :generated-expr '(+ a 1)
                                                   :generated-text "a + 1")))))
        (assert-sqlstate
         (lambda () (merge-inherited-columns db nil (list p-bad pr1)))
         "42P16" "first parent gen+default rejected")
        (assert-sqlstate
         (lambda () (merge-inherited-columns db nil (list pr1 p-bad)))
         "42P16" "later parent gen+default rejected"))
      ;; R2-04: Equal parsed AST expressions match despite whitespace text differences
      (let ((pg-ws (make-asql-table
                    :name "pg_ws"
                    :columns (vector (make-colinfo :name "g" :type "INT"
                                                   :generated-expr '(+ a 1)
                                                   :generated-text "a+1"
                                                   :generated-stored-p t))))
            (pd-ws1 (make-asql-table
                     :name "pd_ws1"
                     :columns (vector (make-colinfo :name "d" :type "INT"
                                                    :default '(+ 1 2)
                                                    :default-text "1 + 2"))))
            (pd-ws2 (make-asql-table
                     :name "pd_ws2"
                     :columns (vector (make-colinfo :name "d" :type "INT"
                                                    :default '(+ 1 2)
                                                    :default-text "1+2")))))
        (multiple-value-bind (m1 _)
            (merge-inherited-columns db nil (list pg1 pg-ws))
          (declare (ignore _))
          (assert-true (%pg-colinfo-generated-p (first m1)) "gen AST match ignores text ws"))
        (multiple-value-bind (m2 _)
            (merge-inherited-columns db nil (list pd-ws1 pd-ws2))
          (declare (ignore _))
          (assert-true (equal (colinfo-default (first m2)) '(+ 1 2))
                       "default AST match ignores text ws")))
      ;; R3: Case-sensitive string comparison in defaults and generated ASTs ('Foo' != 'foo')
      (let ((p-upper (make-asql-table
                      :name "p_upper"
                      :columns (vector (make-colinfo :name "s" :type "TEXT"
                                                     :default (make-lit-expr :value "Foo")
                                                     :default-text "'Foo'"))))
            (p-lower (make-asql-table
                      :name "p_lower"
                      :columns (vector (make-colinfo :name "s" :type "TEXT"
                                                     :default (make-lit-expr :value "foo")
                                                     :default-text "'foo'"))))
            (pg-upper (make-asql-table
                       :name "pg_upper"
                       :columns (vector (make-colinfo :name "g" :type "TEXT"
                                                      :generated-expr (make-lit-expr :value "Foo")
                                                      :generated-text "'Foo'"
                                                      :generated-stored-p t))))
            (pg-lower (make-asql-table
                       :name "pg_lower"
                       :columns (vector (make-colinfo :name "g" :type "TEXT"
                                                      :generated-expr (make-lit-expr :value "foo")
                                                      :generated-text "'foo'"
                                                      :generated-stored-p t)))))
        (assert-sqlstate
         (lambda () (merge-inherited-columns db nil (list p-upper p-lower)))
         "42P16" "default 'Foo' vs 'foo' conflicts (case-sensitive)")
        (assert-sqlstate
         (lambda () (merge-inherited-columns db nil (list pg-upper pg-lower)))
         "42P16" "generated 'Foo' vs 'foo' conflicts (case-sensitive)")))

    ;; NIL colinfo-name guard (no raw string-downcase crash)
    (assert-sqlstate
     (lambda ()
       (merge-inherited-columns
        db
        (list (make-colinfo :name nil :type "INT"))
        nil))
     "42601" "nil child colinfo-name rejected cleanly")
    (assert-sqlstate
     (lambda ()
       (merge-inherited-columns
        db
        nil
        (list (make-asql-table :name "p_nil"
                               :columns (vector (make-colinfo :name nil :type "INT"))))))
     "42601" "nil parent colinfo-name rejected cleanly")

    ;; 6. Duplicate child column -> 42701
    (assert-sqlstate
     (lambda () (merge-inherited-columns db
                                         (list (make-colinfo :name "dup" :type "INT")
                                               (make-colinfo :name "DUP" :type "INT"))
                                         nil))
     "42701" "duplicate child column")

    (format t "INHERITS_MERGE_COLS_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("INHERITS_MERGE_COLS_OK", out)

    def test_cleanup_tx_savepoint_and_snapshot_compat(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-sqlstate (fn expected msg)
           (let ((got nil))
             (handler-case (funcall fn)
               (sql-runtime-error (e)
                 (setq got (asql.util:asql-error-code e))))
             (unless (and got (string= got expected))
               (error "ASSERT-FAIL: ~A (expected ~A got ~S)" msg expected got))))
         (exec-sql (db sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
  (let ((db (open-db ":memory:")))
    (dolist (tbl '("p" "other_p" "c1" "c2" "gc" "solo_child" "other_child"
                   "tx_p" "tx_c" "sp_p" "sp_c" "sp_gc"))
      (exec-sql db (format nil "CREATE TABLE ~A (id INT)" tbl)))
    (exec-sql db "CREATE TEMP TABLE tc (id INT)")
    (exec-sql db "CREATE TEMP TABLE sp_tc (id INT)")
    (exec-sql db "CREATE TEMP TABLE snap_tc (id INT)")

    ;; 1. cleanup-inherits-on-drop semantics
    (register-inherits db "c1" '("p"))
    (register-inherits db "c2" '("p" "other_p"))
    (register-inherits db "gc" '("c1"))
    (register-inherits db "tc" '("p") :temp t)

    (assert-sqlstate
     (lambda () (cleanup-inherits-on-drop db "p"))
     "2BP01" "drop parent without cascade rejected")
    (assert-true (equal (find-inherits-parents db "c1") '(("p" . nil)))
                 "c1 intact after failed drop")
    (assert-true (equal (find-inherits-parents db "tc" :temp t) '(("p" . nil)))
                 "tc intact after failed drop")

    (register-inherits db "solo_child" '("other_p"))
    (assert-true (null (cleanup-inherits-on-drop db "solo_child")) "leaf drop returns nil")
    (assert-true (null (find-inherits-parents db "solo_child")) "solo_child removed")

    (register-inherits db "other_child" '("other_p"))
    (setf (asql-db-schema-dirty db) nil)
    (let ((dropped (cleanup-inherits-on-drop db "p" :cascade t)))
      (assert-true (asql-db-schema-dirty db) "cascade drop marks schema dirty")
      (assert-true (= (length dropped) 4) "4 descendants returned")
      (let ((i-gc (position '("gc" . nil) dropped :test #'equal))
            (i-c1 (position '("c1" . nil) dropped :test #'equal)))
        (assert-true (and i-gc i-c1 (< i-gc i-c1))
                     "cascade drop returns gc before c1"))
      (assert-true (member '("c2" . nil) dropped :test #'equal) "c2 returned")
      (assert-true (member '("tc" . t) dropped :test #'equal) "tc returned"))
    (assert-true (null (find-inherits-parents db "c1")) "c1 removed")
    (assert-true (null (find-inherits-parents db "c2")) "c2 removed")
    (assert-true (null (find-inherits-parents db "gc")) "gc removed")
    (assert-true (null (find-inherits-parents db "tc" :temp t)) "tc removed")
    (assert-true (equal (find-inherits-parents db "other_child") '(("other_p" . nil)))
                 "unrelated child intact")

    ;; 2. Transaction ROLLBACK undoes register-inherits
    (exec-sql db "BEGIN")
    (register-inherits db "tx_c" '("tx_p"))
    (assert-true (equal (find-inherits-parents db "tx_c") '(("tx_p" . nil)))
                 "visible in tx")
    (exec-sql db "ROLLBACK")
    (assert-true (null (find-inherits-parents db "tx_c")) "rolled back")

    ;; 3. SAVEPOINT / ROLLBACK TO SAVEPOINT / COMMIT for register + cascade drop
    (exec-sql db "BEGIN")
    (register-inherits db "sp_c" '("sp_p"))
    (exec-sql db "SAVEPOINT s1")
    (register-inherits db "sp_gc" '("sp_c"))
    (register-inherits db "sp_tc" '("sp_p") :temp t)
    (assert-true (equal (find-inherits-parents db "sp_gc") '(("sp_c" . nil)))
                 "sp_gc visible inside s1")
    (exec-sql db "ROLLBACK TO SAVEPOINT s1")
    (assert-true (null (find-inherits-parents db "sp_gc")) "sp_gc undone")
    (assert-true (null (find-inherits-parents db "sp_tc" :temp t)) "sp_tc undone")
    (assert-true (equal (find-inherits-parents db "sp_c") '(("sp_p" . nil)))
                 "sp_c retained")
    (exec-sql db "SAVEPOINT s2")
    (cleanup-inherits-on-drop db "sp_p" :cascade t)
    (assert-true (null (find-inherits-parents db "sp_c")) "sp_c dropped inside s2")
    (exec-sql db "ROLLBACK TO SAVEPOINT s2")
    (assert-true (equal (find-inherits-parents db "sp_c") '(("sp_p" . nil)))
                 "sp_c restored after cascade drop rollback")
    (exec-sql db "COMMIT")
    (assert-true (equal (find-inherits-parents db "sp_c") '(("sp_p" . nil)))
                 "sp_c persists after commit")

    ;; 4. 10-element snapshot deep-copy isolation & backwards compatibility
    (register-inherits db "snap_tc" '("sp_p") :temp t)
    (let ((snap10 (%type-catalog-snapshot db)))
      (assert-true (= (length snap10) 10) "10-element snapshot when inherits non-empty")
      ;; Mutate live catalog string directly and verify snapshot stays isolated
      (let* ((im (gethash db *db-inherits*))
             (ps (gethash "sp_c" im)))
        (setf (char (car (first ps)) 0) #\Q))
      (%type-catalog-restore db (cons nil nil))
      (assert-true (null (find-inherits-parents db "sp_c")) "dotted pair clears inherits")
      (assert-true (null (find-inherits-parents db "snap_tc" :temp t)) "dotted pair clears temp inherits")
      (%type-catalog-restore db (list nil nil))
      (assert-true (null (find-inherits-parents db "sp_c")) "2-elem list safe")
      (%type-catalog-restore db (list nil nil nil nil))
      (assert-true (null (find-inherits-parents db "sp_c")) "4-elem list safe")
      (%type-catalog-restore db (list nil nil nil nil nil nil))
      (assert-true (null (find-inherits-parents db "sp_c")) "6-elem list safe")
      (%type-catalog-restore db (list nil nil nil nil nil nil nil nil))
      (assert-true (null (find-inherits-parents db "sp_c")) "8-elem list safe")
      (%type-catalog-restore db snap10)
      (assert-true (equal (find-inherits-parents db "sp_c") '(("sp_p" . nil)))
                   "10-elem snapshot restores uncorrupted perm inherits")
      (assert-true (equal (find-inherits-parents db "snap_tc" :temp t) '(("sp_p" . nil)))
                   "10-elem snapshot restores temp inherits")
      ;; Mutate live catalog after restore and verify snap10 itself is still clean
      (let* ((im (gethash db *db-inherits*))
             (ps (gethash "sp_c" im)))
        (setf (char (car (first ps)) 0) #\W))
      (%type-catalog-restore db snap10)
      (assert-true (equal (find-inherits-parents db "sp_c") '(("sp_p" . nil)))
                   "restore deep-copies snapshot contents"))

    (format t "INHERITS_TX_COMPAT_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("INHERITS_TX_COMPAT_OK", out)

    def test_sqlite_dialect_parity(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:"))
      (r-err nil)
      (m-err nil)
      (d-err nil))
  (handler-case (register-inherits db "c" '("p"))
    (sql-unsupported-error () (setq r-err t)))
  (handler-case (merge-inherited-columns db nil nil)
    (sql-unsupported-error () (setq m-err t)))
  (handler-case (cleanup-inherits-on-drop db "p")
    (sql-unsupported-error () (setq d-err t)))
  (unless (and r-err m-err d-err
               (null (find-inherits-parents db "c"))
               (null (collect-inherits-descendants db "p")))
    (error "expected sql-unsupported-error on mutators and NIL on lookups in sqlite dialect"))
  (format t "INHERITS_SQLITE_PARITY_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("INHERITS_SQLITE_PARITY_OK", out)


if __name__ == "__main__":
    unittest.main()
