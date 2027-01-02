#!/usr/bin/env python3
"""Wave 45 S216 tests: PostgreSQL table inheritance catalog helpers.

Covers src/exec/ddl.lisp:
1. *db-inherits* / *db-temp-inherits* weak maps & immutable register-inherits
   - schema scoping (42501/3F000/42601), duplicate parent (42710), view parent (42809)
   - cross-persistence rules (permanent cannot inherit temp -> 42P16; temp can inherit perm)
   - self-inheritance & multi-hop cycle rejection (42P17)
   - db-mark-schema-dirty set for permanent entries, untouched for temp entries
2. find-inherits-parents (immutable copy) and collect-inherits-descendants
   - returns (lower-name . temp-p) conses, cycle-safe DFS, excludes root
   - diamond inheritance deduplication & cross-persistence children
3. merge-inherited-columns
   - accepts list OR vector of colinfo; returns (VALUES merged-colinfo-list inherited-checks)
   - parent columns before child's own columns (PG 17.12 ordering)
   - NOT NULL OR'd, DEFAULT preserved when child has none / child overrides parent
   - incompatible declared type families -> 42804; compatible aliases accepted
   - PK/UNIQUE/FK not inherited; table & column CHECKs merged without duplicates
   - duplicate child column -> 42701; parent colinfo immutability
4. cleanup-inherits-on-drop
   - rejects dropping parent with children without CASCADE -> 2BP01 (atomic)
   - removes child entry on drop without CASCADE
   - removes descendant entries and returns (lower-name . temp-p) conses with CASCADE
5. Transaction ROLLBACK, SAVEPOINT / ROLLBACK TO SAVEPOINT / COMMIT atomicity
   - 10-element snapshot when inherits entries exist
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
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
  (let ((db (open-db ":memory:")))
    ;; 1. Schema / argument validation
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
     (lambda () (register-inherits db "c" '("p" "P")))
     "42710" "duplicate parent rejected")
    (assert-sqlstate
     (lambda () (register-inherits db "c" '("c")))
     "42P17" "self-inheritance rejected")

    ;; Empty parent list is a safe no-op
    (assert-true (null (register-inherits db "noop" nil)) "empty parent list no-op")
    (assert-true (null (find-inherits-parents db "noop")) "noop not stored")

    ;; 2. View parent rejected with 42809
    (exec-sql db "CREATE VIEW v_parent AS SELECT 1 AS id")
    (assert-sqlstate
     (lambda () (register-inherits db "c_view" '("v_parent")))
     "42809" "cannot inherit from view")

    ;; 3. Permanent entries mark schema dirty; temp entries do not
    (setf (asql-db-schema-dirty db) nil)
    (register-inherits db "TEMP_CHILD" '("BASE") :temp t)
    (assert-true (null (asql-db-schema-dirty db)) "temp inherits does not dirty schema")
    (assert-true (equal (find-inherits-parents db "temp_child" :temp t)
                        '(("base" . nil)))
                 "temp child can inherit perm parent")

    (register-inherits db "Mid_A" '("BASE"))
    (assert-true (asql-db-schema-dirty db) "perm inherits marks schema dirty")
    (assert-true (equal (find-inherits-parents db "mid_a") '(("base" . nil)))
                 "perm parent stored lowercased")

    ;; Immutability check: mutating returned list must not corrupt catalog
    (let ((ps (find-inherits-parents db "mid_a")))
      (setf (car (first ps)) "CORRUPTED")
      (setf (cdr ps) '(("junk" . t))))
    (assert-true (equal (find-inherits-parents db "mid_a") '(("base" . nil)))
                 "find-inherits-parents returns immutable copy")

    ;; 4. Cross-persistence checks
    (exec-sql db "CREATE TEMP TABLE tparent (id INT)")
    (assert-sqlstate
     (lambda () (register-inherits db "perm_bad" '("pg_temp.tparent")))
     "42P16" "perm cannot inherit explicit pg_temp parent")
    (assert-sqlstate
     (lambda () (register-inherits db "perm_bad" '("tparent")))
     "42P16" "perm cannot inherit resolved temp parent")
    ;; Same name exists in public and pg_temp: explicit public. qualifies perm
    (exec-sql db "CREATE TABLE tparent (id INT)")
    (register-inherits db "perm_ok" '("public.tparent"))
    (assert-true (equal (find-inherits-parents db "perm_ok") '(("tparent" . nil)))
                 "explicit public. selects perm over temp shadow")

    ;; 5. Multi-hop cycles rejected with 42P17
    (register-inherits db "mid_b" '("base"))
    (register-inherits db "leaf" '("mid_a" "mid_b"))
    (assert-sqlstate
     (lambda () (register-inherits db "base" '("leaf")))
     "42P17" "3-hop cycle rejected")
    (assert-sqlstate
     (lambda () (register-inherits db "mid_a" '("leaf")))
     "42P17" "2-hop cycle rejected")

    ;; 6. Diamond & cross-persistence collect-inherits-descendants (excludes root)
    (let ((desc (collect-inherits-descendants db "base")))
      (assert-true (not (member '("base" . nil) desc :test #'equal)) "root excluded")
      (assert-true (= (length desc) 4) "4 unique descendants across perm+temp")
      (assert-true (member '("mid_a" . nil) desc :test #'equal) "mid_a present")
      (assert-true (member '("mid_b" . nil) desc :test #'equal) "mid_b present")
      (assert-true (member '("leaf" . nil) desc :test #'equal) "leaf deduplicated")
      (assert-true (member '("temp_child" . t) desc :test #'equal) "temp_child present"))

    ;; 7. Cycle-safe DFS even if catalog contains a pre-existing cycle
    (let ((mht (db-main-inherits db)))
      (setf (gethash "cyc_a" mht) '(("cyc_b" . nil)))
      (setf (gethash "cyc_b" mht) '(("cyc_a" . nil))))
    (let ((desc (collect-inherits-descendants db "cyc_a")))
      (assert-true (equal desc '(("cyc_b" . nil))) "cycle-safe DFS excludes root"))

    (format t "INHERITS_REG_LOOKUP_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("INHERITS_REG_LOOKUP_OK", out)

    def test_merge_inherited_columns(self) -> None:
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
  (let* ((db (open-db ":memory:"))
         (p1 (make-asql-table
              :name "p1"
              :columns (vector
                        (make-colinfo :name "id" :type "INT" :type-given t
                                      :primary-key t :pk-ordinal 1 :unique t :not-null t)
                        (make-colinfo :name "label" :type "TEXT" :type-given t
                                      :default "anon" :default-text "'anon'"
                                      :checks '((chk-p1-label)))
                        (make-colinfo :name "tags" :type "INT[]" :type-given t))
              :checks '((tbl-chk-shared) (tbl-chk-p1))))
         (p2 (make-asql-table
              :name "p2"
              :columns (vector
                        (make-colinfo :name "LABEL" :type "VARCHAR(40)" :type-given t
                                      :not-null t :default "p2def" :default-text "'p2def'"
                                      :checks '((chk-p1-label) (chk-p2-label)))
                        (make-colinfo :name "score" :type "BIGINT" :type-given t
                                      :default 10 :default-text "10")
                        (make-colinfo :name "ts" :type "TIMESTAMPTZ" :type-given t))
              :checks '((tbl-chk-shared) (tbl-chk-p2))))
         ;; Pass child-cols as a vector to verify vector+list support.
         (child-vec (vector
                     (make-colinfo :name "label" :type "TEXT" :type-given t
                                   :not-null nil :checks '((chk-child-label)))
                     (make-colinfo :name "score" :type "INT4" :type-given t
                                   :default 42 :default-text "42")
                     (make-colinfo :name "tags" :type "_int4" :type-given t)
                     (make-colinfo :name "ts" :type "timestamp with time zone" :type-given t)
                     (make-colinfo :name "own_col" :type "BOOL" :type-given t :unique t))))
    (multiple-value-bind (merged checks)
        (merge-inherited-columns db child-vec (list p1 p2))
      ;; Ordering: p1(id, label, tags), p2(score, ts), child(own_col)
      (assert-true (equal (mapcar #'colinfo-name merged)
                          '("id" "label" "tags" "score" "ts" "own_col"))
                   "PG 17.12 column ordering")
      ;; Deduped table-level checks
      (assert-true (equal checks '((tbl-chk-shared) (tbl-chk-p1) (tbl-chk-p2)))
                   "deduplicated inherited table checks")
      ;; PK / UNIQUE not inherited on id; child unique preserved on own_col
      (let ((cid (first merged))
            (clabel (second merged))
            (cscore (fourth merged))
            (cown (sixth merged)))
        (assert-true (null (colinfo-primary-key cid)) "PK not inherited")
        (assert-true (null (colinfo-unique cid)) "UNIQUE not inherited")
        (assert-true (colinfo-not-null cid) "NOT NULL inherited on id")
        ;; NOT NULL OR'd across p1(nil), p2(t), child(nil) -> t
        (assert-true (colinfo-not-null clabel) "NOT NULL OR'd")
        ;; Child has no default -> preserves first parent's default ('anon')
        (assert-true (equal (colinfo-default clabel) "anon") "parent default preserved")
        (assert-true (equal (colinfo-checks clabel)
                            '((chk-p1-label) (chk-p2-label) (chk-child-label)))
                     "column checks merged without duplicates")
        ;; Child default overrides parent default (42 beats 10)
        (assert-true (eql (colinfo-default cscore) 42) "child default overrides parent")
        (assert-true (colinfo-unique cown) "child unique preserved"))
      ;; Parent colinfo must not be mutated
      (let ((orig-label (aref (asql-table-columns p1) 1)))
        (assert-true (null (colinfo-not-null orig-label)) "p1 colinfo not mutated")
        (assert-true (equal (colinfo-checks orig-label) '((chk-p1-label)))
                     "p1 checks not mutated")))

    ;; Incompatible type families -> 42804
    (let ((p-int (make-asql-table
                  :name "p_int"
                  :columns (vector (make-colinfo :name "x" :type "INT"))))
          (p-arr (make-asql-table
                  :name "p_arr"
                  :columns (vector (make-colinfo :name "x" :type "INT[]"))))
          (p-enum (make-asql-table
                   :name "p_enum"
                   :columns (vector (make-colinfo :name "x" :type "my_enum")))))
      (assert-sqlstate
       (lambda () (merge-inherited-columns db (list (make-colinfo :name "x" :type "TEXT")) (list p-int)))
       "42804" "int vs text")
      (assert-sqlstate
       (lambda () (merge-inherited-columns db (list (make-colinfo :name "x" :type "NUMERIC")) (list p-int)))
       "42804" "int vs numeric")
      (assert-sqlstate
       (lambda () (merge-inherited-columns db (list (make-colinfo :name "x" :type "BOOL")) (list p-int)))
       "42804" "int vs bool")
      (assert-sqlstate
       (lambda () (merge-inherited-columns db (list (make-colinfo :name "x" :type "TEXT[]")) (list p-arr)))
       "42804" "int[] vs text[]")
      (assert-sqlstate
       (lambda () (merge-inherited-columns db (list (make-colinfo :name "x" :type "INT")) (list p-arr)))
       "42804" "int[] vs int")
      (assert-sqlstate
       (lambda () (merge-inherited-columns db (list (make-colinfo :name "x" :type "other_enum")) (list p-enum)))
       "42804" "custom enum mismatch")
      ;; Parent vs parent mismatch
      (assert-sqlstate
       (lambda () (merge-inherited-columns db nil (list p-int (make-asql-table
                                                               :name "p_txt"
                                                               :columns (vector (make-colinfo :name "x" :type "TEXT"))))))
       "42804" "parent-parent conflict")
      ;; Duplicate child column -> 42701
      (assert-sqlstate
       (lambda () (merge-inherited-columns db
                                           (list (make-colinfo :name "dup" :type "INT")
                                                 (make-colinfo :name "DUP" :type "INT"))
                                           nil))
       "42701" "duplicate child column"))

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
    ;; 1. cleanup-inherits-on-drop semantics
    (register-inherits db "c1" '("p"))
    (register-inherits db "c2" '("p" "other_p"))
    (register-inherits db "gc" '("c1"))
    (register-inherits db "tc" '("p") :temp t)

    ;; Rejects dropping parent with children without CASCADE (atomic)
    (assert-sqlstate
     (lambda () (cleanup-inherits-on-drop db "p"))
     "2BP01" "drop parent without cascade rejected")
    (assert-true (equal (find-inherits-parents db "c1") '(("p" . nil)))
                 "c1 intact after failed drop")
    (assert-true (equal (find-inherits-parents db "tc" :temp t) '(("p" . nil)))
                 "tc intact after failed drop")

    ;; Dropping leaf child removes its own entry without CASCADE
    (register-inherits db "solo_child" '("other_p"))
    (assert-true (null (cleanup-inherits-on-drop db "solo_child")) "leaf drop returns nil")
    (assert-true (null (find-inherits-parents db "solo_child")) "solo_child removed")

    ;; Dropping parent with CASCADE removes all descendants & leaves unrelated intact
    (register-inherits db "other_child" '("other_p"))
    (setf (asql-db-schema-dirty db) nil)
    (let ((dropped (cleanup-inherits-on-drop db "p" :cascade t)))
      (assert-true (asql-db-schema-dirty db) "cascade drop marks schema dirty")
      (assert-true (= (length dropped) 4) "4 descendants returned")
      (assert-true (member '("c1" . nil) dropped :test #'equal) "c1 returned")
      (assert-true (member '("c2" . nil) dropped :test #'equal) "c2 returned")
      (assert-true (member '("gc" . nil) dropped :test #'equal) "gc returned")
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

    ;; 4. 10-element snapshot & backwards compatibility (dotted pair, 2/4/6/8-element lists)
    (register-inherits db "snap_tc" '("sp_p") :temp t)
    (let ((snap10 (%type-catalog-snapshot db)))
      (assert-true (= (length snap10) 10) "10-element snapshot when inherits non-empty")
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
                   "10-elem snapshot restores perm inherits")
      (assert-true (equal (find-inherits-parents db "snap_tc" :temp t) '(("sp_p" . nil)))
                   "10-elem snapshot restores temp inherits"))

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
