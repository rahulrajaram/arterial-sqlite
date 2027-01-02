#!/usr/bin/env python3
"""Wave 46 S222 tests: PostgreSQL transactional schema catalog.

Covers src/exec/ddl.lisp:
1. Exported API contract from ASQL.EXEC:
   register-schema, schema-exists-p, list-schemas, drop-schema
2. *db-schemas* weak map, locking, and deep-copy isolation
3. register-schema validation (42601, 42939, 42P06), IF NOT EXISTS, AUTHORIZATION,
   db-mark-schema-dirty, and return/input string immutability
4. schema-exists-p and list-schemas (built-ins + registered, sorted fresh copy)
5. drop-schema atomic multi-name validation (42601, 42501, 3F000, 2BP01),
   exact prefix boundary, all 7 dependent object kinds, CASCADE cleanup of
   catalog-owned entries, physical table/view preservation for caller/engine,
   and `public' drop + recreate via internal tombstone
6. Transaction ROLLBACK, SAVEPOINT / ROLLBACK TO SAVEPOINT / COMMIT
7. Snapshot lengths (8 / 10 / 11), deep-copy isolation, and backwards compatibility
   with NIL, dotted pair, and 2/4/6/8/10/12-element snapshots
8. SQLite dialect parity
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


class TestW46S222SchemaCatalog(unittest.TestCase):
    def test_exports_register_lookup_and_list(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond
             (error "ASSERT FAILED: ~A" msg)))
         (assert-err-code (thunk expected-code msg)
           (let ((got nil))
             (handler-case (funcall thunk)
               (sql-runtime-error (c)
                 (setq got (asql.util:asql-error-code c))))
             (unless (and got (string= got expected-code))
               (error "ASSERT ERR FAILED (~A): expected ~A got ~A"
                      msg expected-code got)))))
  ;; 1. Symbols are exported from ASQL.EXEC
  (dolist (sname '("REGISTER-SCHEMA" "SCHEMA-EXISTS-P" "LIST-SCHEMAS" "DROP-SCHEMA"))
    (multiple-value-bind (sym status) (find-symbol sname '#:asql.exec)
      (assert-true (and sym (eq status :external))
                   (format nil "~A should be exported from ASQL.EXEC (got ~S)" sname status))))

  (let ((db (open-db ":memory:")))
    ;; 2. Built-ins exist and list-schemas returns sorted fresh copies
    (dolist (b '("information_schema" "pg_catalog" "pg_temp" "public"))
      (assert-true (eq t (schema-exists-p db b)) (format nil "builtin ~A exists" b)))
    (assert-true (eq t (schema-exists-p db "  PUBLIC  ")) "case-insensitive trimmed exists")
    (assert-true (null (schema-exists-p db nil)) "nil returns nil")
    (assert-true (null (schema-exists-p db "")) "empty returns nil")
    (assert-true (null (schema-exists-p db "   ")) "ws returns nil")
    (assert-true (null (schema-exists-p db 123)) "non-string returns nil")
    (assert-true (null (schema-exists-p db "no_such_schema")) "unknown returns nil")
    (assert-true (null (schema-exists-p db "a.b")) "dotted name returns nil")

    (let ((ls (list-schemas db)))
      (assert-true (equal ls '("information_schema" "pg_catalog" "pg_temp" "public"))
                   "initial built-in list sorted")
      (setf (char (first ls) 0) #\Z)
      (setf (car ls) "mutated")
      (assert-true (equal (list-schemas db)
                          '("information_schema" "pg_catalog" "pg_temp" "public"))
                   "mutating list-schemas output does not corrupt catalog"))

    ;; 3. register-schema validation errors
    (assert-err-code (lambda () (register-schema db nil)) "42601" "nil name")
    (assert-err-code (lambda () (register-schema db "")) "42601" "empty name")
    (assert-err-code (lambda () (register-schema db "   ")) "42601" "ws name")
    (assert-err-code (lambda () (register-schema db 42)) "42601" "non-string name")
    (assert-err-code (lambda () (register-schema db "a.b")) "42601" "dotted name")
    (assert-err-code (lambda () (register-schema db "pg_foo")) "42939" "pg_ prefix")
    (assert-err-code (lambda () (register-schema db "PG_BAR")) "42939" "PG_ prefix")
    (assert-err-code (lambda () (register-schema db "pg_")) "42939" "bare pg_")
    (assert-err-code (lambda () (register-schema db "pg_catalog")) "42939" "pg_catalog rejected")
    (assert-err-code (lambda () (register-schema db "pg_foo" :if-not-exists t))
                     "42939" "pg_ rejected even with if-not-exists")
    (assert-err-code (lambda () (register-schema db "pg_catalog" :if-not-exists t))
                     "42939" "pg_catalog rejected even with if-not-exists")
    (assert-err-code (lambda () (register-schema db "auth_bad" :authorization ""))
                     "42601" "empty authorization")
    (assert-err-code (lambda () (register-schema db "auth_bad2" :authorization "   "))
                     "42601" "ws authorization")
    (assert-err-code (lambda () (register-schema db "auth_bad3" :authorization t))
                     "42601" "non-string authorization")
    (assert-true (null (schema-exists-p db "auth_bad")) "invalid auth did not register")

    ;; Built-ins without pg_ prefix -> 42P06 or NIL with if-not-exists
    (assert-err-code (lambda () (register-schema db "public")) "42P06" "public exists")
    (assert-true (null (register-schema db "public" :if-not-exists t))
                 "public if-not-exists returns nil")
    (assert-err-code (lambda () (register-schema db "information_schema"))
                     "42P06" "information_schema exists")
    (assert-true (null (register-schema db "information_schema" :if-not-exists t))
                 "information_schema if-not-exists returns nil")

    ;; 4. Successful registration, dirty mark, duplicate check, and deep-copy isolation
    (setf (asql-db-schema-dirty db) nil)
    (let* ((raw-name (copy-seq "  App_Main  "))
           (raw-auth (copy-seq "  Alice  "))
           (ret (register-schema db raw-name :authorization raw-auth)))
      (assert-true (asql-db-schema-dirty db) "register-schema marks db schema dirty")
      (assert-true (equal ret '(:name "app_main" :authorization "Alice"))
                   "canonical plist returned")
      ;; Mutate caller inputs and returned plist/strings
      (setf (char raw-name 2) #\X)
      (setf (char raw-auth 2) #\Y)
      (setf (char (getf ret :name) 0) #\Q)
      (setf (char (getf ret :authorization) 0) #\Z)
      (setf (getf ret :name) "hacked")
      (let* ((ht (gethash db *db-schemas*))
             (stored (gethash "app_main" ht)))
        (assert-true (equal stored '(:name "app_main" :authorization "Alice"))
                     "stored entry unaffected by input/output mutation")))

    (assert-true (eq t (schema-exists-p db "app_main")) "app_main exists")
    (assert-true (eq t (schema-exists-p db "APP_MAIN")) "APP_MAIN exists")
    (assert-err-code (lambda () (register-schema db "APP_MAIN")) "42P06" "duplicate raises 42P06")
    (assert-true (null (register-schema db "APP_MAIN" :if-not-exists t))
                 "duplicate if-not-exists returns nil")

    (register-schema db "zebra")
    (assert-true (equal (list-schemas db)
                        '("app_main" "information_schema" "pg_catalog" "pg_temp" "public" "zebra"))
                 "list-schemas merges built-ins and registered sorted")
    (format t "SCHEMA_REGISTER_LOOKUP_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("SCHEMA_REGISTER_LOOKUP_OK", out)

    def test_drop_schema_atomic_dependents_and_public(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond
             (error "ASSERT FAILED: ~A" msg)))
         (assert-err-code (thunk expected-code msg)
           (let ((got nil))
             (handler-case (funcall thunk)
               (sql-runtime-error (c)
                 (setq got (asql.util:asql-error-code c))))
             (unless (and got (string= got expected-code))
               (error "ASSERT ERR FAILED (~A): expected ~A got ~A"
                      msg expected-code got)))))
  (let ((db (open-db ":memory:")))
    ;; Validation errors
    (assert-err-code (lambda () (drop-schema db "s1")) "42601" "non-list names")
    (assert-err-code (lambda () (drop-schema db '("s1" . 42))) "42601" "dotted improper list")
    (let ((cyc (list "s1")))
      (setf (cdr cyc) cyc)
      (assert-err-code (lambda () (drop-schema db cyc)) "42601" "1-node circular list"))
    (let ((cyc2 (list "s1" "s2")))
      (setf (cddr cyc2) cyc2)
      (assert-err-code (lambda () (drop-schema db cyc2)) "42601" "2-node circular list"))
    (assert-err-code (lambda () (drop-schema db '(""))) "42601" "empty name")
    (assert-err-code (lambda () (drop-schema db '("a.b"))) "42601" "dotted name")
    (setf (asql-db-schema-dirty db) nil)
    (assert-true (null (drop-schema db nil)) "empty list no-op")
    (assert-true (null (asql-db-schema-dirty db)) "empty list does not mark dirty")
    (assert-true (null (drop-schema db '("missing") :if-exists t)) "if-exists no-op")
    (assert-true (null (asql-db-schema-dirty db)) "if-exists miss does not mark dirty")
    (assert-err-code (lambda () (drop-schema db '("missing"))) "3F000" "missing schema")

    ;; System schemas rejected even with if-exists + cascade
    (dolist (sys '("pg_catalog" "pg_temp" "information_schema"))
      (assert-err-code (lambda () (drop-schema db (list sys))) "42501"
                       (format nil "drop ~A rejected" sys))
      (assert-err-code (lambda () (drop-schema db (list sys) :if-exists t :cascade t)) "42501"
                       (format nil "drop ~A rejected even with if-exists+cascade" sys)))

    ;; Atomic multi-name validation: no partial mutation
    (register-schema db "empty_a")
    (register-schema db "empty_b")
    (assert-err-code (lambda () (drop-schema db '("empty_a" "missing"))) "3F000"
                     "missing second name fails atomically")
    (assert-true (schema-exists-p db "empty_a") "empty_a untouched after 3F000")
    (assert-err-code (lambda () (drop-schema db '("empty_a" "pg_catalog"))) "42501"
                     "system second name fails atomically")
    (assert-true (schema-exists-p db "empty_a") "empty_a untouched after 42501")

    ;; Prefix boundary: schema "s" must NOT match "s2.tbl"
    (register-schema db "s")
    (setf (gethash "s2.tbl" (asql-db-tables db)) :dummy-table)
    (assert-true (null (drop-schema db '("s"))) "s2.tbl does not block dropping s")
    (assert-true (null (schema-exists-p db "s")) "s dropped")
    (remhash "s2.tbl" (asql-db-tables db))

    ;; Dependents across all 7 catalogs + mixed-case table key
    (register-schema db "dep_s")
    (setf (gethash "dep_s.t1" (asql-db-tables db)) :tbl-stub)
    (setf (gethash "DEP_S.T2" (asql-db-tables db)) :tbl-stub)
    (setf (gethash "dep_s.v1" (asql-db-views db)) :view-stub)
    (setf (gethash "dep_s.ty1" (db-main-types db)) (make-asql-type :name "ty1" :schema "dep_s"))
    (setf (gethash "dep_s.dm1" (db-main-domains db)) (make-asql-domain :name "dm1" :schema "dep_s"))
    (setf (gethash "dep_s.pt1" (db-main-partitions db))
          (make-asql-partition-def :parent "dep_s.pt1" :strategy :range :key-cols '("id")))
    (setf (gethash "dep_s.fn1" (db-main-functions db))
          (list (make-asql-func-def :name "fn1" :schema "dep_s")))
    (setf (gethash "dep_s.ch1" (db-main-inherits db)) (list (cons "dep_s.t1" nil)))

    ;; Atomic RESTRICT across ("empty_a" "dep_s")
    (assert-err-code (lambda () (drop-schema db '("empty_a" "dep_s"))) "2BP01"
                     "restrict blocks dropping dep_s")
    (assert-true (schema-exists-p db "empty_a") "empty_a untouched after 2BP01")
    (assert-true (schema-exists-p db "dep_s") "dep_s untouched after 2BP01")
    (assert-true (gethash "dep_s.ty1" (db-main-types db)) "dep_s.ty1 untouched")

    ;; CASCADE returns all 7 kinds, removes schema + catalog-owned entries,
    ;; leaves physical tables/views for caller/engine, and deep-copies strings
    (let ((deps (drop-schema db '("dep_s" "DEP_S") :cascade t)))
      (assert-true (equal deps
                          '((:table . "DEP_S.T2")
                            (:table . "dep_s.t1")
                            (:view . "dep_s.v1")
                            (:type . "dep_s.ty1")
                            (:domain . "dep_s.dm1")
                            (:partition . "dep_s.pt1")
                            (:function . "dep_s.fn1")
                            (:inherits . "dep_s.ch1")))
                   (format nil "unexpected deps: ~S" deps))
      ;; Mutate returned string and confirm physical table key untouched
      (setf (char (cdr (second deps)) 0) #\X)
      (assert-true (gethash "dep_s.t1" (asql-db-tables db)) "physical table retained for engine")
      (assert-true (gethash "dep_s.v1" (asql-db-views db)) "physical view retained for engine"))
    (assert-true (null (schema-exists-p db "dep_s")) "dep_s removed")
    (assert-true (null (gethash "dep_s.ty1" (db-main-types db))) "type removed")
    (assert-true (null (gethash "dep_s.dm1" (db-main-domains db))) "domain removed")
    (assert-true (null (gethash "dep_s.pt1" (db-main-partitions db))) "partition removed")
    (assert-true (null (gethash "dep_s.fn1" (db-main-functions db))) "function removed")
    (assert-true (null (gethash "dep_s.ch1" (db-main-inherits db))) "inherits removed")

    ;; Drop empty schema (also verifies case-insensitive duplicate dedup)
    (assert-true (null (drop-schema db '("empty_a" "EMPTY_A"))) "drop empty returns nil")
    (assert-true (null (schema-exists-p db "empty_a")) "empty_a dropped")

    ;; Drop & recreate built-in `public' (unqualified objects belong to public)
    (setf (gethash "unqual_tbl" (asql-db-tables db)) :tbl-stub)
    (assert-err-code (lambda () (drop-schema db '("public"))) "2BP01"
                     "unqualified table blocks dropping public")
    (let ((pdeps (drop-schema db '("public") :cascade t)))
      (assert-true (equal pdeps '((:table . "unqual_tbl")))
                   "public cascade reports unqualified table"))
    (assert-true (null (schema-exists-p db "public")) "public dropped")
    (assert-true (not (member "public" (list-schemas db) :test #'string=))
                 "public absent from list-schemas after drop")
    (assert-err-code (lambda () (drop-schema db '("public"))) "3F000"
                     "dropping already-dropped public raises 3F000")
    (assert-true (null (drop-schema db '("public") :if-exists t))
                 "dropping already-dropped public with if-exists returns nil")
    (let ((recreated (register-schema db "public" :authorization "pg_owner")))
      (assert-true (equal recreated '(:name "public" :authorization "pg_owner"))
                   "public recreated without :dropped key"))
    (assert-true (eq t (schema-exists-p db "public")) "public exists again")
    (assert-true (member "public" (list-schemas db) :test #'string=)
                 "public back in list-schemas")
    (format t "SCHEMA_DROP_AND_PUBLIC_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("SCHEMA_DROP_AND_PUBLIC_OK", out)

    def test_tx_rollback_savepoint_and_snapshot_compat(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond
             (error "ASSERT FAILED: ~A" msg)))
         (exec-sql (db sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
  (let ((db (open-db ":memory:")))
    ;; 1. 8-element snapshot when only types exist; 10-element when inherits exist
    (setf (gethash "t_only" (db-main-types db)) (make-asql-type :name "t_only"))
    (let ((snap8 (%type-catalog-snapshot db)))
      (assert-true (= (length snap8) 8) "8-element snapshot without inherits or schemas"))
    (setf (gethash "child_tbl" (db-main-inherits db)) (list (cons "parent_tbl" nil)))
    (let ((snap10 (%type-catalog-snapshot db)))
      (assert-true (= (length snap10) 10) "10-element snapshot with inherits and no schemas"))

    ;; 2. Transaction ROLLBACK undoes register-schema
    (exec-sql db "BEGIN")
    (register-schema db "tx_s" :authorization "alice")
    (assert-true (schema-exists-p db "tx_s") "tx_s visible in tx")
    (exec-sql db "ROLLBACK")
    (assert-true (null (schema-exists-p db "tx_s")) "tx_s rolled back")

    ;; 3. ROLLBACK undoes drop-schema of `public'
    (exec-sql db "BEGIN")
    (drop-schema db '("public") :cascade t)
    (assert-true (null (schema-exists-p db "public")) "public dropped inside tx")
    (exec-sql db "ROLLBACK")
    (assert-true (schema-exists-p db "public") "public restored on rollback")

    ;; 4. SAVEPOINT / ROLLBACK TO SAVEPOINT / COMMIT (including cascade catalog removal)
    (exec-sql db "BEGIN")
    (register-schema db "sp_s" :authorization "bob")
    (setf (gethash "sp_s.ty" (db-main-types db)) (make-asql-type :name "ty" :schema "sp_s"))
    (exec-sql db "SAVEPOINT s1")
    (register-schema db "sp_s2")
    (assert-true (schema-exists-p db "sp_s2") "sp_s2 visible inside s1")
    (exec-sql db "ROLLBACK TO SAVEPOINT s1")
    (assert-true (null (schema-exists-p db "sp_s2")) "sp_s2 undone")
    (assert-true (schema-exists-p db "sp_s") "sp_s kept")
    (exec-sql db "SAVEPOINT s2")
    (drop-schema db '("sp_s") :cascade t)
    (assert-true (null (schema-exists-p db "sp_s")) "sp_s dropped inside s2")
    (assert-true (null (gethash "sp_s.ty" (db-main-types db))) "sp_s.ty dropped inside s2")
    (exec-sql db "ROLLBACK TO SAVEPOINT s2")
    (assert-true (schema-exists-p db "sp_s") "sp_s restored after savepoint rollback")
    (assert-true (gethash "sp_s.ty" (db-main-types db)) "sp_s.ty restored after savepoint rollback")
    (exec-sql db "COMMIT")
    (assert-true (schema-exists-p db "sp_s") "sp_s persisted after commit")

    ;; 5. 11-element snapshot deep-copy isolation & backwards compatibility
    (let ((snap11 (%type-catalog-snapshot db)))
      (assert-true (= (length snap11) 11) "11-element snapshot when schemas non-empty")
      ;; Mutate live schema entry strings directly; snapshot must stay clean
      (let* ((ht (gethash db *db-schemas*))
             (entry (gethash "sp_s" ht)))
        (setf (char (getf entry :name) 0) #\Q)
        (setf (char (getf entry :authorization) 0) #\W))
      ;; Older snapshot shapes clear *db-schemas*
      (%type-catalog-restore db nil)
      (assert-true (null (schema-exists-p db "sp_s")) "nil clears schemas")
      (%type-catalog-restore db (cons nil nil))
      (assert-true (null (schema-exists-p db "sp_s")) "dotted pair clears schemas")
      (%type-catalog-restore db (list nil nil))
      (assert-true (null (schema-exists-p db "sp_s")) "2-elem list clears schemas")
      (%type-catalog-restore db (list nil nil nil nil))
      (assert-true (null (schema-exists-p db "sp_s")) "4-elem list clears schemas")
      (%type-catalog-restore db (list nil nil nil nil nil nil))
      (assert-true (null (schema-exists-p db "sp_s")) "6-elem list clears schemas")
      (%type-catalog-restore db (list nil nil nil nil nil nil nil nil))
      (assert-true (null (schema-exists-p db "sp_s")) "8-elem list clears schemas")
      (%type-catalog-restore db (list nil nil nil nil nil nil nil nil nil nil))
      (assert-true (null (schema-exists-p db "sp_s")) "10-elem list clears schemas")

      ;; Restoring snap11 restores uncorrupted entry
      (%type-catalog-restore db snap11)
      (assert-true (equal (gethash "sp_s" (gethash db *db-schemas*))
                          '(:name "sp_s" :authorization "bob"))
                   "11-elem snapshot restores uncorrupted entry")
      ;; Post-restore live mutation must not corrupt snap11
      (let* ((ht (gethash db *db-schemas*))
             (entry (gethash "sp_s" ht)))
        (setf (char (getf entry :authorization) 0) #\Z))
      (%type-catalog-restore db (append snap11 (list nil)))
      (assert-true (equal (gethash "sp_s" (gethash db *db-schemas*))
                          '(:name "sp_s" :authorization "bob"))
                   "12-elem snapshot restores uncorrupted entry"))

    ;; 6. Restoring older snapshot brings back dropped `public'
    (drop-schema db '("public") :cascade t)
    (assert-true (null (schema-exists-p db "public")) "public dropped")
    (%type-catalog-restore db nil)
    (assert-true (schema-exists-p db "public") "older/nil snapshot restores builtin public")

    ;; 7. Phase 3 failure atomicity on injected db-mark-schema-dirty error
    (register-schema db "atom_s" :authorization "alice")
    (setf (gethash "atom_s.ty" (db-main-types db)) (make-asql-type :name "ty" :schema "atom_s"))
    (let ((orig-dirty (symbol-function 'db-mark-schema-dirty)))
      (unwind-protect
           (progn
             (setf (fdefinition 'db-mark-schema-dirty)
                   (lambda (d)
                     (declare (ignore d))
                     (error "injected failure")))
             ;; register-schema failure leaves catalog unchanged
             (let ((caught nil))
               (handler-case (register-schema db "atom_new" :authorization "bob")
                 (error () (setq caught t)))
               (assert-true caught "register-schema propagated injected error")
               (assert-true (null (schema-exists-p db "atom_new"))
                            "atom_new rolled back on injected failure"))
             ;; drop-schema cascade failure leaves schema and catalog entries intact
             (let ((caught nil))
               (handler-case (drop-schema db '("atom_s" "public") :cascade t)
                 (error () (setq caught t)))
               (assert-true caught "drop-schema propagated injected error")
               (assert-true (schema-exists-p db "atom_s")
                            "atom_s restored on injected failure")
               (assert-true (schema-exists-p db "public")
                            "public restored on injected failure")
               (assert-true (gethash "atom_s.ty" (db-main-types db))
                            "atom_s.ty restored on injected failure")))
        (setf (fdefinition 'db-mark-schema-dirty) orig-dirty)))

    ;; 8. Confirm db-main-schemas mutable getter is not present/exported
    (assert-true (null (find-symbol "DB-MAIN-SCHEMAS" '#:asql.exec))
                 "mutable db-main-schemas getter removed")
    (format t "SCHEMA_TX_COMPAT_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("SCHEMA_TX_COMPAT_OK", out)

    def test_sqlite_dialect_parity(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:"))
      (r-err nil)
      (d-err nil))
  (handler-case (register-schema db "s1")
    (sql-unsupported-error () (setq r-err t)))
  (handler-case (drop-schema db '("s1"))
    (sql-unsupported-error () (setq d-err t)))
  (unless (and r-err d-err
               (null (schema-exists-p db "public"))
               (null (schema-exists-p db "s1"))
               (null (list-schemas db)))
    (error "expected sql-unsupported-error on mutators and NIL on lookups in sqlite dialect"))
  (format t "SCHEMA_SQLITE_PARITY_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("SCHEMA_SQLITE_PARITY_OK", out)


if __name__ == "__main__":
    unittest.main()
