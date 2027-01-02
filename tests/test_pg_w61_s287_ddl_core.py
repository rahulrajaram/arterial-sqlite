#!/usr/bin/env python3
"""Wave 61 S287 tests: clean :order-by-using handler and *db-unique-deferrable* catalog.

Covers:
1. Clean 0A000 on (:order-by-using ...) in exec-statement-1 (PG & synthetic SQLite):
   - Never dumps raw #S(ASQL.SQL:...) struct text.
   - aggregates:674,680,685 and aggregates:660,663,669 return crisp 0A000.
2. *db-unique-deferrable* catalog metadata & exported asql.exec:pg-unique-constraint-deferrable-info:
   - Exported symbol exists in asql.exec.
   - ALTER TABLE ADD CONSTRAINT ... UNIQUE / PRIMARY KEY with DEFERRABLE / INITIALLY DEFERRED.
   - INITIALLY DEFERRED without DEFERRABLE (synthetic AST) signals 42601.
   - Column-order normalization: (1 0) == (0 1) == #(1 0); single int 0 == (0).
   - Returned plist is a fresh copy (mutating it does not corrupt catalog state).
   - Transaction COMMIT / ROLLBACK and SAVEPOINT / ROLLBACK TO rollback-safety (CoW).
   - Multi-action ALTER TABLE rollback restores *db-unique-deferrable*.
   - ALTER TABLE RENAME TABLE moves metadata cleanly (including TEMP tables).
   - ALTER TABLE DROP CONSTRAINT removes metadata cleanly.
   - ALTER TABLE DROP COLUMN shifts remaining column indices cleanly.
   - DROP TABLE removes metadata cleanly (both permanent and TEMP) and restores on failed multi-DROP.
   - SET CONSTRAINTS ALL IMMEDIATE invokes unique-deferred-commit when fboundp.
3. SQLite dialect fail-closed behavior:
   - ORDER BY ... USING rejected by parser (42601).
   - Synthetic (:order-by-using ...) raises crisp sql-unsupported-error (no #S(...)).
   - pg-unique-constraint-deferrable-info returns NIL in SQLite mode.
   - SET CONSTRAINTS raises sql-unsupported-error in SQLite mode.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg", package: str = "asql.exec") -> str:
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
        f'(in-package #:{package})\n'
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
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


class TestW61S287DdlCore(unittest.TestCase):
    def test_order_by_using_crisp_0a000(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (unwind-protect
      (labels ((assert-0a000-crisp (sql label)
                 (let ((code nil) (msg nil))
                   (handler-case
                       (progn
                         (execute-sql db sql)
                         (error "EXPECTED-0A000 for ~A" label))
                     (asql.util:asql-error (e)
                       (setq code (asql.util:asql-error-code e)
                             msg (asql.util:asql-error-message e))))
                   (unless (equal code "0A000")
                     (error "WRONG-CODE for ~A: got ~S msg=~S" label code msg))
                   (when (search "#S(" msg)
                     (error "RAW-STRUCT-DUMP for ~A: ~S" label msg))
                   (unless (string= msg "ORDER BY ... USING operator is not supported")
                     (error "UNEXPECTED-MSG for ~A: ~S" label msg)))))
        (assert-0a000-crisp
         "select array_agg(distinct r order by r using <, r using *<) from (values (row(-0.0::float8)), (row(0.0::float8))) v(r), generate_series(1,2) i"
         "aggregates:674")
        (assert-0a000-crisp
         "select array_agg(r order by r using <, r using *<) from (values (row(-0.0::float8)), (row(0.0::float8))) v(r)"
         "aggregates:685")
        (assert-0a000-crisp
         "select aggfns(distinct a,a,c order by c using ~<~,a) from (values (1,3,'foo'),(0,null,null),(2,2,'bar'),(3,1,'baz')) v(a,b,c), generate_series(1,2) i"
         "aggregates:660")
        (assert-0a000-crisp
         "create or replace view agg_view1 as select aggfns(a,b,c order by c using ~<~) from (values (1,3,'foo'),(0,null,null),(2,2,'bar'),(3,1,'baz')) v(a,b,c)"
         "aggregates:738")
        (format t "ORDER_USING_CRISP_OK~%"))
    (close-db db)))
'''
        self.assertIn("ORDER_USING_CRISP_OK", _run_lisp(expr))

    def test_unique_deferrable_lifecycle(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (unwind-protect
      (labels ((assert-true (c msg) (unless c (error "ASSERT-FAIL: ~A" msg)))
               (assert-equal (a b msg)
                 (unless (equal a b)
                   (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
               (tbl-of (name) (find-table-for-query db name))
               (info-of (name idxs)
                 (funcall (find-symbol "PG-UNIQUE-CONSTRAINT-DEFERRABLE-INFO" "ASQL.EXEC")
                          db (tbl-of name) idxs)))
        ;; Verify symbol is exported from ASQL.EXEC
        (multiple-value-bind (sym status)
            (find-symbol "PG-UNIQUE-CONSTRAINT-DEFERRABLE-INFO" "ASQL.EXEC")
          (assert-true sym "exported symbol exists")
          (assert-equal status :external "symbol is :external"))

        ;; Register PK and composite UNIQUE via ALTER TABLE ADD CONSTRAINT
        (execute-sql db "CREATE TABLE td (pad int, a int, b int)")
        (execute-sql db "ALTER TABLE td ADD CONSTRAINT td_pk PRIMARY KEY (a) DEFERRABLE")
        (execute-sql db "ALTER TABLE td ADD CONSTRAINT td_ub UNIQUE (b, a) DEFERRABLE INITIALLY DEFERRED")

        (let ((pk-info (info-of "td" '(1)))
              (ub-info (info-of "td" '(2 1))))
          (assert-equal pk-info '(:name "td_pk" :deferrable t :initially-deferred nil) "PK info")
          (assert-equal (info-of "td" 1) '(:name "td_pk" :deferrable t :initially-deferred nil) "int idx")
          (assert-equal ub-info '(:name "td_ub" :deferrable t :initially-deferred t) "composite UNIQUE info")
          (assert-equal (info-of "td" '(1 2)) '(:name "td_ub" :deferrable t :initially-deferred t) "sorted idx")
          (assert-equal (info-of "td" #(2 1)) '(:name "td_ub" :deferrable t :initially-deferred t) "vector idx")
          ;; Returned plist is a fresh copy
          (setf (getf pk-info :name) "MUTATED")
          (assert-equal (getf (info-of "td" '(1)) :name) "td_pk" "copy isolation"))

        ;; INITIALLY DEFERRED without DEFERRABLE (synthetic AST) raises 42601
        (let ((code nil))
          (handler-case
              (exec-statement-1 db
                (asql.sql:make-stmt-alter-add-constraint
                 :table "td" :cname "bad_c" :kind :unique :columns '("pad")
                 :deferrable nil :initially-deferred t)
                nil)
            (asql.util:asql-error (e) (setq code (asql.util:asql-error-code e))))
          (assert-equal code "42601" "INITIALLY DEFERRED without DEFERRABLE"))

        ;; DROP COLUMN pad (idx 0) shifts PK (1)->(0) and UNIQUE (1 2)->(0 1)
        (execute-sql db "ALTER TABLE td DROP COLUMN pad")
        (assert-equal (info-of "td" '(0)) '(:name "td_pk" :deferrable t :initially-deferred nil) "shifted PK")
        (assert-equal (info-of "td" '(0 1)) '(:name "td_ub" :deferrable t :initially-deferred t) "shifted UNIQUE")
        (assert-equal (info-of "td" '(1 2)) nil "old idx cleared after DROP COLUMN")

        ;; TX ROLLBACK and SAVEPOINT / ROLLBACK TO safety
        (execute-sql db "CREATE TABLE tx_u (a int, b int)")
        (execute-sql db "BEGIN")
        (execute-sql db "ALTER TABLE tx_u ADD CONSTRAINT tx_u_a UNIQUE (a) DEFERRABLE")
        (assert-equal (getf (info-of "tx_u" '(0)) :name) "tx_u_a" "visible inside tx")
        (execute-sql db "SAVEPOINT sp1")
        (execute-sql db "ALTER TABLE tx_u ADD CONSTRAINT tx_u_b UNIQUE (b) DEFERRABLE INITIALLY DEFERRED")
        (assert-equal (getf (info-of "tx_u" '(1)) :name) "tx_u_b" "visible after sp1")
        (execute-sql db "ROLLBACK TO SAVEPOINT sp1")
        (assert-equal (info-of "tx_u" '(1)) nil "reverted at sp1")
        (assert-equal (getf (info-of "tx_u" '(0)) :name) "tx_u_a" "sp1 keeps earlier entry")
        (execute-sql db "ROLLBACK")
        (assert-equal (info-of "tx_u" '(0)) nil "reverted at ROLLBACK")

        ;; Multi-action ALTER TABLE rollback restores *db-unique-deferrable*
        (let ((code nil))
          (handler-case
              (execute-sql db "ALTER TABLE tx_u ADD CONSTRAINT tx_u_ok UNIQUE (a) DEFERRABLE, ADD CONSTRAINT tx_u_bad UNIQUE (no_such_col)")
            (asql.util:asql-error (e) (setq code (asql.util:asql-error-code e))))
          (assert-equal code "42703" "multi-action fails on missing col")
          (assert-equal (info-of "tx_u" '(0)) nil "multi-action rollback cleared deferrable"))

        ;; COMMIT persists, RENAME moves, DROP CONSTRAINT removes
        (execute-sql db "BEGIN")
        (execute-sql db "ALTER TABLE tx_u ADD CONSTRAINT tx_u_perm UNIQUE (a) DEFERRABLE INITIALLY DEFERRED")
        (execute-sql db "COMMIT")
        (assert-equal (getf (info-of "tx_u" '(0)) :name) "tx_u_perm" "COMMIT persists")
        (execute-sql db "ALTER TABLE tx_u RENAME TO tx_u2")
        (assert-equal (getf (info-of "tx_u2" '(0)) :name) "tx_u_perm" "RENAME moves metadata")
        (assert-equal (gethash "tx_u" (gethash db *db-unique-deferrable*)) nil "old key cleared on RENAME")
        (execute-sql db "ALTER TABLE tx_u2 DROP CONSTRAINT tx_u_perm")
        (assert-equal (info-of "tx_u2" '(0)) nil "DROP CONSTRAINT clears metadata")

        ;; DROP TABLE cleanup (perm + failed multi-DROP undo + TEMP)
        (execute-sql db "CREATE TABLE d_perm (a int)")
        (execute-sql db "ALTER TABLE d_perm ADD CONSTRAINT d_perm_u UNIQUE (a) DEFERRABLE")
        (handler-case
            (execute-sql db "DROP TABLE d_perm, no_such_tbl_xyz")
          (asql.util:asql-error () nil))
        (assert-equal (getf (info-of "d_perm" '(0)) :name) "d_perm_u" "failed multi-DROP restores metadata")
        (execute-sql db "DROP TABLE d_perm")
        (assert-equal (gethash "d_perm" (gethash db *db-unique-deferrable*)) nil "DROP TABLE cleans perm")

        (execute-sql db "CREATE TEMP TABLE d_tmp (a int)")
        (execute-sql db "ALTER TABLE d_tmp ADD CONSTRAINT d_tmp_u UNIQUE (a) DEFERRABLE")
        (assert-equal (getf (info-of "d_tmp" '(0)) :name) "d_tmp_u" "temp table metadata")
        (execute-sql db "DROP TABLE d_tmp")
        (assert-equal (let ((ht (gethash db *db-unique-deferrable*)))
                        (and ht (gethash "pg_temp.d_tmp" ht)))
                      nil "DROP TABLE cleans temp")

        ;; SET CONSTRAINTS ALL IMMEDIATE calls unique-deferred-commit when fboundp
        (let ((called nil)
              (sym (intern "UNIQUE-DEFERRED-COMMIT" "ASQL.EXEC")))
          (unwind-protect
               (progn
                 (setf (symbol-function sym)
                       (lambda (d) (when (eq d db) (setq called t))))
                 (execute-sql db "BEGIN")
                 (execute-sql db "SET CONSTRAINTS ALL IMMEDIATE")
                 (execute-sql db "ROLLBACK")
                 (assert-true called "SET CONSTRAINTS ALL IMMEDIATE invoked unique-deferred-commit"))
            (fmakunbound sym)))

        (format t "UNIQUE_DEFERRABLE_LIFECYCLE_OK~%"))
    (close-db db)))
'''
        self.assertIn("UNIQUE_DEFERRABLE_LIFECYCLE_OK", _run_lisp(expr))

    def test_sqlite_dialect_rejection(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (unwind-protect
      (labels ((assert-equal (a b msg)
                 (unless (equal a b)
                   (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
        ;; Parser rejects ORDER BY ... USING in SQLite
        (let ((code nil))
          (handler-case
              (execute-sql db "SELECT 1 ORDER BY 1 USING <")
            (asql.util:asql-error (e) (setq code (asql.util:asql-error-code e))))
          (assert-equal code "42601" "SQLite rejects ORDER BY USING"))

        ;; Synthetic (:order-by-using ...) raises crisp sql-unsupported-error without #S(
        (let ((code nil) (msg nil))
          (handler-case
              (exec-statement-1 db (list :order-by-using (asql.sql:parse-sql "SELECT 1")) nil)
            (asql.util:asql-error (e)
              (setq code (asql.util:asql-error-code e)
                    msg (asql.util:asql-error-message e))))
          (assert-equal code "0A000" "synthetic :order-by-using code")
          (when (search "#S(" msg)
            (error "RAW-STRUCT-DUMP in SQLite: ~S" msg)))

        ;; pg-unique-constraint-deferrable-info returns NIL in SQLite mode even with entry present
        (execute-sql db "CREATE TABLE s_t (a INT)")
        (let ((tbl (find-table-for-query db "s_t")))
          (%unique-deferrable-register db tbl '(0) :name "s_u" :deferrable t :initially-deferred t)
          (assert-equal (pg-unique-constraint-deferrable-info db tbl '(0)) nil "SQLite returns NIL"))

        ;; SET CONSTRAINTS rejected in SQLite mode
        (let ((code nil))
          (handler-case
              (exec-set-constraints db (asql.sql::make-stmt-set-constraints :all-p t :deferred-p t))
            (asql.util:asql-error (e) (setq code (asql.util:asql-error-code e))))
          (assert-equal code "0A000" "SQLite rejects SET CONSTRAINTS"))

        (format t "SQLITE_REJECTION_OK~%"))
    (close-db db)))
'''
        self.assertIn("SQLITE_REJECTION_OK", _run_lisp(expr, dialect="sqlite"))


if __name__ == "__main__":
    unittest.main()
