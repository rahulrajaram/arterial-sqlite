#!/usr/bin/env python3
"""Wave 52 S255 tests:
1. Roles & Session Auth (reusing stmt-create-role, stmt-drop-role, stmt-set-role):
   - CREATE ROLE / CREATE USER <name> [WITH] [option ...]
   - DROP ROLE / DROP USER [IF EXISTS] <name [, ...]>
   - SET [LOCAL|SESSION] ROLE <name|NONE> and RESET ROLE
   - SET [LOCAL|SESSION] SESSION AUTHORIZATION <name|DEFAULT> and RESET SESSION AUTHORIZATION
2. UNIQUE NULLS [NOT] DISTINCT:
   - Column constraint and table constraint (single- and multi-column)
   - UNIQUE NULLS DISTINCT matches plain UNIQUE
   - UNIQUE NULLS NOT DISTINCT sets col-def-unique (for single-col local) and emits
     (:unique-nnd (col ...)) in stmt-create-table-uniques
3. ALTER TABLE ... ALTER [COLUMN] <c> SET STORAGE <mode>:
   - Accepts PLAIN, EXTERNAL, EXTENDED, MAIN -> (:alter-col-set-storage table col :plain|:external|:extended|:main)
   - Rejects invalid storage mode identifier with 22023; missing/non-ident with 42601
4. Feature flag *pg-enable-next-ast* nil preserves legacy 0A000 / stmt-reset behavior.
5. SQLite dialect rejects all new PG forms with 42601.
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
        f'(in-package #:asql.sql)\n'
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


class TestW52S255Parser(unittest.TestCase):
    def test_roles_and_session_auth_pg(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err (sql expected-kind msg)
           (let ((kind nil))
             (handler-case (parse-sql sql)
               (sql-syntax-error () (setq kind :syntax))
               (sql-unsupported-error () (setq kind :unsupported))
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (assert-equal kind expected-kind msg))))
  ;; CREATE ROLE basic & WITH all boolean options
  (let ((st (parse-sql "CREATE ROLE regress_r1")))
    (assert-true (stmt-create-role-p st) "create role node")
    (assert-equal (stmt-create-role-name st) "regress_r1" "create role name")
    (assert-equal (stmt-create-role-options st) nil "create role no options"))
  (let ((st (parse-sql "CREATE ROLE r_pos WITH SUPERUSER CREATEDB CREATEROLE INHERIT LOGIN REPLICATION BYPASSRLS")))
    (assert-equal (stmt-create-role-name st) "r_pos" "r_pos name")
    (assert-equal (stmt-create-role-options st)
                  '((:superuser . t) (:createdb . t) (:createrole . t)
                    (:inherit . t) (:login . t) (:replication . t) (:bypassrls . t))
                  "r_pos options"))
  (let ((st (parse-sql "CREATE ROLE r_neg NOSUPERUSER NOCREATEDB NOCREATEROLE NOINHERIT NOLOGIN NOREPLICATION NOBYPASSRLS")))
    (assert-equal (stmt-create-role-options st)
                  '((:superuser . nil) (:createdb . nil) (:createrole . nil)
                    (:inherit . nil) (:login . nil) (:replication . nil) (:bypassrls . nil))
                  "r_neg options"))
  ;; CREATE ROLE parameterized & membership options
  (let ((st (parse-sql "CREATE ROLE r_full WITH CONNECTION LIMIT 5 PASSWORD 'secret' VALID UNTIL '2030-01-01' IN ROLE a, b ROLE c ADMIN d, e USER f")))
    (assert-equal (stmt-create-role-options st)
                  '((:connection-limit . 5)
                    (:password . "secret")
                    (:valid-until . "2030-01-01")
                    (:in-role "a" "b")
                    (:role "c")
                    (:admin "d" "e")
                    (:user "f"))
                  "r_full options"))
  (let ((st (parse-sql "CREATE ROLE r_nullpw CONNECTION LIMIT -1 PASSWORD NULL")))
    (assert-equal (stmt-create-role-options st)
                  '((:connection-limit . -1) (:password . nil))
                  "r_nullpw options"))
  ;; CREATE USER defaults (:login . t) unless LOGIN/NOLOGIN specified
  (let ((st (parse-sql "CREATE USER u1")))
    (assert-true (stmt-create-role-p st) "create user node")
    (assert-equal (stmt-create-role-name st) "u1" "create user name")
    (assert-equal (stmt-create-role-options st) '((:login . t)) "create user default login"))
  (let ((st (parse-sql "CREATE USER u2 NOLOGIN CREATEDB")))
    (assert-equal (stmt-create-role-options st)
                  '((:login . nil) (:createdb . t))
                  "create user explicit nologin"))
  ;; CREATE ROLE invalid forms
  (assert-err "CREATE ROLE" :syntax "create role missing name")
  (assert-err "CREATE ROLE r1 BOGUS" :syntax "create role unknown option")
  (assert-err "CREATE ROLE r1 CONNECTION 5" :syntax "create role connection missing limit")
  (assert-err "CREATE ROLE r1 CONNECTION LIMIT abc" :syntax "create role connection limit non-int")
  (assert-err "CREATE ROLE r1 PASSWORD 123" :syntax "create role password non-str")
  (assert-err "CREATE ROLE r1 VALID '2030-01-01'" :syntax "create role valid missing until")
  (assert-err "CREATE ROLE r1 VALID UNTIL 123" :syntax "create role valid until non-str")
  (assert-err "CREATE ROLE r1 IN foo" :syntax "create role in missing role")
  (assert-err "CREATE OR REPLACE ROLE r1" :syntax "create or replace role")
  (assert-err "CREATE TEMP ROLE r1" :syntax "create temp role")
  (assert-err "CREATE UNIQUE ROLE r1" :syntax "create unique role")
  ;; DROP ROLE / DROP USER
  (let ((st (parse-sql "DROP ROLE r1")))
    (assert-true (stmt-drop-role-p st) "drop role node")
    (assert-equal (stmt-drop-role-names st) '("r1") "drop role single")
    (assert-equal (stmt-drop-role-if-exists st) nil "drop role no if exists"))
  (let ((st (parse-sql "DROP ROLE IF EXISTS r1, r2, \"R3\"")))
    (assert-equal (stmt-drop-role-names st) '("r1" "r2" "r3") "drop role multi")
    (assert-equal (stmt-drop-role-if-exists st) t "drop role if exists"))
  (let ((st (parse-sql "DROP USER IF EXISTS u1, u2")))
    (assert-true (stmt-drop-role-p st) "drop user node")
    (assert-equal (stmt-drop-role-names st) '("u1" "u2") "drop user multi")
    (assert-equal (stmt-drop-role-if-exists st) t "drop user if exists"))
  (assert-err "DROP ROLE" :syntax "drop role missing name")
  (assert-err "DROP ROLE IF EXISTS" :syntax "drop role if exists missing name")
  ;; SET [LOCAL|SESSION] ROLE <name|NONE>
  (let ((st (parse-sql "SET ROLE reader")))
    (assert-true (stmt-set-role-p st) "set role node")
    (assert-equal (stmt-set-role-name st) "reader" "set role name")
    (assert-equal (stmt-set-role-kind st) :role "set role kind")
    (assert-equal (stmt-set-role-reset-p st) nil "set role reset-p"))
  (let ((st (parse-sql "SET LOCAL ROLE reader")))
    (assert-equal (stmt-set-role-name st) "reader" "set local role name")
    (assert-equal (stmt-set-role-kind st) :role "set local role kind"))
  (let ((st (parse-sql "SET SESSION ROLE 'quoted_role'")))
    (assert-equal (stmt-set-role-name st) "quoted_role" "set session role str")
    (assert-equal (stmt-set-role-kind st) :role "set session role kind"))
  (let ((st (parse-sql "SET ROLE NONE")))
    (assert-equal (stmt-set-role-name st) nil "set role none -> nil")
    (assert-equal (stmt-set-role-kind st) :role "set role none kind")
    (assert-equal (stmt-set-role-reset-p st) nil "set role none reset-p"))
  (let ((st (parse-sql "SET ROLE \"none\"")))
    (assert-equal (stmt-set-role-name st) "none" "set role quoted none -> string")
    (assert-equal (stmt-set-role-kind st) :role "set role quoted none kind"))
  ;; GUC SET role = 'foo' / SET role TO 'foo' remains stmt-set
  (let ((st (parse-sql "SET role = 'foo'")))
    (assert-true (stmt-set-p st) "set role = remains GUC")
    (assert-equal (stmt-set-name st) "role" "set role = name")
    (assert-equal (stmt-set-value st) "foo" "set role = value"))
  (let ((st (parse-sql "SET role TO foo")))
    (assert-true (stmt-set-p st) "set role to remains GUC"))
  ;; SET [LOCAL|SESSION] SESSION AUTHORIZATION <name|DEFAULT>
  (let ((st (parse-sql "SET SESSION AUTHORIZATION bob")))
    (assert-true (stmt-set-role-p st) "set sa node")
    (assert-equal (stmt-set-role-name st) "bob" "set sa name")
    (assert-equal (stmt-set-role-kind st) :session-authorization "set sa kind")
    (assert-equal (stmt-set-role-reset-p st) nil "set sa reset-p"))
  (let ((st (parse-sql "SET LOCAL SESSION AUTHORIZATION 'bob'")))
    (assert-equal (stmt-set-role-name st) "bob" "set local sa name")
    (assert-equal (stmt-set-role-kind st) :session-authorization "set local sa kind"))
  (let ((st (parse-sql "SET SESSION SESSION AUTHORIZATION bob")))
    (assert-equal (stmt-set-role-name st) "bob" "set session sa name")
    (assert-equal (stmt-set-role-kind st) :session-authorization "set session sa kind"))
  (let ((st (parse-sql "SET SESSION AUTHORIZATION DEFAULT")))
    (assert-equal (stmt-set-role-name st) nil "set sa default -> nil")
    (assert-equal (stmt-set-role-kind st) :session-authorization "set sa default kind")
    (assert-equal (stmt-set-role-reset-p st) nil "set sa default reset-p"))
  (let ((st (parse-sql "SET SESSION AUTHORIZATION \"default\"")))
    (assert-equal (stmt-set-role-name st) "default" "set sa quoted default -> string"))
  ;; Invalid SET ROLE / SESSION AUTHORIZATION
  (assert-err "SET ROLE" :syntax "set role missing name")
  (assert-err "SET ROLE 123" :syntax "set role int")
  (assert-err "SET SESSION AUTHORIZATION" :syntax "set sa missing name")
  (assert-err "SET LOCAL AUTHORIZATION bob" :syntax "set local auth missing session")
  (assert-err "SET AUTHORIZATION bob" :syntax "set auth missing session")
  ;; RESET ROLE / RESET SESSION AUTHORIZATION
  (let ((st (parse-sql "RESET ROLE")))
    (assert-true (stmt-set-role-p st) "reset role node")
    (assert-equal (stmt-set-role-name st) nil "reset role name")
    (assert-equal (stmt-set-role-kind st) :role "reset role kind")
    (assert-equal (stmt-set-role-reset-p st) t "reset role reset-p"))
  (let ((st (parse-sql "RESET SESSION AUTHORIZATION")))
    (assert-true (stmt-set-role-p st) "reset sa node")
    (assert-equal (stmt-set-role-name st) nil "reset sa name")
    (assert-equal (stmt-set-role-kind st) :session-authorization "reset sa kind")
    (assert-equal (stmt-set-role-reset-p st) t "reset sa reset-p"))
  ;; Normal RESET remains stmt-reset
  (let ((st (parse-sql "RESET search_path")))
    (assert-true (stmt-reset-p st) "reset search_path remains stmt-reset")
    (assert-equal (stmt-reset-name st) "search_path" "reset search_path name"))
  ;; Flag off preserves legacy 0A000 / stmt-reset
  (let ((*pg-enable-next-ast* nil))
    (assert-err "CREATE ROLE r1" :unsupported "flag off create role -> 0A000")
    (assert-err "CREATE USER u1" :unsupported "flag off create user -> 0A000")
    (assert-err "DROP ROLE r1" :unsupported "flag off drop role -> 0A000")
    (assert-err "DROP USER u1" :unsupported "flag off drop user -> 0A000")
    (assert-err "SET ROLE r1" :unsupported "flag off set role -> 0A000")
    (assert-err "SET SESSION AUTHORIZATION r1" :unsupported "flag off set sa -> 0A000")
    (assert-err "RESET SESSION AUTHORIZATION" :unsupported "flag off reset sa -> 0A000")
    (let ((st (parse-sql "RESET ROLE")))
      (assert-true (stmt-reset-p st) "flag off reset role stays stmt-reset")))
  (format t "PASS-ROLES-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-ROLES-PG", out)

    def test_unique_nulls_distinct_pg(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err (sql expected-kind msg)
           (let ((kind nil))
             (handler-case (parse-sql sql)
               (sql-syntax-error () (setq kind :syntax))
               (sql-unsupported-error () (setq kind :unsupported))
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (assert-equal kind expected-kind msg))))
  ;; constraints.sql:309 column constraint UNIQUE NULLS NOT DISTINCT
  (let* ((st (parse-sql "CREATE TABLE UNIQUE_TBL (i int UNIQUE NULLS NOT DISTINCT, t text)"))
         (cols (stmt-create-table-columns st))
         (ci (first cols)))
    (assert-equal (col-def-name ci) "i" "col name i")
    (assert-equal (col-def-unique ci) nil "col unique nil (solely :unique-nnd)")
    (assert-equal (stmt-create-table-uniques st) '((:unique-nnd ("i"))) "col nnd entry"))
  ;; Column constraint UNIQUE NULLS DISTINCT matches plain UNIQUE
  (let* ((st (parse-sql "CREATE TABLE u_col_d (i int UNIQUE NULLS DISTINCT, t text)"))
         (ci (first (stmt-create-table-columns st))))
    (assert-equal (col-def-unique ci) t "col distinct unique t")
    (assert-equal (stmt-create-table-uniques st) nil "col distinct no nnd entry"))
  ;; Table constraint single-col UNIQUE NULLS NOT DISTINCT
  (let* ((st (parse-sql "CREATE TABLE u_tbl_1 (i int, UNIQUE NULLS NOT DISTINCT (i))"))
         (ci (first (stmt-create-table-columns st))))
    (assert-equal (col-def-unique ci) nil "tbl single-col nnd leaves col unique nil")
    (assert-equal (stmt-create-table-uniques st) '((:unique-nnd ("i"))) "tbl single-col nnd entry"))
  ;; Table constraint multi-col UNIQUE NULLS NOT DISTINCT with CONSTRAINT name
  (let ((st (parse-sql "CREATE TABLE u_tbl_2 (a int, b text, CONSTRAINT uq_ab UNIQUE NULLS NOT DISTINCT (a, b))")))
    (assert-equal (stmt-create-table-uniques st) '((:unique-nnd ("a" "b"))) "tbl multi-col nnd"))
  ;; Table constraint multi-col UNIQUE NULLS DISTINCT
  (let ((st (parse-sql "CREATE TABLE u_tbl_d (a int, b text, UNIQUE NULLS DISTINCT (a, b))")))
    (assert-equal (stmt-create-table-uniques st) '(("a" "b")) "tbl multi-col distinct"))
  ;; Invalid syntax: NULLS without [NOT] DISTINCT
  (assert-err "CREATE TABLE bad1 (i int UNIQUE NULLS)" :syntax "col unique nulls missing distinct")
  (assert-err "CREATE TABLE bad2 (i int, UNIQUE NULLS (i))" :syntax "tbl unique nulls missing distinct")
  ;; Flag off preserves legacy 0A000
  (let ((*pg-enable-next-ast* nil))
    (assert-err "CREATE TABLE UNIQUE_TBL (i int UNIQUE NULLS NOT DISTINCT, t text)"
                :unsupported "flag off col unique nnd -> 0A000")
    (assert-err "CREATE TABLE u_tbl_2 (a int, b text, UNIQUE NULLS NOT DISTINCT (a, b))"
                :unsupported "flag off tbl unique nnd -> 0A000"))
  (format t "PASS-UNIQUE-NND-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-UNIQUE-NND-PG", out)

    def test_alter_col_set_storage_pg(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err-code (sql expected-kind expected-code msg)
           (let ((kind nil) (code nil))
             (handler-case (parse-sql sql)
               (sql-syntax-error (e)
                 (setq kind :syntax code (asql.util:asql-error-code e)))
               (sql-unsupported-error (e)
                 (setq kind :unsupported code (asql.util:asql-error-code e)))
               (sql-runtime-error (e)
                 (setq kind :runtime code (asql.util:asql-error-code e)))
               (error (e)
                 (setq kind (list :other (format nil "~A" e)))))
             (unless (and (eq kind expected-kind) (equal code expected-code))
               (error "ASSERT-FAIL: ~A (got ~S ~S expected ~S ~S)"
                      msg kind code expected-kind expected-code)))))
  ;; All four valid storage modes (with and without COLUMN, mixed case)
  (assert-equal (parse-sql "ALTER TABLE toastable ALTER COLUMN c SET STORAGE PLAIN")
                '(:alter-col-set-storage "toastable" "c" :plain)
                "set storage plain")
  (assert-equal (parse-sql "ALTER TABLE toastable ALTER c SET STORAGE EXTERNAL")
                '(:alter-col-set-storage "toastable" "c" :external)
                "set storage external")
  (assert-equal (parse-sql "ALTER TABLE toastable ALTER COLUMN c SET STORAGE extended")
                '(:alter-col-set-storage "toastable" "c" :extended)
                "set storage extended lowercase")
  (assert-equal (parse-sql "ALTER TABLE toastable ALTER c SET STORAGE Main")
                '(:alter-col-set-storage "toastable" "c" :main)
                "set storage main mixed case")
  ;; Multi-action ALTER TABLE mixing SET STORAGE with another action
  (let ((st (parse-sql "ALTER TABLE t ALTER COLUMN a SET STORAGE PLAIN, ALTER b SET STORAGE EXTERNAL")))
    (assert-true (and (consp st) (eq (car st) :alter-multi)) "multi tag")
    (assert-equal (cdr st)
                  '((:alter-col-set-storage "t" "a" :plain)
                    (:alter-col-set-storage "t" "b" :external))
                  "multi set storage actions"))
  ;; Invalid storage modes
  (assert-err-code "ALTER TABLE t ALTER COLUMN c SET STORAGE BOGUS"
                   :runtime "22023" "invalid storage mode -> 22023")
  (assert-err-code "ALTER TABLE t ALTER COLUMN c SET STORAGE"
                   :syntax "42601" "missing storage mode -> 42601")
  (assert-err-code "ALTER TABLE t ALTER COLUMN c SET STORAGE 'extended'"
                   :syntax "42601" "string literal storage mode -> 42601")
  ;; Flag off preserves legacy 0A000
  (let ((*pg-enable-next-ast* nil))
    (assert-err-code "ALTER TABLE t ALTER COLUMN c SET STORAGE PLAIN"
                     :unsupported "0A000" "flag off set storage -> 0A000"))
  (format t "PASS-SET-STORAGE-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-SET-STORAGE-PG", out)

    def test_sqlite_dialect_rejects_new_forms(self) -> None:
        expr = r'''
(labels ((assert-sqlite-syntax-err (sql msg)
           (let ((kind nil) (code nil))
             (handler-case (parse-sql sql)
               (sql-syntax-error (e)
                 (setq kind :syntax code (asql.util:asql-error-code e)))
               (error (e)
                 (setq kind (list :other (format nil "~A" e)))))
             (unless (and (eq kind :syntax) (equal code "42601"))
               (error "ASSERT-FAIL: ~A (got ~S code ~S)" msg kind code)))))
  (assert-sqlite-syntax-err "CREATE ROLE r1" "sqlite rejects create role")
  (assert-sqlite-syntax-err "CREATE USER u1" "sqlite rejects create user")
  (assert-sqlite-syntax-err "DROP ROLE r1" "sqlite rejects drop role")
  (assert-sqlite-syntax-err "DROP USER u1" "sqlite rejects drop user")
  (assert-sqlite-syntax-err "SET ROLE r1" "sqlite rejects set role")
  (assert-sqlite-syntax-err "SET SESSION AUTHORIZATION r1" "sqlite rejects set sa")
  (assert-sqlite-syntax-err "RESET SESSION AUTHORIZATION" "sqlite rejects reset sa")
  (assert-sqlite-syntax-err "CREATE TABLE u1 (i int UNIQUE NULLS NOT DISTINCT)" "sqlite rejects col unique nnd")
  (assert-sqlite-syntax-err "CREATE TABLE u2 (i int, UNIQUE NULLS NOT DISTINCT (i))" "sqlite rejects tbl unique nnd")
  (assert-sqlite-syntax-err "ALTER TABLE t ALTER COLUMN c SET STORAGE PLAIN" "sqlite rejects set storage")
  (format t "PASS-SQLITE-REJECT~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("PASS-SQLITE-REJECT", out)


if __name__ == "__main__":
    unittest.main()
