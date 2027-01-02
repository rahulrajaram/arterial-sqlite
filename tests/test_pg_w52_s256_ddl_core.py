#!/usr/bin/env python3
"""Wave 52 S256 tests: PG roles/auth DDL, UNIQUE NULLS NOT DISTINCT, SET STORAGE.

Constructs S255's exact AST structs and cons shapes directly and executes them
via `exec-statement-1` (standalone and inside `(:alter-multi . actions)`):
  - `stmt-create-role` / `stmt-drop-role` / `stmt-set-role`
  - `ALTER TABLE ... ADD CONSTRAINT ... UNIQUE NULLS NOT DISTINCT` and
    `CREATE TABLE` with `(:unique-nnd (...))` in `stmt-create-table-uniques`
  - `(:alter-col-set-storage table col mode)`
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_test(body: str, dialect: str = "pg") -> str:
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
        f'(let* ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'       (db (open-db ":memory:")))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (ex (sql) (exec-statement-1 db (p1 sql) nil))\n'
        f'         (q (sql) (exec-result-rows (exec-statement-1 db (p1 sql) nil)))\n'
        f'         (ex-ast (ast) (exec-statement-1 db ast nil))\n'
        f'         (assert-true (cond msg)\n'
        f'           (unless cond (error "ASSERT-TRUE failed: ~A" msg)))\n'
        f'         (assert-eq (a b msg)\n'
        f'           (unless (equalp a b) (error "ASSERT-EQ failed (~A): got ~S, expected ~S" msg a b)))\n'
        f'         (assert-err (fn code msg)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-ERR failed (~A): no error raised" msg))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (unless (string= (asql-error-code e) code)\n'
        f'                 (error "ASSERT-ERR failed (~A): got ~A (~A), expected ~A"\n'
        f'                        msg (asql-error-code e) (asql-error-message e) code)))))\n'
        f'         (assert-unsup (fn msg)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-UNSUP failed (~A): no error raised" msg))\n'
        f'             (sql-unsupported-error () t))))\n'
        f'  (declare (ignorable #\'p1 #\'ex #\'q #\'ex-ast #\'assert-true #\'assert-eq #\'assert-err #\'assert-unsup))\n'
        f'{body}\n'
        f'  (format t "OK~%")))\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=85,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


class TestPgW52S256DdlCore(unittest.TestCase):
    def test_create_drop_role_and_options(self) -> None:
        out = _run_test(
            """
            ;; Default superuser role "postgres" exists
            (assert-true (pg-role-exists-p db "postgres") "default postgres role exists")
            (assert-true (pg-role-entry-superuser-p (pg-lookup-role db "postgres")) "postgres is superuser")
            (assert-eq (pg-current-role db) "postgres" "initial current role")
            (assert-eq (pg-session-user db) "postgres" "initial session user")

            ;; CREATE ROLE with S255 alist options (including :user)
            (let ((r (ex-ast (asql.sql:make-stmt-create-role
                              :name "app_user"
                              :options '((:login . t)
                                         (:superuser . nil)
                                         (:createdb . t)
                                         (:createrole . nil)
                                         (:inherit . nil)
                                         (:connection-limit . 5)
                                         (:password . "s3cr3t")
                                         (:valid-until . "2030-01-01")
                                         (:user . ("postgres")))))))
              (assert-eq (exec-result-tag r) "CREATE ROLE" "create tag"))
            (let ((e (pg-lookup-role db "app_user")))
              (assert-true e "app_user exists")
              (assert-eq (pg-role-entry-login-p e) t "login")
              (assert-eq (pg-role-entry-superuser-p e) nil "superuser")
              (assert-eq (pg-role-entry-createdb-p e) t "createdb")
              (assert-eq (pg-role-entry-createrole-p e) nil "createrole")
              (assert-eq (pg-role-entry-inherit-p e) nil "inherit")
              (assert-eq (pg-role-entry-connlimit e) 5 "connlimit"))

            ;; Duplicate role -> 42710
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role :name "app_user")))
             "42710" "duplicate role")

            ;; Conflicting options -> 42601; invalid connection-limit -> 22023; unknown option -> 42601
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role
                                 :name "bad1"
                                 :options '((:login . t) (:nologin . t)))))
             "42601" "conflicting options")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role
                                 :name "bad2"
                                 :options '((:connection-limit . -2)))))
             "22023" "invalid connlimit")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role
                                 :name "bad3"
                                 :options '((:bogus . t)))))
             "42601" "unknown option")

            ;; Plist form also accepted cleanly
            (ex-ast (asql.sql:make-stmt-create-role
                     :name "plist_role"
                     :options '(:login t :createrole t :connection-limit -1)))
            (assert-true (pg-role-entry-createrole-p (pg-lookup-role db "plist_role")) "plist createrole")

            ;; DROP ROLE missing -> 42704; IF EXISTS succeeds
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("no_such"))))
             "42704" "drop missing")
            (assert-eq (exec-result-tag
                        (ex-ast (asql.sql:make-stmt-drop-role :names '("no_such") :if-exists t)))
                       "DROP ROLE" "drop if exists missing")

            ;; Multi-name DROP ROLE is atomic: failure on second leaves first intact
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("app_user" "no_such"))))
             "42704" "atomic drop failure")
            (assert-true (pg-role-exists-p db "app_user") "app_user preserved after failed multi-drop")

            ;; Cannot drop postgres -> 55006
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("postgres"))))
             "55006" "drop postgres denied")

            ;; Drop both roles cleanly
            (ex-ast (asql.sql:make-stmt-drop-role :names '("app_user" "plist_role")))
            (assert-true (not (pg-role-exists-p db "app_user")) "app_user dropped")
            (assert-true (not (pg-role-exists-p db "plist_role")) "plist_role dropped")
            """
        )
        self.assertIn("OK", out)

    def test_set_role_session_auth_permissions_and_case(self) -> None:
        out = _run_test(
            """
            (ex-ast (asql.sql:make-stmt-create-role :name "r1"))
            (ex-ast (asql.sql:make-stmt-create-role :name "r2"))
            (ex-ast (asql.sql:make-stmt-create-role :name "r_case"))
            (ex-ast (asql.sql:make-stmt-create-role :name "sup" :options '((:superuser . t))))
            (ex-ast (asql.sql:make-stmt-create-role :name "mgr" :options '((:createrole . t))))

            ;; Missing role or wrong case -> 22023 (matches live PG 17.12)
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-set-role :name "missing" :kind :role)))
             "22023" "set role missing")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-set-role :name "missing" :kind :session-authorization)))
             "22023" "set session auth missing")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-set-role :name "R_CASE" :kind :role)))
             "22023" "case sensitive role lookup")

            ;; SET ROLE r1 / r2 / RESET ROLE / SET ROLE NONE
            (assert-eq (exec-result-tag (ex-ast (asql.sql:make-stmt-set-role :name "r1" :kind :role)))
                       "SET" "set role tag")
            (assert-eq (pg-current-role db) "r1" "current role r1")
            (assert-eq (pg-session-user db) "postgres" "session user unchanged")

            ;; Unprivileged current role cannot DROP ROLE (42501) or CREATE ROLE (42501)
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("r1"))))
             "42501" "unprivileged drop role")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role :name "r_denied")))
             "42501" "unprivileged create role")

            ;; Session user is still superuser postgres, so SET ROLE r2 works
            (ex-ast (asql.sql:make-stmt-set-role :name "r2" :kind :role))
            (assert-eq (pg-current-role db) "r2" "current role r2")

            ;; RESET ROLE and SET ROLE NONE both return to session user
            (assert-eq (exec-result-tag (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p t)))
                       "RESET" "reset role tag")
            (assert-eq (pg-current-role db) "postgres" "reset role -> postgres")
            (ex-ast (asql.sql:make-stmt-set-role :name "r1" :kind :role))
            (assert-eq (exec-result-tag (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p nil)))
                       "SET" "set role none tag")
            (assert-eq (pg-current-role db) "postgres" "set role none -> postgres")
            (ex-ast (asql.sql:make-stmt-set-role :name "r1" :kind :role))
            (ex-ast (asql.sql:make-stmt-set-role :name "NONE" :kind :role :reset-p nil))
            (assert-eq (pg-current-role db) "postgres" "set role 'NONE' -> postgres")

            ;; SET ROLE sup -> cannot drop session user postgres (55006) or current role sup (55006)
            (ex-ast (asql.sql:make-stmt-set-role :name "sup" :kind :role))
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("postgres"))))
             "55006" "cannot drop session user postgres while sup")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("sup"))))
             "55006" "cannot drop current user sup")
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p t))

            ;; CREATEROLE role: attribute escalation checks + automatic ADMIN OPTION on created roles
            (ex-ast (asql.sql:make-stmt-create-role :name "victim"))
            (ex-ast (asql.sql:make-stmt-create-role :name "mgr_db" :options '((:createrole . t) (:createdb . t))))
            (ex-ast (asql.sql:make-stmt-set-role :name "mgr" :kind :role))
            (ex-ast (asql.sql:make-stmt-create-role :name "sub_role"))
            (assert-true (pg-role-admin-p db "mgr" "sub_role") "creator holds ADMIN OPTION on sub_role")
            (assert-true (not (pg-role-admin-p db "mgr" "victim")) "mgr lacks ADMIN OPTION on victim")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role :name "bad_sup" :options '((:superuser . t)))))
             "42501" "createrole cannot create superuser")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role :name "bad_db" :options '((:createdb . t)))))
             "42501" "createrole without createdb cannot create createdb role")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role :name "bad_rep" :options '((:replication . t)))))
             "42501" "createrole without replication cannot create replication role")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role :name "bad_rls" :options '((:bypassrls . t)))))
             "42501" "createrole without bypassrls cannot create bypassrls role")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("sup"))))
             "42501" "createrole cannot drop superuser")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("victim"))))
             "42501" "createrole without ADMIN OPTION cannot drop victim")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("mgr"))))
             "55006" "createrole cannot drop current user")
            (ex-ast (asql.sql:make-stmt-drop-role :names '("sub_role")))
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p t))

            ;; CREATEROLE + CREATEDB can create CREATEDB role
            (ex-ast (asql.sql:make-stmt-set-role :name "mgr_db" :kind :role))
            (ex-ast (asql.sql:make-stmt-create-role :name "ok_db" :options '((:createdb . t))))
            (ex-ast (asql.sql:make-stmt-drop-role :names '("ok_db")))
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p t))

            ;; SET SESSION AUTHORIZATION r1 -> authenticated superuser postgres can still switch directly to r2
            (ex-ast (asql.sql:make-stmt-set-role :name "r1" :kind :session-authorization))
            (assert-eq (pg-session-user db) "r1" "session user r1")
            (assert-eq (pg-current-role db) "r1" "current role r1 after session auth")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-set-role :name "r2" :kind :role)))
             "42501" "non-super session user cannot set role r2")
            (ex-ast (asql.sql:make-stmt-set-role :name "r2" :kind :session-authorization))
            (assert-eq (pg-session-user db) "r2" "auth superuser switched session auth r1 -> r2")
            (assert-eq (pg-current-role db) "r2" "current role follows session auth r2")
            ;; RESET ROLE returns to r2, not postgres
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p t))
            (assert-eq (pg-current-role db) "r2" "reset role stays at session user r2")
            ;; RESET SESSION AUTHORIZATION and DEFAULT return to postgres
            (assert-eq (exec-result-tag
                        (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :session-authorization :reset-p t)))
                       "RESET" "reset session auth tag")
            (assert-eq (pg-session-user db) "postgres" "session user reset")
            (assert-eq (pg-current-role db) "postgres" "current role reset")

            (ex-ast (asql.sql:make-stmt-set-role :name "r1" :kind :session-authorization))
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :session-authorization :reset-p nil))
            (assert-eq (pg-session-user db) "postgres" "session auth DEFAULT (nil) resets")

            ;; Role memberships (IN ROLE, ROLE/USER, ADMIN) + transitive SET ROLE & DROP ROLE ADMIN
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role :name "bad_mem" :options '((:in-role . ("no_such_grp"))))))
             "42704" "missing in-role target rejected atomically")
            (assert-true (not (pg-role-exists-p db "bad_mem")) "bad_mem not created")
            (ex-ast (asql.sql:make-stmt-create-role :name "grp"))
            (ex-ast (asql.sql:make-stmt-create-role :name "mem1" :options '((:in-role . ("grp")))))
            (ex-ast (asql.sql:make-stmt-create-role :name "mem2" :options '((:in-role . ("mem1")))))
            (ex-ast (asql.sql:make-stmt-create-role :name "admin_grp" :options '((:createrole . t))))
            (ex-ast (asql.sql:make-stmt-create-role :name "managed" :options '((:admin . ("admin_grp")))))
            (ex-ast (asql.sql:make-stmt-create-role :name "adm_mgr" :options '((:createrole . t) (:in-role . ("admin_grp")))))
            (ex-ast (asql.sql:make-stmt-set-role :name "mem1" :kind :session-authorization))
            (ex-ast (asql.sql:make-stmt-set-role :name "grp" :kind :role))
            (assert-eq (pg-current-role db) "grp" "mem1 assumed grp via membership")
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :session-authorization :reset-p t))
            (ex-ast (asql.sql:make-stmt-set-role :name "mem2" :kind :session-authorization))
            (ex-ast (asql.sql:make-stmt-set-role :name "grp" :kind :role))
            (assert-eq (pg-current-role db) "grp" "mem2 assumed grp transitively")
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :session-authorization :reset-p t))
            ;; Transitive ADMIN OPTION lets adm_mgr drop managed
            (assert-true (pg-role-admin-p db "adm_mgr" "managed") "adm_mgr has transitive ADMIN on managed")
            (ex-ast (asql.sql:make-stmt-set-role :name "adm_mgr" :kind :role))
            (ex-ast (asql.sql:make-stmt-drop-role :names '("managed")))
            (assert-true (not (pg-role-exists-p db "managed")) "managed dropped by transitive admin")
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p t))
            ;; Creator auto-grant has ADMIN TRUE, SET FALSE (PG 17): can DROP, cannot SET ROLE
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p t))
            (ex-ast (asql.sql:make-stmt-set-role :name "mgr" :kind :role))
            (ex-ast (asql.sql:make-stmt-create-role :name "child_no_set"))
            (assert-true (pg-role-admin-p db "mgr" "child_no_set") "creator holds ADMIN on child_no_set")
            ;; Non-superuser CREATEROLE cannot grant IN ROLE postgres or unadministered role -> 42501
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role :name "evil_pg" :options '((:in-role . ("postgres"))))))
             "42501" "createrole cannot IN ROLE postgres")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role :name "evil_v" :options '((:in-role . ("victim"))))))
             "42501" "createrole without ADMIN cannot IN ROLE victim")
            ;; Creator can drop child_no_set, cannot SET ROLE into it without explicit SET grant
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p t))
            (ex-ast (asql.sql:make-stmt-set-role :name "mgr" :kind :session-authorization))
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-set-role :name "child_no_set" :kind :role)))
             "42501" "creator cannot SET ROLE auto-created role (SET FALSE)")
            (ex-ast (asql.sql:make-stmt-drop-role :names '("child_no_set")))
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :session-authorization :reset-p t))

            ;; Circular membership grants rejected atomically with 0LP01 (PG 17)
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role
                                 :name "x_cyc"
                                 :options '((:in-role . ("grp")) (:role . ("grp"))))))
             "0LP01" "direct circular IN ROLE g ROLE g")
            (assert-true (not (pg-role-exists-p db "x_cyc")) "x_cyc not created")
            (ex-ast (asql.sql:make-stmt-create-role :name "g2" :options '((:in-role . ("grp")))))
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-role
                                 :name "x_cyc2"
                                 :options '((:in-role . ("g2")) (:role . ("grp"))))))
             "0LP01" "transitive circular IN ROLE g2 ROLE grp")
            (assert-true (not (pg-role-exists-p db "x_cyc2")) "x_cyc2 not created")

            ;; Dropping mem1 prunes it from grp memberships
            (ex-ast (asql.sql:make-stmt-drop-role :names '("mem1")))
            (assert-true (not (assoc "mem1" (pg-role-members db "grp") :test #'string=)) "mem1 pruned from grp")
            """
        )
        self.assertIn("OK", out)

    def test_roles_tx_rollback_and_savepoints(self) -> None:
        out = _run_test(
            """
            (ex-ast (asql.sql:make-stmt-create-role :name "u1"))
            (ex-ast (asql.sql:make-stmt-create-role :name "u2"))

            ;; CREATE ROLE rolled back
            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-create-role :name "r_tx"))
            (assert-true (pg-role-exists-p db "r_tx") "r_tx visible inside tx")
            (ex "ROLLBACK")
            (assert-true (not (pg-role-exists-p db "r_tx")) "r_tx rolled back")

            ;; DROP ROLE rolled back
            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-drop-role :names '("u2")))
            (assert-true (not (pg-role-exists-p db "u2")) "u2 dropped in tx")
            (ex "ROLLBACK")
            (assert-true (pg-role-exists-p db "u2") "u2 restored after rollback")

            ;; CREATE ROLE + SAVEPOINT rollback
            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-create-role :name "r_before_sp"))
            (ex "SAVEPOINT sp1")
            (ex-ast (asql.sql:make-stmt-create-role :name "r_after_sp"))
            (ex-ast (asql.sql:make-stmt-set-role :name "u2" :kind :role))
            (assert-eq (pg-current-role db) "u2" "role u2 inside sp1")
            (ex "ROLLBACK TO SAVEPOINT sp1")
            (assert-eq (pg-current-role db) "postgres" "role reverted to postgres")
            (assert-true (pg-role-exists-p db "r_before_sp") "r_before_sp kept")
            (assert-true (not (pg-role-exists-p db "r_after_sp")) "r_after_sp rolled back")
            (ex-ast (asql.sql:make-stmt-set-role :name "u1" :kind :role))
            (ex "SAVEPOINT sp2")
            (ex-ast (asql.sql:make-stmt-set-role :name "u2" :kind :role))
            (assert-eq (pg-current-role db) "u2" "role u2 inside sp2")
            (ex "ROLLBACK TO SAVEPOINT sp2")
            (assert-eq (pg-current-role db) "u1" "role reverted to u1")
            (ex "COMMIT")
            (assert-eq (pg-current-role db) "u1" "u1 persisted on commit")
            (assert-true (pg-role-exists-p db "r_before_sp") "r_before_sp persisted on commit")

            ;; SET SESSION AUTHORIZATION rolled back
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p t))
            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-set-role :name "u1" :kind :session-authorization))
            (assert-eq (pg-session-user db) "u1" "session user u1 in tx")
            (ex "ROLLBACK")
            (assert-eq (pg-session-user db) "postgres" "session user reverted on rollback")
            (assert-eq (pg-current-role db) "postgres" "current role reverted on rollback")
            """
        )
        self.assertIn("OK", out)

    def test_roles_rejected_in_sqlite_dialect(self) -> None:
        out = _run_test(
            """
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-create-role :name "r1"))) "create role sqlite")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("r1")))) "drop role sqlite")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-set-role :name "r1" :kind :role))) "set role sqlite")
            """,
            dialect="sqlite",
        )
        self.assertIn("OK", out)

    def test_unique_nulls_not_distinct_alter_and_dml(self) -> None:
        out = _run_test(
            """
            ;; ALTER TABLE ADD CONSTRAINT UNIQUE NULLS NOT DISTINCT rejects existing dup NULLs (23505)
            (ex "CREATE TABLE nnd_dup (a INT, b INT)")
            (ex "INSERT INTO nnd_dup VALUES (NULL, 1), (NULL, 1)")
            (assert-err
             (lambda ()
               (ex-ast (asql.sql:make-stmt-alter-add-constraint
                        :table "nnd_dup" :cname "uq_nnd_dup"
                        :kind :unique :columns '("a" "b")
                        :nulls-not-distinct t)))
             "23505" "existing dup NULLs rejected")

            ;; Valid single NULL row succeeds, second NULL rejected atomically on INSERT
            (ex "CREATE TABLE nnd_ok (a INT, b INT)")
            (ex "INSERT INTO nnd_ok VALUES (NULL, 1), (NULL, 2), (1, NULL)")
            (ex-ast (asql.sql:make-stmt-alter-add-constraint
                     :table "nnd_ok" :cname "uq_nnd_ok"
                     :kind :unique :columns '("a" "b")
                     :nulls-not-distinct t))
            (assert-err
             (lambda () (ex "INSERT INTO nnd_ok VALUES (NULL, 1)"))
             "23505" "duplicate (NULL,1) on insert")
            (assert-eq (length (q "SELECT a, b FROM nnd_ok")) 3 "row count unchanged after failed insert")
            (ex "INSERT INTO nnd_ok VALUES (NULL, NULL)")
            (assert-err
             (lambda () (ex "INSERT INTO nnd_ok VALUES (NULL, NULL)"))
             "23505" "duplicate (NULL,NULL) on insert")
            (assert-eq (length (q "SELECT a, b FROM nnd_ok")) 4 "row count unchanged after second failed insert")

            ;; UPDATE creating duplicate NULL fails atomically
            (assert-err
             (lambda () (ex "UPDATE nnd_ok SET b = 1 WHERE a IS NULL AND b = 2"))
             "23505" "duplicate (NULL,1) on update")
            (assert-eq (length (q "SELECT a FROM nnd_ok WHERE a IS NULL AND b = 2")) 1 "row intact after failed update")

            ;; DROP CONSTRAINT removes NND enforcement
            (ex-ast '(:alter-drop-constraint "nnd_ok" "uq_nnd_ok" nil nil))
            (ex "INSERT INTO nnd_ok VALUES (NULL, NULL)")
            (assert-eq (length (q "SELECT a, b FROM nnd_ok")) 5 "dup NULL allowed after drop")

            ;; TX rollback restores NND metadata cleanly
            (ex "CREATE TABLE nnd_tx (x INT)")
            (ex "INSERT INTO nnd_tx VALUES (NULL)")
            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-alter-add-constraint
                     :table "nnd_tx" :cname "uq_nnd_tx"
                     :kind :unique :columns '("x")
                     :nulls-not-distinct t))
            (assert-err
             (lambda () (ex "INSERT INTO nnd_tx VALUES (NULL)"))
             "23505" "NND enforced inside tx")
            (ex "ROLLBACK")
            (ex "INSERT INTO nnd_tx VALUES (NULL)")
            (assert-eq (length (q "SELECT x FROM nnd_tx")) 2 "NND rolled back with tx")
            """
        )
        self.assertIn("OK", out)

    def test_unique_nulls_not_distinct_create_table(self) -> None:
        out = _run_test(
            """
            ;; S255 CREATE TABLE shape: (:unique-nnd (cols...)) inside stmt-create-table-uniques
            (let ((ct (asql.sql::make-stmt-create-table
                       :name "nnd_ct"
                       :columns (list (asql.sql::make-col-def :name "a" :type "INT" :type-given t)
                                      (asql.sql::make-col-def :name "b" :type "TEXT" :type-given t))
                       :uniques '((:unique-nnd ("a" "b"))))))
              (ex-ast ct))
            ;; asql-table-uniques contains plain column lists (never tagged forms)
            (let ((tbl (find-table-for-query db "nnd_ct")))
              (assert-eq (asql-table-uniques tbl) '(("a" "b")) "plain uniques stored")
              (assert-true (%unique-nnd-p db tbl (first (asql-table-uniques tbl))) "NND marker recorded"))
            (ex "INSERT INTO nnd_ct VALUES (NULL, 'x')")
            (ex "INSERT INTO nnd_ct VALUES (NULL, 'y')")
            (assert-err
             (lambda () (ex "INSERT INTO nnd_ct VALUES (NULL, 'x')"))
             "23505" "create-table NND rejects dup NULL tuple")
            (assert-eq (length (q "SELECT a, b FROM nnd_ct")) 2 "row count unchanged")

            ;; Single-col NND with col-def-unique t (exact S255 emission)
            (let ((ct1 (asql.sql::make-stmt-create-table
                        :name "nnd_ct1"
                        :columns (list (asql.sql::make-col-def :name "k" :type "INT" :type-given t :unique t)
                                       (asql.sql::make-col-def :name "t" :type "TEXT" :type-given t))
                        :uniques '((:unique-nnd ("k"))))))
              (ex-ast ct1))
            (ex "INSERT INTO nnd_ct1 (t) VALUES ('six')")
            (assert-err
             (lambda () (ex "INSERT INTO nnd_ct1 (t) VALUES ('seven')"))
             "23505" "single-col create-table NND rejects dup NULL")
            (assert-eq (length (q "SELECT k FROM nnd_ct1")) 1 "single-col row count unchanged")

            ;; ON CONFLICT DO NOTHING suppresses duplicate NULL cleanly (constraints.sql:318)
            (let ((r (ex "INSERT INTO nnd_ct1 (t) VALUES ('eight') ON CONFLICT DO NOTHING")))
              (assert-eq (exec-result-tag r) "INSERT 0 0" "untargeted DO NOTHING tag"))
            (assert-eq (length (q "SELECT t FROM nnd_ct1")) 1 "untargeted DO NOTHING row count")
            ;; Mixed batch with duplicate non-NULL, duplicate NULL, and fresh rows
            (let ((r (ex "INSERT INTO nnd_ct1 (k, t) VALUES (1, 'a'), (NULL, 'b'), (2, 'c'), (2, 'd') ON CONFLICT DO NOTHING")))
              (assert-eq (exec-result-tag r) "INSERT 0 2" "mixed batch DO NOTHING tag"))
            (assert-eq (length (q "SELECT t FROM nnd_ct1")) 3 "mixed batch row count")
            ;; Targeted ON CONFLICT (k) DO NOTHING suppresses duplicate NULL too
            (let ((r (ex "INSERT INTO nnd_ct1 (k, t) VALUES (NULL, 'z') ON CONFLICT (k) DO NOTHING")))
              (assert-eq (exec-result-tag r) "INSERT 0 0" "targeted DO NOTHING tag"))
            (assert-eq (length (q "SELECT t FROM nnd_ct1")) 3 "targeted DO NOTHING row count")
            ;; Duplicate NULL targeting a DIFFERENT unique constraint still raises 23505
            (ex-ast (asql.sql:make-stmt-alter-add-constraint
                     :table "nnd_ct1" :cname "uq_t" :kind :unique :columns '("t")))
            (assert-err
             (lambda () (ex "INSERT INTO nnd_ct1 (k, t) VALUES (NULL, 'fresh') ON CONFLICT (t) DO NOTHING"))
             "23505" "mismatched conflict target still raises 23505")

            ;; No premature NND key reservation: UNIQUE(a) + NND(b), existing (1,9),
            ;; inserting (1,NULL),(2,NULL) ON CONFLICT DO NOTHING skips (1,NULL) on UNIQUE(a)
            ;; without reserving b=NULL, so (2,NULL) IS inserted!
            (let ((ct-mix (asql.sql::make-stmt-create-table
                           :name "t_mix"
                           :columns (list (asql.sql::make-col-def :name "a" :type "INT" :type-given t :unique t)
                                          (asql.sql::make-col-def :name "b" :type "INT" :type-given t :unique t))
                           :uniques '((:unique-nnd ("b"))))))
              (ex-ast ct-mix))
            (ex "INSERT INTO t_mix VALUES (1, 9)")
            (let ((r (ex "INSERT INTO t_mix VALUES (1, NULL), (2, NULL), (3, NULL) ON CONFLICT DO NOTHING")))
              (assert-eq (exec-result-tag r) "INSERT 0 1" "t_mix inserted exactly (2,NULL)"))
            (assert-eq (q "SELECT a, b FROM t_mix ORDER BY a")
                       '((1 9) (2 :sql-null)) "t_mix rows match PG 17")
            """
        )
        self.assertIn("OK", out)

    def test_alter_col_set_storage(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE st (a TEXT, b TEXT)")

            ;; All 4 modes accepted (keyword and mixed-case string)
            (assert-eq (exec-result-tag (ex-ast '(:alter-col-set-storage "st" "a" :plain)))
                       "ALTER TABLE" "set storage tag")
            (assert-eq (pg-column-storage db "st" "a") "PLAIN" "PLAIN stored")
            (ex-ast '(:alter-col-set-storage "st" "a" "external"))
            (assert-eq (pg-column-storage db "st" "a") "EXTERNAL" "EXTERNAL stored")
            (ex-ast '(:alter-col-set-storage "st" "a" "Extended"))
            (assert-eq (pg-column-storage db "st" "a") "EXTENDED" "EXTENDED stored")
            (ex-ast '(:alter-col-set-storage "st" "a" :main))
            (assert-eq (pg-column-storage db "st" "a") "MAIN" "MAIN stored")

            ;; Missing table -> 42P01; missing col -> 42703; invalid mode -> 22023; malformed -> 42601
            (assert-err
             (lambda () (ex-ast '(:alter-col-set-storage "no_tbl" "a" :plain)))
             "42P01" "missing table")
            (assert-err
             (lambda () (ex-ast '(:alter-col-set-storage "st" "no_col" :plain)))
             "42703" "missing col")
            (assert-err
             (lambda () (ex-ast '(:alter-col-set-storage "st" "a" "bogus")))
             "22023" "invalid mode")
            (assert-err
             (lambda () (ex-ast '(:alter-col-set-storage "st" "a" 123)))
             "42601" "malformed mode")

            ;; Multi-action atomicity: failure on second action rolls back first
            (assert-err
             (lambda () (ex-ast '(:alter-multi
                                  (:alter-col-set-storage "st" "a" :plain)
                                  (:alter-col-set-storage "st" "no_col" :external))))
             "42703" "alter-multi rollback")
            (assert-eq (pg-column-storage db "st" "a") "MAIN" "storage rolled back on alter-multi error")

            ;; Valid alter-multi applies both
            (ex-ast '(:alter-multi
                      (:alter-col-set-storage "st" "a" :external)
                      (:alter-col-set-storage "st" "b" :plain)))
            (assert-eq (pg-column-storage db "st" "a") "EXTERNAL" "a updated")
            (assert-eq (pg-column-storage db "st" "b") "PLAIN" "b updated")

            ;; TX rollback & savepoints
            (ex "BEGIN")
            (ex-ast '(:alter-col-set-storage "st" "a" :main))
            (ex "SAVEPOINT sp1")
            (ex-ast '(:alter-col-set-storage "st" "a" :plain))
            (ex "ROLLBACK TO SAVEPOINT sp1")
            (assert-eq (pg-column-storage db "st" "a") "MAIN" "sp1 restored MAIN")
            (ex "ROLLBACK")
            (assert-eq (pg-column-storage db "st" "a") "EXTERNAL" "tx rollback restored EXTERNAL")

            ;; RENAME COLUMN preserves storage, DROP COLUMN clears it, RENAME TABLE moves it, DROP TABLE clears it
            (ex "ALTER TABLE st RENAME COLUMN a TO a_ren")
            (assert-eq (pg-column-storage db "st" "a") nil "old col cleared after rename")
            (assert-eq (pg-column-storage db "st" "a_ren") "EXTERNAL" "new col preserved storage after rename")
            (ex "ALTER TABLE st DROP COLUMN a_ren")
            (assert-eq (pg-column-storage db "st" "a_ren") nil "storage cleared after drop column")
            (assert-eq (pg-column-storage db "st" "b") "PLAIN" "sibling col storage intact")
            (ex "ALTER TABLE st RENAME TO st_ren")
            (assert-eq (pg-column-storage db "st_ren" "b") "PLAIN" "storage moved after rename table")
            (ex "BEGIN")
            (ex "DROP TABLE st_ren")
            (ex "ROLLBACK")
            (assert-eq (pg-column-storage db "st_ren" "b") "PLAIN" "storage restored after rollback of drop table")
            (ex "DROP TABLE st_ren")
            (assert-eq (with-type-catalog-lock
                         (let ((ht (gethash db *db-col-storage*)))
                           (and ht (gethash (db-catalog-key db "st_ren") ht))))
                       nil "storage cleared after drop table")
            """
        )
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
