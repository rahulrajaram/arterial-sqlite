#!/usr/bin/env python3
"""Wave 47 S233 tests: dropped-public handling in %pg-parse-relation-schema-locked
and drop-schema contract verification for S229 (exec-drop-schema).

Covers src/exec/ddl.lisp:
1. Dropped `public` tombstone makes `public.<rel>` resolve to :UNKNOWN
   (while `main.<rel>` stays :MAIN, `pg_temp.<rel>` stays :TEMP,
   `pg_catalog.<rel>` stays :PG-CATALOG, unqualified stays :UNQUALIFIED,
   and registered user schemas stay :USER).
2. Creating/registering/attaching/detaching partitions and inheritance entries
   against a dropped `public` schema cleanly raises SQLSTATE 3F000
   (`schema "public" does not exist`), and lookups return NIL cleanly.
3. Operations in `main.<rel>` continue working while `public` is dropped
   (including exec-pg-create-partitioned-table and exec-pg-create-partition-of).
4. Recreating `public` via register-schema clears the tombstone and restores
   `public.<rel>` -> :MAIN across partitioning and inheritance.
5. Transaction ROLLBACK and SAVEPOINT / ROLLBACK TO SAVEPOINT properly
   toggle dropped-`public` resolution.
6. drop-schema empty/duplicate/multi-schema handling and deterministic
   :table/:view dependent ordering for S229 (exec-drop-schema).
7. SQLite dialect parity (%pg-parse-relation-schema unaffected).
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


class TestW47S233DroppedPublicAndDropSchema(unittest.TestCase):
    def test_dropped_public_schema_resolution_and_3f000(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond
             (error "ASSERT FAILED: ~A" msg)))
         (assert-err-3f000-public (thunk msg)
           (let ((got-code nil)
                 (got-msg nil))
             (handler-case (funcall thunk)
               (sql-runtime-error (c)
                 (setq got-code (asql.util:asql-error-code c))
                 (setq got-msg (asql.util:asql-error-message c))))
             (unless (and got-code (string= got-code "3F000")
                          got-msg (search "public" got-msg))
               (error "ASSERT 3F000 FAILED (~A): got code=~S msg=~S"
                      msg got-code got-msg))))
         (skind-of (db name)
           (multiple-value-bind (skind key local raw)
               (%pg-parse-relation-schema db name)
             (list skind key local raw)))
         (make-int-tbl (name)
           (make-asql-table
            :name name
            :columns (vector (make-colinfo :name "id" :type "INT" :type-given t))
            :rows nil))
         (exec-sql (db sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
  (let ((db (open-db ":memory:"))
        (b1 (make-asql-partition-bound :kind :range :from '(1) :to '(10)))
        (b2 (make-asql-partition-bound :kind :range :from '(10) :to '(20)))
        (pub-stmt (asql.sql:parse-sql "CREATE TABLE public.pub_p (id INT)"))
        (unqual-stmt (asql.sql:parse-sql "CREATE TABLE unqual_p (id INT)"))
        (unqual-temp-stmt (asql.sql:parse-sql "CREATE TEMP TABLE unqual_tp (id INT)"))
        (main-stmt (asql.sql:parse-sql "CREATE TABLE main.mp2 (id INT)")))
    (register-schema db "app")
    ;; Active public resolves to :main
    (assert-true (equal (skind-of db "public.t") '(:main "t" "t" "public"))
                 "active public.t -> :main")
    (assert-true (equal (skind-of db "main.t") '(:main "t" "t" "main"))
                 "active main.t -> :main")

    ;; Populate tables in main storage + partition/inherits before dropping public
    (setf (gethash "mp" (asql-db-tables db)) (make-int-tbl "mp"))
    (setf (gethash "mc_tbl" (asql-db-tables db)) (make-int-tbl "mc_tbl"))
    (setf (gethash "base_tbl" (asql-db-tables db)) (make-int-tbl "base_tbl"))
    (register-partitioned-table db "public.mp" :range '("id"))
    (register-inherits db "public.mc_tbl" '("public.base_tbl"))

    ;; Drop public (cascade removes partition/inherits entries, leaves physical tables)
    (drop-schema db '("public") :cascade t)
    (assert-true (null (schema-exists-p db "public")) "public dropped")

    ;; 1. %pg-parse-relation-schema(-locked) resolution while public is dropped
    (assert-true (equal (skind-of db "public.t") '(:unknown "t" "t" "public"))
                 "dropped public.t -> :unknown")
    (assert-true (equal (skind-of db "  PUBLIC . T  ") '(:unknown "t" "t" "public"))
                 "dropped PUBLIC . T -> :unknown")
    (assert-true (equal (skind-of db "main.t") '(:main "t" "t" "main"))
                 "main.t stays :main even when public is dropped")
    (assert-true (equal (skind-of db "pg_temp.t") '(:temp "t" "t" "pg_temp"))
                 "pg_temp.t stays :temp")
    (assert-true (equal (skind-of db "pg_catalog.t") '(:pg-catalog "t" "t" "pg_catalog"))
                 "pg_catalog.t stays :pg-catalog")
    (assert-true (equal (skind-of db "t") '(:unqualified "t" "t" nil))
                 "unqualified t stays :unqualified")
    (assert-true (equal (skind-of db "app.t") '(:user "app.t" "t" "app"))
                 "user schema app.t stays :user")

    ;; 2. All partition & inherits mutators raise 3F000 mentioning "public"
    (assert-err-3f000-public
     (lambda () (register-partitioned-table db "public.mp" :range '("id")))
     "register-partitioned-table public.mp")
    (assert-err-3f000-public
     (lambda () (exec-pg-create-partitioned-table db pub-stmt :range '("id")))
     "exec-pg-create-partitioned-table public.pub_p")
    (assert-true (null (gethash "pub_p" (asql-db-tables db)))
                 "failed create-partitioned-table did not leave table behind")
    ;; Unqualified permanent creation also fails with 3F000 while public is dropped
    (assert-err-3f000-public
     (lambda () (exec-pg-create-partitioned-table db unqual-stmt :range '("id")))
     "exec-pg-create-partitioned-table unqualified unqual_p")
    (assert-true (null (gethash "unqual_p" (asql-db-tables db)))
                 "failed unqualified create-partitioned-table did not leave table behind")
    (assert-err-3f000-public
     (lambda () (exec-pg-create-partition-of db "unqual_p1" "main.mp" b1))
     "exec-pg-create-partition-of unqualified permanent unqual_p1")
    (assert-err-3f000-public
     (lambda () (exec-pg-create-partition-of db "unqual_p1" "main.mp" b1 :if-not-exists t))
     "exec-pg-create-partition-of unqualified permanent with if-not-exists")
    (assert-true (null (gethash "unqual_p1" (asql-db-tables db)))
                 "failed unqualified create-partition-of did not leave table behind")
    ;; Unqualified TEMP partitioned table + TEMP partition still work while public is dropped
    (exec-pg-create-partitioned-table db unqual-temp-stmt :range '("id"))
    (assert-true (find-partition-def db "pg_temp.unqual_tp")
                 "unqualified temp partitioned table succeeds while public dropped")
    (exec-pg-create-partition-of db "unqual_tp1" "pg_temp.unqual_tp" b1 :temp t)
    (assert-true (gethash "unqual_tp1" (asql-db-temp-tables db))
                 "unqualified temp partition succeeds while public dropped")
    (assert-err-3f000-public
     (lambda () (exec-pg-create-partition-of db "public.mp_1" "main.mp" b1))
     "exec-pg-create-partition-of child public.mp_1")
    (assert-true (null (gethash "mp_1" (asql-db-tables db)))
                 "failed create-partition-of did not leave table behind")
    (assert-err-3f000-public
     (lambda () (exec-pg-create-partition-of db "main.mp_1" "public.mp" b1))
     "exec-pg-create-partition-of parent public.mp")
    (assert-err-3f000-public
     (lambda () (exec-attach-partition db "public.mp" "main.mc_tbl" b1))
     "exec-attach-partition parent public.mp")
    (assert-err-3f000-public
     (lambda () (exec-attach-partition db "main.mp" "public.mc_tbl" b1))
     "exec-attach-partition child public.mc_tbl")
    (assert-err-3f000-public
     (lambda () (exec-pg-attach-partition db "public.mp" "main.mc_tbl" b1))
     "exec-pg-attach-partition parent public.mp")
    (assert-err-3f000-public
     (lambda () (exec-pg-attach-partition db "main.mp" "public.mc_tbl" b1))
     "exec-pg-attach-partition child public.mc_tbl")
    (assert-err-3f000-public
     (lambda () (exec-detach-partition db "public.mp" "main.mc_tbl"))
     "exec-detach-partition parent public.mp")
    (assert-err-3f000-public
     (lambda () (exec-detach-partition db "main.mp" "public.mc_tbl"))
     "exec-detach-partition child public.mc_tbl")
    (assert-err-3f000-public
     (lambda () (exec-pg-detach-partition db "public.mp" "main.mc_tbl"))
     "exec-pg-detach-partition parent public.mp")
    (assert-err-3f000-public
     (lambda () (exec-pg-detach-partition db "main.mp" "public.mc_tbl"))
     "exec-pg-detach-partition child public.mc_tbl")
    (assert-err-3f000-public
     (lambda () (register-inherits db "public.mc_tbl" '("main.base_tbl")))
     "register-inherits child public.mc_tbl")
    (assert-err-3f000-public
     (lambda () (register-inherits db "main.mc_tbl" '("public.base_tbl")))
     "register-inherits parent public.base_tbl")

    ;; 3. main.<rel> keeps working while public is dropped
    (register-partitioned-table db "main.mp" :range '("id"))
    (assert-true (find-partition-def db "main.mp") "find-partition-def main.mp works")
    (assert-true (null (find-partition-def db "public.mp"))
                 "find-partition-def public.mp returns NIL while dropped")
    (exec-pg-create-partitioned-table db main-stmt :range '("id"))
    (assert-true (find-partition-def db "main.mp2")
                 "exec-pg-create-partitioned-table main.mp2 succeeds while public dropped")
    (exec-pg-create-partition-of db "main.mp2_1" "main.mp2" b1)
    (assert-true (equal (pg-collect-partition-descendants db "main.mp2")
                        '(("mp2_1" . nil)))
                 "exec-pg-create-partition-of main.mp2_1 succeeds while public dropped")
    ;; Out-of-range row validation (23514) still fires on main.* while public is dropped
    (let ((bad-tbl (make-int-tbl "bad_rows")))
      (setf (asql-table-rows bad-tbl) (list (vector 99)))
      (setf (gethash "bad_rows" (asql-db-tables db)) bad-tbl)
      (let ((got nil))
        (handler-case (exec-pg-attach-partition db "main.mp2" "main.bad_rows" b2)
          (sql-runtime-error (c)
            (setq got (asql.util:asql-error-code c))))
        (assert-true (and got (string= got "23514"))
                     (format nil "expected 23514 row check on main.mp2 while public dropped, got ~S" got))))
    (assert-true (null (pg-collect-partition-descendants db "public.mp2"))
                 "pg-collect-partition-descendants public.mp2 returns NIL while dropped")
    (register-inherits db "main.mc_tbl" '("main.base_tbl"))
    (assert-true (equal (find-inherits-parents db "main.mc_tbl")
                        '(("base_tbl" . nil)))
                 "register-inherits main.mc_tbl succeeds while public dropped")
    (assert-true (null (find-inherits-parents db "public.mc_tbl"))
                 "find-inherits-parents public.mc_tbl returns NIL while dropped")
    (assert-true (null (cleanup-inherits-on-drop db "public.mc_tbl"))
                 "cleanup-inherits-on-drop public.mc_tbl is a safe no-op while dropped")
    (assert-true (equal (find-inherits-parents db "main.mc_tbl")
                        '(("base_tbl" . nil)))
                 "cleanup-inherits-on-drop on dropped public did not touch main.mc_tbl")

    ;; 4. Recreate public -> tombstone cleared, public.<rel> works again
    (register-schema db "public" :authorization "pg_owner")
    (assert-true (equal (skind-of db "public.t") '(:main "t" "t" "public"))
                 "recreated public.t -> :main")
    (assert-true (find-partition-def db "public.mp2")
                 "find-partition-def public.mp2 works after recreate")
    (exec-pg-create-partition-of db "public.mp2_2" "public.mp2" b2)
    (assert-true (gethash "mp2_2" (asql-db-tables db))
                 "create-partition-of public.mp2_2 succeeds after recreate")
    (exec-pg-create-partitioned-table db pub-stmt :range '("id"))
    (assert-true (find-partition-def db "public.pub_p")
                 "exec-pg-create-partitioned-table public.pub_p succeeds after recreate")
    (exec-pg-create-partitioned-table db unqual-stmt :range '("id"))
    (assert-true (find-partition-def db "unqual_p")
                 "exec-pg-create-partitioned-table unqualified unqual_p succeeds after recreate")
    (exec-pg-create-partition-of db "unqual_p1" "unqual_p" b1)
    (assert-true (gethash "unqual_p1" (asql-db-tables db))
                 "exec-pg-create-partition-of unqualified unqual_p1 succeeds after recreate")
    (register-inherits db "public.mc_tbl" '("public.base_tbl"))
    (assert-true (equal (find-inherits-parents db "public.mc_tbl")
                        '(("base_tbl" . nil)))
                 "register-inherits public.mc_tbl succeeds after recreate")

    ;; 5. Transaction ROLLBACK and SAVEPOINT preserve/restore tombstone cleanly
    (exec-sql db "BEGIN")
    (drop-schema db '("public") :cascade t)
    (assert-true (equal (skind-of db "public.t") '(:unknown "t" "t" "public"))
                 "dropped public inside tx -> :unknown")
    (assert-true (equal (skind-of db "main.t") '(:main "t" "t" "main"))
                 "main inside tx stays :main")
    (exec-sql db "ROLLBACK")
    (assert-true (equal (skind-of db "public.t") '(:main "t" "t" "public"))
                 "ROLLBACK restores public.t -> :main")

    (exec-sql db "BEGIN")
    (exec-sql db "SAVEPOINT sp1")
    (drop-schema db '("public") :cascade t)
    (assert-true (equal (skind-of db "public.t") '(:unknown "t" "t" "public"))
                 "dropped public inside savepoint -> :unknown")
    (exec-sql db "ROLLBACK TO SAVEPOINT sp1")
    (assert-true (equal (skind-of db "public.t") '(:main "t" "t" "public"))
                 "ROLLBACK TO SAVEPOINT restores public.t -> :main")
    (exec-sql db "COMMIT")
    (assert-true (equal (skind-of db "public.t") '(:main "t" "t" "public"))
                 "post-COMMIT public.t stays :main")

    (format t "S233_DROPPED_PUBLIC_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("S233_DROPPED_PUBLIC_OK", out)

    def test_drop_schema_contract_for_s229(self) -> None:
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
    ;; Empty / whitespace / duplicate error checks
    (setf (asql-db-schema-dirty db) nil)
    (assert-true (null (drop-schema db nil)) "empty list returns nil")
    (assert-true (null (asql-db-schema-dirty db)) "empty list does not dirty schema")
    (assert-err-code (lambda () (drop-schema db '(""))) "42601" "empty string")
    (assert-err-code (lambda () (drop-schema db '("   "))) "42601" "whitespace string")
    (assert-err-code (lambda () (drop-schema db '("missing_a" "MISSING_A")))
                     "3F000" "duplicate missing without if-exists")
    (assert-true (null (drop-schema db '("missing_a" "MISSING_A") :if-exists t))
                 "duplicate missing with if-exists returns nil")
    (assert-true (null (asql-db-schema-dirty db))
                 "duplicate missing with if-exists does not dirty schema")

    ;; Validation completes before any mutation even with mixed valid + invalid
    (register-schema db "keep_s")
    (assert-err-code (lambda () (drop-schema db '("keep_s" ""))) "42601"
                     "empty second name fails before lock/mutation")
    (assert-true (schema-exists-p db "keep_s") "keep_s intact after 42601")

    ;; Multi-schema deterministic order + case-insensitive dedup + table/view retention
    (register-schema db "s_alpha")
    (register-schema db "s_beta")
    (setf (gethash "s_alpha.t_b" (asql-db-tables db)) :tbl)
    (setf (gethash "s_alpha.t_a" (asql-db-tables db)) :tbl)
    (setf (gethash "S_ALPHA.T_C" (asql-db-tables db)) :tbl)
    (setf (gethash "s_alpha.v_2" (asql-db-views db)) :vw)
    (setf (gethash "s_alpha.v_1" (asql-db-views db)) :vw)
    (setf (gethash "s_beta.t_1" (asql-db-tables db)) :tbl)
    (setf (gethash "s_beta.v_1" (asql-db-views db)) :vw)

    ;; RESTRICT fails atomically across duplicate/multi-schema names
    (assert-err-code (lambda () (drop-schema db '("keep_s" "s_alpha" "S_ALPHA")))
                     "2BP01" "restrict fails atomically")
    (assert-true (schema-exists-p db "keep_s") "keep_s intact after 2BP01")
    (assert-true (schema-exists-p db "s_alpha") "s_alpha intact after 2BP01")

    ;; CASCADE deduplicates targets and returns deterministic per-schema sorted deps
    (let ((deps (drop-schema db '("s_beta" "s_alpha" " S_BETA " "S_ALPHA") :cascade t)))
      (assert-true (equal deps
                          '((:table . "s_beta.t_1")
                            (:view . "s_beta.v_1")
                            (:table . "S_ALPHA.T_C")
                            (:table . "s_alpha.t_a")
                            (:table . "s_alpha.t_b")
                            (:view . "s_alpha.v_1")
                            (:view . "s_alpha.v_2")))
                   (format nil "unexpected multi-schema deps: ~S" deps)))
    ;; Physical tables and views remain for caller/engine (exec-drop-schema)
    (assert-true (gethash "s_alpha.t_a" (asql-db-tables db)) "s_alpha.t_a retained")
    (assert-true (gethash "s_alpha.v_1" (asql-db-views db)) "s_alpha.v_1 retained")
    (assert-true (gethash "s_beta.t_1" (asql-db-tables db)) "s_beta.t_1 retained")
    (assert-true (gethash "s_beta.v_1" (asql-db-views db)) "s_beta.v_1 retained")
    (assert-true (null (schema-exists-p db "s_alpha")) "s_alpha dropped")
    (assert-true (null (schema-exists-p db "s_beta")) "s_beta dropped")

    ;; Duplicate public drop reports unqualified + public. tables/views once, sorted
    (setf (gethash "z_tbl" (asql-db-tables db)) :tbl)
    (setf (gethash "a_tbl" (asql-db-tables db)) :tbl)
    (setf (gethash "public.m_tbl" (asql-db-tables db)) :tbl)
    (setf (gethash "z_vw" (asql-db-views db)) :vw)
    (setf (gethash "a_vw" (asql-db-views db)) :vw)
    (let ((pdeps (drop-schema db '("public" "PUBLIC" " public ") :cascade t)))
      (assert-true (equal pdeps
                          '((:table . "a_tbl")
                            (:table . "public.m_tbl")
                            (:table . "z_tbl")
                            (:view . "a_vw")
                            (:view . "z_vw")))
                   (format nil "unexpected public deps: ~S" pdeps)))
    (assert-true (null (schema-exists-p db "public")) "public dropped once")
    (assert-true (gethash "a_tbl" (asql-db-tables db)) "a_tbl retained for engine")
    (assert-true (gethash "a_vw" (asql-db-views db)) "a_vw retained for engine")

    (format t "S233_DROP_SCHEMA_CONTRACT_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("S233_DROP_SCHEMA_CONTRACT_OK", out)

    def test_sqlite_dialect_unaffected(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (multiple-value-bind (s1 k1 l1 r1) (%pg-parse-relation-schema db "public.t")
    (unless (and (eq s1 :main) (string= k1 "t") (string= l1 "t") (string= r1 "public"))
      (error "expected public.t -> :main in sqlite, got ~S" (list s1 k1 l1 r1))))
  (multiple-value-bind (s2 k2 l2 r2) (%pg-parse-relation-schema db "main.t")
    (unless (and (eq s2 :main) (string= k2 "t") (string= l2 "t") (string= r2 "main"))
      (error "expected main.t -> :main in sqlite, got ~S" (list s2 k2 l2 r2))))
  (format t "S233_SQLITE_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("S233_SQLITE_OK", out)


if __name__ == "__main__":
    unittest.main()
