#!/usr/bin/env python3
"""Wave 51 S254 tests: user-schema types/domains/functions & drop-schema sequences.

Covers src/exec/ddl.lisp:
1. exec-create-type-composite / exec-drop-type / find-composite-type in user schemas
   (keyed as `<schema>.<name>', self-ref & cross-schema isolation, array elem
   validation, 2BP01/CASCADE dependents, TEMP-in-user 42601, pg_catalog 42501,
   unregistered schema & information_schema 3F000, empty local name 42601).
2. exec-create-domain / exec-drop-domain / find-domain / resolve-domain-type in
   user schemas (same-local-name derived domain chain across public + user schema,
   domain over user-schema composite, 42809 on composite, 2BP01/CASCADE).
3. exec-create-function / exec-drop-function / find-function-def in user schemas
   (coexistence with public, overloads, OR REPLACE, 42723, 42P13, 42725, 42883).
4. Dropped `public' schema raises 3F000 for unqualified & `public.*' permanent
   CREATE, 3F000 for `public.*' DROP, NIL for lookups, while TEMP/pg_temp and
   active user schemas continue to work.
5. drop-schema sequence cleanup when `*db-pg-sequences*' is bound with structured
   `(schema-lc . base-lc)' keys: RESTRICT raises 2BP01 with zero mutation, CASCADE
   removes matching sequences (including mixed-case keys and `public') while
   preserving other schemas and temp sequences, atomic rollback restores exact
   sequence object identity on injected error, unbound `*db-pg-sequences*' is a
   safe no-op, and SQL CREATE/DROP SCHEMA works end-to-end with CREATE SEQUENCE.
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
        try:
            os.unlink(tf_path)
        except OSError:
            pass
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


class TestW51S254UserSchemasAndSequences(unittest.TestCase):
    def test_user_schema_composite_types(self) -> None:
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
    (register-schema db "fkpart0")

    ;; Create same-named composite types in public and fkpart0
    (exec-create-type-composite db "mytype" '(("p" . "int")))
    (exec-create-type-composite db "fkpart0.mytype" '(("id" . "int") ("label" . "text")))
    (let ((ty (find-composite-type db "FKPART0.MYTYPE"))
          (pty (find-composite-type db "mytype")))
      (assert-true ty "find-composite-type finds fkpart0.mytype")
      (assert-true (string= (asql-type-name ty) "mytype") "type local name preserved")
      (assert-true (string= (asql-type-schema ty) "fkpart0") "type schema is fkpart0")
      (assert-true (null (asql-type-temp ty)) "type is permanent")
      (assert-true (and pty (string= (asql-type-schema pty) "public")) "public.mytype distinct"))

    ;; Array elem validity + nested composite + array field in user schema
    (assert-true (%pg-valid-array-elem-type-p db "fkpart0.mytype")
                 "fkpart0.mytype valid array elem type")
    (assert-true (not (%pg-valid-array-elem-type-p db "nosuch.mytype"))
                 "nosuch.mytype invalid array elem type")
    (exec-create-type-composite db "fkpart0.outer_t" '(("m" . "fkpart0.mytype")))
    (exec-create-type-composite db "fkpart0.arr_t" '(("ms" . "fkpart0.mytype[]")))

    ;; Cross-schema same-name reference is NOT falsely rejected as self-reference
    (exec-create-type-composite db "same_n" '(("x" . "int")))
    (exec-create-type-composite db "fkpart0.same_n" '(("base" . "same_n")))

    ;; Direct self-reference in user schema raises 42P16
    (assert-err-code
     (lambda () (exec-create-type-composite db "fkpart0.self_t" '(("x" . "fkpart0.self_t"))))
     "42P16" "self-reference in user schema rejected")

    ;; Duplicate type in user schema raises 42710; IF NOT EXISTS is no-op
    (assert-err-code
     (lambda () (exec-create-type-composite db "fkpart0.mytype" '(("z" . "int"))))
     "42710" "duplicate user-schema type rejected")
    (exec-create-type-composite db "fkpart0.mytype" '(("z" . "int")) :if-not-exists t)

    ;; Error cases: TEMP in user schema (42601), pg_catalog (42501), empty local (42601), unknown (3F000)
    (assert-err-code
     (lambda () (exec-create-type-composite db "fkpart0.tmp_t" '(("a" . "int")) :temp t))
     "42601" "TEMP composite type in user schema rejected")
    (assert-err-code
     (lambda () (exec-create-type-composite db "pg_catalog.bad_t" '(("a" . "int"))))
     "42501" "pg_catalog composite type rejected")
    (assert-err-code
     (lambda () (exec-create-type-composite db "fkpart0." '(("a" . "int"))))
     "42601" "trailing-dot empty type name rejected")
    (dolist (bad '("nosuch.t" "information_schema.t"))
      (assert-err-code
       (lambda () (exec-create-type-composite db bad '(("a" . "int"))))
       "3F000" (format nil "create type rejects ~A" bad))
      (assert-err-code
       (lambda () (exec-drop-type db bad))
       "3F000" (format nil "drop type rejects ~A" bad)))
    (exec-drop-type db "nosuch.t" :if-exists t)
    (assert-err-code
     (lambda () (exec-drop-type db "pg_catalog.int4"))
     "42704" "drop type pg_catalog raises 42704")
    (exec-drop-type db "pg_catalog.int4" :if-exists t)

    ;; Add table column + domain referencing fkpart0.mytype; verify RESTRICT (2BP01) and CASCADE
    (exec-create-domain db "fkpart0.cdom" "fkpart0.mytype")
    (setf (gethash "fkpart0.holder" (asql-db-tables db))
          (make-asql-table
           :name "holder"
           :columns (vector (make-colinfo :name "id" :type "int" :type-given t)
                            (make-colinfo :name "val" :type "FKPART0.MYTYPE" :type-given t))
           :rows (list (vector 1 "(1,a)"))))
    (assert-err-code
     (lambda () (exec-drop-type db "fkpart0.mytype"))
     "2BP01" "drop fkpart0.mytype RESTRICT blocked by dependents")
    (exec-drop-type db "fkpart0.mytype" :cascade t)
    (assert-true (null (find-composite-type db "fkpart0.mytype")) "fkpart0.mytype dropped")
    (assert-true (null (find-composite-type db "fkpart0.outer_t")) "fkpart0.outer_t cascaded")
    (assert-true (null (find-domain db "fkpart0.cdom")) "fkpart0.cdom cascaded")
    (assert-true (= 1 (length (asql-table-columns (gethash "fkpart0.holder" (asql-db-tables db)))))
                 "dependent table column stripped on cascade")
    (assert-true (find-composite-type db "mytype") "public.mytype untouched")
    (assert-true (find-composite-type db "fkpart0.same_n") "unrelated user type untouched")
    (assert-err-code
     (lambda () (exec-drop-type db "fkpart0.missing"))
     "42704" "drop missing user-schema type raises 42704")
    (exec-drop-type db "fkpart0.missing" :if-exists t)
    (format t "USER_SCHEMA_TYPES_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("USER_SCHEMA_TYPES_OK", out)

    def test_user_schema_domains_and_functions(self) -> None:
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
    (register-schema db "fkpart0")

    ;; Domains: same local name derived across public -> fkpart0 must compose BOTH checks
    (exec-create-domain db "dup_d" "int"
                        :check-fn (lambda (v)
                                    (when (< v 0)
                                      (error 'sql-runtime-error :code "23514" :message "base < 0"))))
    (exec-create-domain db "fkpart0.dup_d" "dup_d"
                        :check-fn (lambda (v)
                                    (when (> v 10)
                                      (error 'sql-runtime-error :code "23514" :message "derived > 10"))))
    (let ((d (find-domain db "FKPART0.DUP_D"))
          (res (resolve-domain-type db "fkpart0.dup_d")))
      (assert-true d "find-domain finds fkpart0.dup_d")
      (assert-true (string= (asql-domain-name d) "dup_d") "domain local name preserved")
      (assert-true (string= (asql-domain-schema d) "fkpart0") "domain schema is fkpart0")
      (assert-true (eq (first res) :domain) "resolve-domain-type returns :domain")
      (let ((cfn (third res)))
        (funcall cfn 5)
        (assert-err-code (lambda () (funcall cfn -1)) "23514" "base domain check composed")
        (assert-err-code (lambda () (funcall cfn 11)) "23514" "derived domain check composed")))

    ;; Domain over user-schema composite type with AST CHECK constraint
    (exec-create-type-composite db "fkpart0.pair_t" '(("a" . "int") ("b" . "int")))
    (assert-err-code
     (lambda () (exec-drop-domain db "fkpart0.pair_t"))
     "42809" "drop domain on user-schema composite raises 42809")
    (exec-create-domain db "fkpart0.d_pair" "fkpart0.pair_t")
    (assert-true (equal (asql-domain-base-dep (find-domain db "fkpart0.d_pair"))
                        '(:composite "fkpart0.pair_t" nil))
                 "domain base-dep records qualified user-schema composite key")

    ;; Domain errors
    (assert-err-code
     (lambda () (exec-create-domain db "fkpart0.tmp_d" "int" :temp t))
     "42601" "TEMP domain in user schema rejected")
    (assert-err-code
     (lambda () (exec-create-domain db "pg_catalog.bad_d" "int"))
     "42501" "pg_catalog domain rejected")
    (assert-err-code
     (lambda () (exec-create-domain db "fkpart0." "int"))
     "42601" "trailing-dot empty domain name rejected")
    (dolist (bad '("nosuch.d" "information_schema.d"))
      (assert-err-code
       (lambda () (exec-create-domain db bad "int"))
       "3F000" (format nil "create domain rejects ~A" bad))
      (assert-err-code
       (lambda () (exec-drop-domain db bad))
       "3F000" (format nil "drop domain rejects ~A" bad)))
    (exec-drop-domain db "nosuch.d" :if-exists t)

    ;; Domain drop isolates fkpart0 from public
    (exec-drop-domain db "fkpart0.dup_d")
    (assert-true (null (find-domain db "fkpart0.dup_d")) "fkpart0.dup_d dropped")
    (assert-true (find-domain db "dup_d") "public.dup_d untouched")

    ;; Functions in user schema: coexist with public, overloads, OR REPLACE, errors
    (exec-create-function db "myfn" '("int") "int" :body "SELECT $1 + 1")
    (exec-create-function db "fkpart0.myfn" '("int") "int" :body "SELECT $1 + 10")
    (exec-create-function db "fkpart0.myfn" '("text") "text" :body "SELECT $1")
    (let ((f1 (find-function-def db "FKPART0.MYFN" '("integer")))
          (pf (find-function-def db "myfn" '("integer"))))
      (assert-true f1 "find-function-def finds fkpart0.myfn(int)")
      (assert-true (string= (asql-func-def-name f1) "myfn") "func local name preserved")
      (assert-true (string= (asql-func-def-schema f1) "fkpart0") "func schema is fkpart0")
      (assert-true (string= (asql-func-def-body f1) "SELECT $1 + 10") "fkpart0 body distinct")
      (assert-true (string= (asql-func-def-body pf) "SELECT $1 + 1") "public body distinct"))

    (assert-err-code
     (lambda () (exec-create-function db "fkpart0.myfn" '("int4") "int" :body "dup"))
     "42723" "duplicate user-schema func signature rejected")
    (assert-err-code
     (lambda () (exec-create-function db "fkpart0.myfn" '("int4") "text"
                                      :body "badret" :or-replace-p t))
     "42P13" "OR REPLACE changing return type rejected")
    (exec-create-function db "fkpart0.myfn" '("int4") "int"
                          :body "SELECT $1 + 100" :or-replace-p t)
    (assert-true (string= (asql-func-def-body (find-function-def db "fkpart0.myfn" '("int")))
                          "SELECT $1 + 100")
                 "OR REPLACE updated fkpart0.myfn(int)")
    (assert-true (string= (asql-func-def-body (find-function-def db "myfn" '("int")))
                          "SELECT $1 + 1")
                 "OR REPLACE left public.myfn(int) untouched")

    (assert-err-code
     (lambda () (exec-create-function db "fkpart0.tmp_f" '() "int" :body "1" :temp-p t))
     "42601" "TEMP function in user schema rejected")
    (assert-err-code
     (lambda () (exec-create-function db "pg_catalog.bad_f" '() "int" :body "1"))
     "42501" "pg_catalog function rejected")
    (assert-err-code
     (lambda () (exec-create-function db "fkpart0." '() "int" :body "1"))
     "42601" "trailing-dot empty func name rejected")
    (dolist (bad '("nosuch.f" "information_schema.f"))
      (assert-err-code
       (lambda () (exec-create-function db bad '() "int" :body "1"))
       "3F000" (format nil "create function rejects ~A" bad))
      (assert-err-code
       (lambda () (exec-drop-function db bad))
       "3F000" (format nil "drop function rejects ~A" bad)))
    (exec-drop-function db "nosuch.f" :if-exists t)
    (assert-err-code
     (lambda () (exec-drop-function db "pg_catalog.now"))
     "42883" "drop pg_catalog function raises 42883")
    (exec-drop-function db "pg_catalog.now" :if-exists t)

    ;; Ambiguous drop without arg types -> 42725; specific drop isolates fkpart0 from public
    (assert-err-code
     (lambda () (exec-drop-function db "fkpart0.myfn"))
     "42725" "ambiguous user-schema drop raises 42725")
    (exec-drop-function db "fkpart0.myfn" :arg-types '("integer"))
    (assert-true (null (find-function-def db "fkpart0.myfn" '("int"))) "fkpart0.myfn(int) dropped")
    (assert-true (find-function-def db "fkpart0.myfn" '("text")) "fkpart0.myfn(text) retained")
    (assert-true (find-function-def db "myfn" '("int")) "public.myfn(int) untouched")
    (exec-drop-function db "fkpart0.myfn")
    (assert-true (null (find-function-def db "fkpart0.myfn")) "unique overload dropped")

    ;; Dropped `public' rejects unqualified & public.* permanent CREATE, allows TEMP & user schema
    (drop-schema db '("public") :cascade t)
    (assert-true (null (find-composite-type db "public.mytype")) "lookup public type nil after drop")
    (assert-true (null (find-domain db "public.dup_d")) "lookup public domain nil after drop")
    (assert-true (null (find-function-def db "public.myfn")) "lookup public func nil after drop")
    (dolist (nm '("unq_x" "public.x"))
      (assert-err-code
       (lambda () (exec-create-type-composite db nm '(("a" . "int"))))
       "3F000" (format nil "create type ~A after public drop" nm))
      (assert-err-code
       (lambda () (exec-create-domain db nm "int"))
       "3F000" (format nil "create domain ~A after public drop" nm))
      (assert-err-code
       (lambda () (exec-create-function db nm '() "int" :body "1"))
       "3F000" (format nil "create func ~A after public drop" nm)))
    (assert-err-code (lambda () (exec-drop-type db "public.x")) "3F000" "drop public type 3F000")
    (assert-err-code (lambda () (exec-drop-domain db "public.x")) "3F000" "drop public domain 3F000")
    (assert-err-code (lambda () (exec-drop-function db "public.x")) "3F000" "drop public func 3F000")
    (exec-drop-type db "public.x" :if-exists t)
    (exec-drop-domain db "public.x" :if-exists t)
    (exec-drop-function db "public.x" :if-exists t)

    ;; TEMP and user schema still succeed with public dropped
    (exec-create-type-composite db "tmp_ok" '(("a" . "int")) :temp t)
    (exec-create-domain db "tmp_dom" "int" :temp t)
    (exec-create-function db "pg_temp.tmp_fn" '() "int" :body "1")
    (exec-create-type-composite db "fkpart0.still_ok" '(("a" . "int")))
    (assert-true (find-composite-type db "pg_temp.tmp_ok") "temp type ok after public drop")
    (assert-true (find-domain db "pg_temp.tmp_dom") "temp domain ok after public drop")
    (assert-true (find-function-def db "pg_temp.tmp_fn") "temp func ok after public drop")
    (assert-true (find-composite-type db "fkpart0.still_ok") "user type ok after public drop")
    (format t "USER_SCHEMA_DOMAINS_FUNCS_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("USER_SCHEMA_DOMAINS_FUNCS_OK", out)

    def test_drop_schema_sequence_cleanup_and_rollback(self) -> None:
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
                      msg expected-code got))))
         (run-sql (d sql)
           (exec-statement-1 d (first (asql.sql:parse-sql-all sql)) nil)))
  (let ((db (open-db ":memory:")))
    ;; End-to-end SQL CREATE SCHEMA + CREATE SEQUENCE + DROP SCHEMA RESTRICT/CASCADE
    (run-sql db "CREATE SCHEMA seq_s")
    (run-sql db "CREATE SCHEMA other_s")
    (run-sql db "CREATE SEQUENCE seq_s.q1")
    (run-sql db "CREATE SEQUENCE other_s.q1")
    (run-sql db "CREATE TEMP SEQUENCE tmp_q1")

    ;; Also seed a mixed-case structured key directly to confirm case-insensitive match
    (let* ((seq-ht (gethash db *db-pg-sequences*))
           (mixed-key (cons "SEQ_S" "Q2"))
           (mixed-obj (make-asql-pg-sequence :name "Q2" :schema "SEQ_S")))
      (setf (gethash mixed-key seq-ht) mixed-obj)

      ;; RESTRICT via SQL and direct drop-schema sees sequences in seq_s (2BP01, zero mutation)
      (assert-err-code (lambda () (run-sql db "DROP SCHEMA seq_s RESTRICT")) "2BP01"
                       "SQL DROP SCHEMA RESTRICT blocked by sequence")
      (assert-err-code (lambda () (drop-schema db '("seq_s"))) "2BP01"
                       "drop-schema RESTRICT blocked by sequence")
      (assert-true (schema-exists-p db "seq_s") "seq_s still exists after 2BP01")
      (assert-true (gethash (cons "seq_s" "q1") seq-ht) "seq_s.q1 untouched after 2BP01")
      (assert-true (eq (gethash mixed-key seq-ht) mixed-obj) "SEQ_S.Q2 untouched after 2BP01")

      ;; Atomic rollback on injected error inside drop-schema CASCADE restores exact seq identity
      (let ((orig-dirty (symbol-function 'db-mark-schema-dirty))
            (orig-q1 (gethash (cons "seq_s" "q1") seq-ht))
            (caught nil))
        (setf (fdefinition 'db-mark-schema-dirty)
              (lambda (d)
                (declare (ignore d))
                (error 'sql-runtime-error :code "XX000" :message "injected dirty failure")))
        (unwind-protect
             (handler-case (drop-schema db '("seq_s") :cascade t)
               (sql-runtime-error () (setq caught t)))
          (setf (fdefinition 'db-mark-schema-dirty) orig-dirty))
        (assert-true caught "injected failure propagated")
        (assert-true (schema-exists-p db "seq_s") "seq_s restored after rollback")
        (let ((restored-ht (gethash db *db-pg-sequences*)))
          (assert-true (eq (gethash (cons "seq_s" "q1") restored-ht) orig-q1)
                       "seq_s.q1 identity restored after rollback")
          (assert-true (eq (gethash mixed-key restored-ht) mixed-obj)
                       "SEQ_S.Q2 identity restored after rollback")))

      ;; CASCADE drops seq_s sequences, returns (:sequence . "...") deps, keeps other_s & temp
      (let ((deps (drop-schema db '("seq_s") :cascade t)))
        (assert-true (member '(:sequence . "SEQ_S.Q2") deps :test #'equal)
                     "deps reports SEQ_S.Q2")
        (assert-true (member '(:sequence . "seq_s.q1") deps :test #'equal)
                     "deps reports seq_s.q1")
        (let ((post-ht (gethash db *db-pg-sequences*)))
          (assert-true (null (gethash (cons "seq_s" "q1") post-ht)) "seq_s.q1 removed")
          (assert-true (null (gethash mixed-key post-ht)) "SEQ_S.Q2 removed")
          (assert-true (gethash (cons "other_s" "q1") post-ht) "other_s.q1 retained"))
        (assert-true (gethash (cons "pg_temp" "tmp_q1") (gethash db *db-temp-pg-sequences*))
                     "temp sequence retained")))

    ;; public sequence blocks RESTRICT and is removed on CASCADE
    (run-sql db "CREATE SEQUENCE pub_seq")
    (assert-err-code (lambda () (drop-schema db '("public"))) "2BP01"
                     "public sequence blocks DROP SCHEMA public RESTRICT")
    (let ((pdeps (drop-schema db '("public") :cascade t)))
      (assert-true (member '(:sequence . "public.pub_seq") pdeps :test #'equal)
                   "deps reports public.pub_seq")
      (assert-true (null (gethash (cons "public" "pub_seq") (gethash db *db-pg-sequences*)))
                   "public.pub_seq removed"))

    ;; End-to-end SQL DROP SCHEMA CASCADE removes sequence
    (run-sql db "CREATE SCHEMA sql_s")
    (run-sql db "CREATE SEQUENCE sql_s.sq1")
    (run-sql db "DROP SCHEMA sql_s CASCADE")
    (assert-true (null (schema-exists-p db "sql_s")) "sql_s dropped via SQL")
    (assert-true (null (gethash (cons "sql_s" "sq1") (gethash db *db-pg-sequences*)))
                 "sql_s.sq1 removed via SQL DROP SCHEMA CASCADE")

    ;; Unbound *db-pg-sequences* is handled safely without error
    (let ((saved-seqs (symbol-value '*db-pg-sequences*)))
      (makunbound '*db-pg-sequences*)
      (unwind-protect
           (progn
             (register-schema db "empty_unbound")
             (assert-true (null (drop-schema db '("empty_unbound")))
                          "drop-schema works when *db-pg-sequences* is unbound"))
        (setf (symbol-value '*db-pg-sequences*) saved-seqs)))
    (format t "DROP_SCHEMA_SEQUENCES_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("DROP_SCHEMA_SEQUENCES_OK", out)

    def test_astra_audit_fixes(self) -> None:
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
    ;; P1a: temp domain shadows public composite for unqualified lookup & dep spec
    (exec-create-type-composite db "sh_t" '(("a" . "int")))
    (exec-create-domain db "sh_t" "int" :temp t)
    (assert-true (null (find-composite-type db "sh_t"))
                 "temp domain shadows public composite in find-composite-type")
    (assert-true (null (%pg-resolve-composite-dep-spec db "sh_t"))
                 "temp domain shadows public composite in %pg-resolve-composite-dep-spec")
    (assert-true (find-composite-type db "public.sh_t")
                 "explicit public.sh_t composite still resolves")
    (assert-true (equal (%pg-resolve-composite-dep-spec db "public.sh_t") '("sh_t" . nil))
                 "explicit public.sh_t dep spec still resolves")
    (assert-true (null (find-composite-type db "pg_temp.sh_t"))
                 "pg_temp.sh_t is a domain, not a composite")
    (exec-drop-domain db "pg_temp.sh_t")
    (assert-true (find-composite-type db "sh_t")
                 "public.sh_t visible again after dropping temp domain")

    ;; P2: empty local names rejected with 42601 BEFORE lookup and IF EXISTS suppression
    (register-schema db "fkpart0")
    (dolist (bad '("" "   " "fkpart0." "public." "nosuch." "pg_catalog." "pg_temp."))
      (dolist (ife '(nil t))
        (assert-err-code (lambda () (exec-drop-type db bad :if-exists ife))
                         "42601" (format nil "drop type ~S if-exists=~S" bad ife))
        (assert-err-code (lambda () (exec-drop-domain db bad :if-exists ife))
                         "42601" (format nil "drop domain ~S if-exists=~S" bad ife))
        (assert-err-code (lambda () (exec-drop-function db bad :if-exists ife))
                         "42601" (format nil "drop func ~S if-exists=~S" bad ife))))

    ;; P1b: atomic schema + duplicate revalidation inside final with-type-catalog-lock
    ;; 1) exec-create-type-composite: schema dropped mid-flight -> 3F000, no orphan
    (register-schema db "race_t")
    (let ((orig-cycle (symbol-function '%pg-type-has-cycle-p)))
      (setf (fdefinition '%pg-type-has-cycle-p)
            (lambda (&rest args)
              (declare (ignore args))
              (drop-schema db '("race_t"))
              nil))
      (unwind-protect
           (assert-err-code
            (lambda () (exec-create-type-composite db "race_t.ty" '(("a" . "int"))))
            "3F000" "race DROP SCHEMA during create type raises 3F000")
        (setf (fdefinition '%pg-type-has-cycle-p) orig-cycle)))
    (assert-true (let ((ht (db-main-types db nil)))
                   (or (null ht) (null (gethash "race_t.ty" ht))))
                 "no orphaned type after race DROP SCHEMA")

    ;; 2) exec-create-type-composite: competing CREATE mid-flight -> 42710 / IF NOT EXISTS preserves winner
    (register-schema db "race_dup")
    (let ((orig-cycle (symbol-function '%pg-type-has-cycle-p))
          (winner (make-asql-type :name "ty" :schema "race_dup" :fields '(("w" . "int")))))
      (setf (fdefinition '%pg-type-has-cycle-p)
            (lambda (&rest args)
              (declare (ignore args))
              (setf (gethash "race_dup.ty" (db-main-types db)) winner)
              nil))
      (unwind-protect
           (progn
             (assert-err-code
              (lambda () (exec-create-type-composite db "race_dup.ty" '(("l" . "int"))))
              "42710" "race duplicate create type raises 42710")
             (assert-true (eq (gethash "race_dup.ty" (db-main-types db)) winner)
                          "winner preserved after 42710")
             (exec-create-type-composite db "race_dup.ty" '(("l" . "int")) :if-not-exists t)
             (assert-true (eq (gethash "race_dup.ty" (db-main-types db)) winner)
                          "winner preserved after IF NOT EXISTS"))
        (setf (fdefinition '%pg-type-has-cycle-p) orig-cycle)))

    ;; 3) exec-create-domain: schema dropped & competing CREATE mid-flight
    (register-schema db "race_d")
    (let ((orig-valid (symbol-function '%pg-valid-array-elem-type-p)))
      (setf (fdefinition '%pg-valid-array-elem-type-p)
            (lambda (&rest args)
              (declare (ignore args))
              (drop-schema db '("race_d"))
              t))
      (unwind-protect
           (assert-err-code
            (lambda () (exec-create-domain db "race_d.dom" "int"))
            "3F000" "race DROP SCHEMA during create domain raises 3F000")
        (setf (fdefinition '%pg-valid-array-elem-type-p) orig-valid)))
    (assert-true (let ((ht (db-main-domains db nil)))
                   (or (null ht) (null (gethash "race_d.dom" ht))))
                 "no orphaned domain after race DROP SCHEMA")

    (register-schema db "race_dd")
    (let ((orig-valid (symbol-function '%pg-valid-array-elem-type-p))
          (winner (make-asql-domain :name "dom" :schema "race_dd" :base-type "int")))
      (setf (fdefinition '%pg-valid-array-elem-type-p)
            (lambda (&rest args)
              (declare (ignore args))
              (setf (gethash "race_dd.dom" (db-main-domains db)) winner)
              t))
      (unwind-protect
           (progn
             (assert-err-code
              (lambda () (exec-create-domain db "race_dd.dom" "text"))
              "42710" "race duplicate create domain raises 42710")
             (assert-true (eq (gethash "race_dd.dom" (db-main-domains db)) winner)
                          "domain winner preserved after 42710")
             (exec-create-domain db "race_dd.dom" "text" :if-not-exists t)
             (assert-true (eq (gethash "race_dd.dom" (db-main-domains db)) winner)
                          "domain winner preserved after IF NOT EXISTS"))
        (setf (fdefinition '%pg-valid-array-elem-type-p) orig-valid)))

    ;; 4) exec-create-function: schema dropped mid-flight -> 3F000, no orphan
    (register-schema db "race_f")
    (let ((orig-norm (symbol-function '%pg-normalize-func-type)))
      (setf (fdefinition '%pg-normalize-func-type)
            (lambda (raw)
              (drop-schema db '("race_f") :if-exists t)
              (funcall orig-norm raw)))
      (unwind-protect
           (assert-err-code
            (lambda () (exec-create-function db "race_f.fn" '() "int" :body "1"))
            "3F000" "race DROP SCHEMA during create function raises 3F000")
        (setf (fdefinition '%pg-normalize-func-type) orig-norm)))
    (assert-true (let ((ht (db-main-functions db nil)))
                   (or (null ht) (null (gethash "race_f.fn" ht))))
                 "no orphaned function after race DROP SCHEMA")

    ;; 5) public dropped mid-flight during unqualified permanent CREATE -> 3F000
    (let ((orig-cycle (symbol-function '%pg-type-has-cycle-p)))
      (setf (fdefinition '%pg-type-has-cycle-p)
            (lambda (&rest args)
              (declare (ignore args))
              (drop-schema db '("public") :cascade t)
              nil))
      (unwind-protect
           (assert-err-code
            (lambda () (exec-create-type-composite db "pub_race_ty" '(("a" . "int"))))
            "3F000" "race DROP SCHEMA public during unqualified create type raises 3F000")
        (setf (fdefinition '%pg-type-has-cycle-p) orig-cycle)))
    (assert-true (let ((ht (db-main-types db nil)))
                   (or (null ht) (null (gethash "pub_race_ty" ht))))
                 "no orphaned public type after race DROP SCHEMA public")

    (format t "ASTRA_AUDIT_FIXES_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("ASTRA_AUDIT_FIXES_OK", out)


if __name__ == "__main__":
    unittest.main()
