#!/usr/bin/env python3
"""Wave 34 S137 tests: _CHAR P2 fix and minimal PostgreSQL domain catalog.

Covers src/exec/ddl.lisp:
1. _CHAR is PG internal "char"[] (oid 1002), not bpchar[]/char[] (oid 1014):
   - %pg-normalize-underscore-array-type returns NIL for _char and pg_catalog._char
   - CREATE TYPE ... (c _char) fails with 42704 (atomic)
   - Remaining 16 underscore array aliases still normalize properly
2. Minimal transactional, mutex-guarded domain catalog:
   - exec-create-domain, find-domain, resolve-domain-type, exec-drop-domain,
     exec-drop-domains-multi
   - duplicate -> 42710; IF NOT EXISTS -> idempotent CREATE DOMAIN
   - namespace collision with composite type, table, and view -> 42710 (both ways)
   - unknown / empty base type -> 42704 (atomic)
   - underscore array alias as domain base type (_int4 -> integer[])
   - schema scoping: pg_temp shadows public; pg_catalog -> 42501; unknown schema -> 3F000;
     temp public.x -> 42601
   - NOT NULL / custom check-fn enforcement in resolve-domain-type (23502 / 23514)
   - CREATE TYPE with domain fields (jsrec shape with js_int_array_1d, js_int_array_2d)
   - CREATE TABLE with domain[] column
   - DROP DOMAIN RESTRICT -> 2BP01; CASCADE drops dependent domains, composite types,
     and strips dependent table columns while preserving surviving columns/rows
   - DROP TYPE RESTRICT/CASCADE respects domain base-type dependencies
   - Search-path pinning for domain-on-domain and type-on-domain dependencies
   - Multi-drop atomicity
   - Transaction ROLLBACK and SAVEPOINT / ROLLBACK TO SAVEPOINT / COMMIT
3. SQLite dialect parity:
   - exec-create-domain, exec-drop-domain, exec-drop-domains-multi signal
     sql-unsupported-error outside PG mode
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


class TestW34S137DdlDomains(unittest.TestCase):
    def test_char_alias_omitted_and_other_aliases_intact(self) -> None:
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
    ;; _char is PG internal "char"[] (oid 1002), not bpchar[] (oid 1014)
    (assert-true (null (%pg-normalize-underscore-array-type "_char"))
                 "_char alias must be omitted")
    (assert-true (null (%pg-normalize-underscore-array-type "_CHAR"))
                 "_CHAR alias must be omitted")
    (assert-true (null (%pg-normalize-underscore-array-type "pg_catalog._char"))
                 "pg_catalog._char alias must be omitted")
    (assert-sqlstate
     (lambda () (exec-sql db "CREATE TYPE bad_internal_char AS (c _char)"))
     "42704" "_char in CREATE TYPE must error 42704")
    (assert-true (null (find-composite-type db "bad_internal_char"))
                 "bad_internal_char not stored")

    ;; Other 16 aliases still normalize cleanly
    (exec-sql db
              "CREATE TYPE us_arr_16 AS (
                 c_int2 _int2, c_int4 _int4, c_int8 _int8,
                 c_float4 _float4, c_float8 _float8, c_text _text,
                 c_bool _bool, c_numeric _numeric, c_varchar _varchar,
                 c_bytea _bytea, c_date _date, c_timestamp _timestamp,
                 c_timestamptz _timestamptz, c_uuid _uuid,
                 c_json _json, c_jsonb _jsonb
               )")
    (let ((fields (second (resolve-composite-type-fields db "us_arr_16"))))
      (assert-true (= (length fields) 16) "expected 16 fields")
      (assert-true (equal (assoc "c_int4" fields :test #'string=) '("c_int4" . "integer[]"))
                   "c_int4 normalized")
      (assert-true (equal (assoc "c_jsonb" fields :test #'string=) '("c_jsonb" . "jsonb[]"))
                   "c_jsonb normalized"))
    (format t "CHAR_FIX_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("CHAR_FIX_OK", out)

    def test_domain_catalog_lifecycle_deps_and_tx(self) -> None:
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
    ;; 1. Basic create, lookup, resolve
    (let ((r (exec-create-domain db "pos_int" "int")))
      (assert-true (string= (exec-result-tag r) "CREATE DOMAIN") "create tag"))
    (assert-true (not (null (find-domain db "POS_INT"))) "case-insensitive lookup")
    (let ((res (resolve-domain-type db "pos_int")))
      (assert-true (equal res '(:domain "int" nil))
                   (format nil "unexpected resolve: ~S" res)))

    ;; 2. Duplicate -> 42710; IF NOT EXISTS -> idempotent
    (assert-sqlstate
     (lambda () (exec-create-domain db "pos_int" "text"))
     "42710" "duplicate domain")
    (let ((r (exec-create-domain db "pos_int" "text" :if-not-exists t)))
      (assert-true (string= (exec-result-tag r) "CREATE DOMAIN") "ine tag"))
    (assert-true (string= (asql-domain-base-type (find-domain db "pos_int")) "int")
                 "existing domain unchanged on IF NOT EXISTS")

    ;; 3. Unknown & empty base type -> 42704 (atomic)
    (assert-sqlstate
     (lambda () (exec-create-domain db "bad_dom" "no_such_type"))
     "42704" "unknown base type")
    (assert-sqlstate
     (lambda () (exec-create-domain db "empty_dom" "   "))
     "42704" "empty base type")
    (assert-true (null (find-domain db "bad_dom")) "bad_dom not stored")
    (assert-true (null (find-domain db "empty_dom")) "empty_dom not stored")

    ;; 4. Underscore array alias normalized on domain base type
    (exec-create-domain db "i4_dom" "_int4")
    (assert-true (string= (asql-domain-base-type (find-domain db "i4_dom")) "integer[]")
                 "_int4 normalized to integer[]")

    ;; 5. Schema errors and collisions with tables/types
    (assert-sqlstate
     (lambda () (exec-create-domain db "pg_catalog.bad" "int"))
     "42501" "pg_catalog denied")
    (assert-sqlstate
     (lambda () (exec-create-domain db "no_schema.bad" "int"))
     "3F000" "unknown schema")
    (assert-sqlstate
     (lambda () (exec-create-domain db "public.tbad" "int" :temp t))
     "42601" "temp in public")
    (exec-sql db "CREATE TABLE tbl_dom_col (id INT)")
    (assert-sqlstate
     (lambda () (exec-create-domain db "tbl_dom_col" "int"))
     "42710" "domain collides with table")
    (exec-create-type-composite db "comp_collide" '(("a" . "int")))
    (assert-sqlstate
     (lambda () (exec-create-domain db "comp_collide" "int"))
     "42710" "domain collides with composite type")
    (assert-sqlstate
     (lambda () (exec-create-type-composite db "pos_int" '(("a" . "int"))))
     "42710" "composite type collides with domain")

    ;; 6. NOT NULL and custom check-fn in resolve-domain-type
    (exec-create-domain db "nn_pos" "int"
                        :not-null t
                        :check-fn (lambda (v)
                                    (when (and (integerp v) (<= v 0))
                                      (error 'sql-runtime-error :code "23514"
                                             :message "must be positive"))))
    (let* ((res (resolve-domain-type db "nn_pos"))
           (fn (third res)))
      (assert-sqlstate (lambda () (funcall fn +sql-null+)) "23502" "not-null enforced")
      (assert-sqlstate (lambda () (funcall fn -1)) "23514" "check-fn enforced")
      (funcall fn 5))

    ;; 7. pg_temp shadows public
    (exec-create-domain db "pg_temp.pos_int" "bigint")
    (assert-true (string= (asql-domain-base-type (find-domain db "pos_int")) "bigint")
                 "temp domain shadows public")
    (assert-true (string= (asql-domain-base-type (find-domain db "public.pos_int")) "int")
                 "explicit public.pos_int")
    (exec-drop-domain db "pg_temp.pos_int")
    (assert-true (string= (asql-domain-base-type (find-domain db "pos_int")) "int")
                 "public.pos_int remains after dropping temp")

    ;; 8. Full jsrec composite type with domain fields validates cleanly!
    (exec-create-domain db "js_int_array_1d" "int[]")
    (exec-create-domain db "js_int_array_2d" "int[][]")
    (exec-sql db "CREATE TYPE jpop AS (a text, b int, c timestamp)")
    (exec-sql db
              "CREATE TYPE jsrec AS (
                 i int,
                 ia _int4,
                 ia1 int[],
                 ia2 int[][],
                 ia3 int[][][],
                 ia1d js_int_array_1d,
                 ia2d js_int_array_2d,
                 t text,
                 ta text[],
                 c char(10),
                 ca char(10)[],
                 ts timestamp,
                 js json,
                 jsb jsonb,
                 jsa json[],
                 rec jpop,
                 reca jpop[]
               )")
    (assert-true (not (null (find-composite-type db "jsrec"))) "jsrec created with domains")
    (assert-true (equal (asql-type-domain-deps (find-composite-type db "jsrec"))
                        '(("js_int_array_1d" . nil) ("js_int_array_2d" . nil)))
                 "jsrec pins domain deps")

    ;; 9. Domain array column in CREATE TABLE
    (exec-sql db "CREATE TABLE dom_items (id INT, d js_int_array_1d, da js_int_array_1d[])")
    (exec-sql db "INSERT INTO dom_items VALUES (1, NULL, NULL)")

    ;; 10. Transitive deps: domain -> domain -> composite -> table column
    (exec-create-domain db "dom_sub" "js_int_array_1d")
    (assert-sqlstate (lambda () (exec-drop-domain db "js_int_array_1d"))
                     "2BP01" "restrict blocks drop of domain with deps")
    (assert-true (not (null (find-domain db "js_int_array_1d"))) "preserved on restrict")
    (assert-true (not (null (find-domain db "dom_sub"))) "dom_sub preserved on restrict")
    (assert-true (not (null (find-composite-type db "jsrec"))) "jsrec preserved on restrict")

    ;; Multi-drop atomicity
    (exec-create-domain db "solo_d" "int")
    (assert-sqlstate
     (lambda () (exec-drop-domains-multi db '("solo_d" "missing_dom")))
     "42704" "multi-drop missing second")
    (assert-true (not (null (find-domain db "solo_d"))) "solo_d preserved")
    (let ((r (exec-drop-domain db "missing_dom" :if-exists t)))
      (assert-true (string= (exec-result-tag r) "DROP DOMAIN") "if-exists tag"))

    ;; CASCADE drops dom_sub, jsrec, and strips dom_items.d/da, keeping id & rows
    (exec-drop-domain db "js_int_array_1d" :cascade t)
    (assert-true (null (find-domain db "js_int_array_1d")) "dropped")
    (assert-true (null (find-domain db "dom_sub")) "dom_sub cascade dropped")
    (assert-true (null (find-composite-type db "jsrec")) "jsrec cascade dropped")
    (let ((sel (exec-sql db "SELECT * FROM dom_items")))
      (assert-true (equal (exec-result-columns sel) '("id")) "only id column survives")
      (assert-true (equal (exec-result-rows sel) '((1))) "row preserved"))

    ;; 11. Search-path pinning: domain referencing public base not hijacked by temp shadow
    (exec-create-domain db "pub_base_d" "int")
    (exec-create-domain db "pg_temp.tmp_sub_d" "pub_base_d")
    (exec-create-domain db "pg_temp.pub_base_d" "text")
    (exec-drop-domain db "pg_temp.pub_base_d")
    (assert-true (not (null (find-domain db "pg_temp.tmp_sub_d")))
                 "dropping shadowing temp domain must not cascade to public-bound dep")
    (assert-sqlstate (lambda () (exec-drop-domain db "public.pub_base_d"))
                     "2BP01" "public dep still blocks drop")
    (exec-drop-domain db "public.pub_base_d" :cascade t)
    (assert-true (null (find-domain db "pg_temp.tmp_sub_d")) "cascade drops pinned temp dep")

    ;; 12. DROP TYPE respects domain base-type dependency
    (exec-create-type-composite db "pair_for_dom" '(("a" . "int")))
    (exec-create-domain db "dom_over_pair" "pair_for_dom")
    (assert-sqlstate (lambda () (exec-drop-type db "pair_for_dom"))
                     "2BP01" "cannot drop composite type used as domain base")
    (exec-drop-type db "pair_for_dom" :cascade t)
    (assert-true (null (find-domain db "dom_over_pair")) "domain cascade dropped with base type")

    ;; 13. Transaction ROLLBACK & SAVEPOINT
    (exec-sql db "BEGIN")
    (exec-create-domain db "tx_d" "int")
    (assert-true (not (null (find-domain db "tx_d"))) "tx_d visible in tx")
    (exec-sql db "ROLLBACK")
    (assert-true (null (find-domain db "tx_d")) "tx_d rolled back")

    (exec-sql db "BEGIN")
    (exec-create-domain db "sp_d" "int")
    (exec-sql db "SAVEPOINT s1")
    (exec-drop-domain db "sp_d")
    (assert-true (null (find-domain db "sp_d")) "sp_d dropped in sp")
    (exec-sql db "ROLLBACK TO SAVEPOINT s1")
    (assert-true (not (null (find-domain db "sp_d"))) "sp_d restored by rollback to")
    (exec-sql db "COMMIT")
    (assert-true (not (null (find-domain db "sp_d"))) "sp_d persists after commit")

    ;; 14. Astra P1 #1: resolve-domain-type follows pinned base-dep transitively
    ;;     and composes base->derived NOT NULL and CHECK predicates
    (exec-create-domain db "chain_base" "int"
                        :not-null t
                        :check-fn (lambda (v)
                                    (when (and (integerp v) (<= v 0))
                                      (error 'sql-runtime-error :code "23514"
                                             :message "base must be > 0"))))
    (exec-create-domain db "chain_sub" "chain_base"
                        :check-fn (lambda (v)
                                    (when (and (integerp v) (>= v 100))
                                      (error 'sql-runtime-error :code "23514"
                                             :message "sub must be < 100"))))
    ;; Shadow chain_base with a temp domain of different type — must NOT redirect chain_sub
    (exec-create-domain db "pg_temp.chain_base" "text")
    (let* ((res (resolve-domain-type db "chain_sub"))
           (bt (second res))
           (fn (third res)))
      (assert-true (string= bt "int")
                   (format nil "expected ultimate base int, got ~S" bt))
      (assert-sqlstate (lambda () (funcall fn +sql-null+)) "23502" "chain inherits NOT NULL")
      (assert-sqlstate (lambda () (funcall fn -5)) "23514" "chain enforces base check")
      (assert-sqlstate (lambda () (funcall fn 150)) "23514" "chain enforces derived check")
      (funcall fn 42))
    (exec-drop-domain db "pg_temp.chain_base")

    ;; 15. Astra P1 #2: shadowing temp composite blocks unqualified domain lookup & drop (42809)
    (exec-create-domain db "shadow_dom" "int")
    (exec-create-type-composite db "pg_temp.shadow_dom" '(("a" . "int")))
    (assert-true (null (find-domain db "shadow_dom"))
                 "temp composite shadows unqualified find-domain")
    (assert-true (not (null (find-domain db "public.shadow_dom")))
                 "explicit public.shadow_dom still visible")
    (assert-sqlstate (lambda () (exec-drop-domain db "shadow_dom"))
                     "42809" "unqualified DROP DOMAIN shadowed by temp composite -> 42809")
    (assert-sqlstate (lambda () (exec-drop-domain db "shadow_dom" :if-exists t))
                     "42809" "DROP DOMAIN IF EXISTS shadowed by temp composite -> 42809")
    (assert-true (not (null (find-domain db "public.shadow_dom")))
                 "public.shadow_dom preserved")

    (format t "ALL_W34_S137_DOMAIN_TESTS_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("ALL_W34_S137_DOMAIN_TESTS_OK", out)

    def test_sqlite_dialect_rejects_domain_helpers(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:"))
      (c-err nil)
      (d-err nil)
      (m-err nil))
  (handler-case (exec-create-domain db "d" "int")
    (sql-unsupported-error () (setq c-err t)))
  (handler-case (exec-drop-domain db "d")
    (sql-unsupported-error () (setq d-err t)))
  (handler-case (exec-drop-domains-multi db '("d"))
    (sql-unsupported-error () (setq m-err t)))
  (unless (and c-err d-err m-err)
    (error "expected sql-unsupported-error in sqlite dialect"))
  (format t "SQLITE_PARITY_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("SQLITE_PARITY_OK", out)


if __name__ == "__main__":
    unittest.main()
