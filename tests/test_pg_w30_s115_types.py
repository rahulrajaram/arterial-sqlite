#!/usr/bin/env python3
"""Wave 30 S115 tests: PostgreSQL composite type catalog & DDL executor helpers.

Covers src/exec/ddl.lisp and src/exec/engine-ddl-core.lisp:
1. CREATE TYPE [TEMP] [IF NOT EXISTS] name AS (col type, ...):
   - basic creation, find-composite-type, resolve-composite-type-fields
   - duplicate type -> 42710; IF NOT EXISTS -> idempotent CREATE TYPE
   - collision with existing table/view in same schema -> 42710
   - duplicate field -> 42701 (atomic; type not created)
   - self-referencing composite type -> 42P16 (atomic; type not created)
   - empty composite type AS () allowed
   - schema scoping: pg_temp./temp. shadows public./main.; pg_catalog. -> 42501;
     unknown schema -> 3F000; TEMP public.x -> 42601
2. Array element type integration:
   - %pg-valid-array-elem-type-p accepts registered composite types
   - CREATE TABLE with composite[] column succeeds after type creation
3. DROP TYPE [IF EXISTS] name1, name2, ... [CASCADE | RESTRICT]:
   - missing type -> 42704; IF EXISTS -> no-op
   - RESTRICT blocks when dependent composite type or table column exists (2BP01)
   - CASCADE drops transitive dependent composite types and strips dependent table
     columns while preserving surviving columns and rows
   - multi-drop is atomic (all-or-nothing when a later name does not exist)
   - schema-scoped drop of pg_temp.x preserves public.x
4. Transaction rollback & savepoint atomicity:
   - BEGIN; create type; ROLLBACK -> type absent
   - BEGIN; create type; SAVEPOINT s1; drop type; ROLLBACK TO s1; COMMIT -> restored
5. SQLite dialect parity:
   - CREATE/DROP composite type helpers signal sql-unsupported-error outside PG mode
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


class TestW30S115CompositeTypes(unittest.TestCase):
    def test_create_drop_scoping_deps_and_tx(self) -> None:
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
    (let ((r (exec-create-type-composite db "pair" '(("a" . "int") ("b" . "text")))))
      (assert-true (string= (exec-result-tag r) "CREATE TYPE") "create tag"))
    (let ((resolved (resolve-composite-type-fields db "PAIR")))
      (assert-true (equal resolved '(:composite (("a" . "int") ("b" . "text"))))
                   (format nil "resolved mismatch: ~S" resolved)))

    ;; 2. Duplicate -> 42710; IF NOT EXISTS -> ok
    (assert-sqlstate
     (lambda () (exec-create-type-composite db "pair" '(("x" . "int"))))
     "42710" "duplicate type")
    (let ((r (exec-create-type-composite db "pair" '(("x" . "int")) :if-not-exists t)))
      (assert-true (string= (exec-result-tag r) "CREATE TYPE") "ine tag"))

    ;; 3. Empty composite type allowed
    (exec-create-type-composite db "empty_t" nil)
    (assert-true (equal (resolve-composite-type-fields db "empty_t") '(:composite nil))
                 "empty composite")

    ;; 4. Duplicate field -> 42701 (atomic)
    (assert-sqlstate
     (lambda () (exec-create-type-composite db "bad_dup" '(("a" . "int") ("A" . "text"))))
     "42701" "duplicate field")
    (assert-true (null (find-composite-type db "bad_dup")) "bad_dup not stored")

    ;; 5. Self-reference -> 42P16 (atomic)
    (assert-sqlstate
     (lambda () (exec-create-type-composite db "self_t" '(("me" . "self_t"))))
     "42P16" "self ref")
    (assert-true (null (find-composite-type db "self_t")) "self_t not stored")

    ;; 6. Schema errors and collision with table
    (assert-sqlstate
     (lambda () (exec-create-type-composite db "pg_catalog.foo" '(("a" . "int"))))
     "42501" "pg_catalog denied")
    (assert-sqlstate
     (lambda () (exec-create-type-composite db "no_such_schema.foo" '(("a" . "int"))))
     "3F000" "unknown schema")
    (assert-sqlstate
     (lambda () (exec-create-type-composite db "public.tmpbad" '(("a" . "int")) :temp t))
     "42601" "temp in public")
    (exec-sql db "CREATE TABLE tbl_collide (id INT)")
    (assert-sqlstate
     (lambda () (exec-create-type-composite db "tbl_collide" '(("a" . "int"))))
     "42710" "collide with table")

    ;; 7. pg_temp shadows public
    (exec-create-type-composite db "pg_temp.pair" '(("t" . "bigint")))
    (assert-true (equal (resolve-composite-type-fields db "pair")
                        '(:composite (("t" . "bigint"))))
                 "temp shadows public")
    (assert-true (equal (resolve-composite-type-fields db "public.pair")
                        '(:composite (("a" . "int") ("b" . "text"))))
                 "explicit public.pair")
    (exec-drop-type db "pg_temp.pair")
    (assert-true (equal (resolve-composite-type-fields db "pair")
                        '(:composite (("a" . "int") ("b" . "text"))))
                 "public.pair remains after dropping pg_temp.pair")

    ;; 8. Array element validation & CREATE TABLE using composite[]
    (assert-true (%pg-valid-array-elem-type-p db "pair") "pair valid array elem")
    (assert-true (%pg-valid-array-elem-type-p db "public.pair") "public.pair valid array elem")
    (exec-sql db "CREATE TABLE items (id INT, vals pair[])")
    (exec-sql db "INSERT INTO items VALUES (1, NULL)")

    ;; 9. Transitive dependencies: RESTRICT -> 2BP01 (atomic), CASCADE drops deps & cols
    (exec-create-type-composite db "outer_pair" '(("p" . "pair") ("n" . "int")))
    (assert-sqlstate
     (lambda () (exec-drop-type db "pair"))
     "2BP01" "restrict blocks drop")
    (assert-true (not (null (find-composite-type db "pair"))) "pair preserved")
    (assert-true (not (null (find-composite-type db "outer_pair"))) "outer_pair preserved")

    ;; Multi-drop atomicity: missing second target rolls back whole drop
    (exec-create-type-composite db "solo_a" '(("x" . "int")))
    (assert-sqlstate
     (lambda () (exec-drop-types-multi db '("solo_a" "missing_type")))
     "42704" "multi-drop missing second")
    (assert-true (not (null (find-composite-type db "solo_a"))) "solo_a preserved on multi error")

    ;; IF EXISTS on missing
    (let ((r (exec-drop-type db "missing_type" :if-exists t)))
      (assert-true (string= (exec-result-tag r) "DROP TYPE") "if-exists tag"))

    ;; CASCADE drops outer_pair and strips items.vals, keeping items.id & rows
    (exec-drop-type db "pair" :cascade t)
    (assert-true (null (find-composite-type db "pair")) "pair dropped")
    (assert-true (null (find-composite-type db "outer_pair")) "outer_pair cascade dropped")
    (let ((sel (exec-sql db "SELECT * FROM items")))
      (assert-true (equal (exec-result-columns sel) '("id"))
                   (format nil "expected (id) got ~S" (exec-result-columns sel)))
      (assert-true (equal (exec-result-rows sel) '((1)))
                   (format nil "expected ((1)) got ~S" (exec-result-rows sel))))

    ;; 10. Audit P1 #3: unqualified dep resolved at CREATE TYPE time
    (exec-create-type-composite db "public_base" '(("v" . "int")))
    (exec-create-type-composite db "pg_temp.tmp_uses_pub" '(("b" . "public_base")))
    ;; Later creating pg_temp.public_base must NOT hijack tmp_uses_pub's dependency
    (exec-create-type-composite db "pg_temp.public_base" '(("v" . "text")))
    (exec-drop-type db "pg_temp.public_base")
    (assert-true (not (null (find-composite-type db "pg_temp.tmp_uses_pub")))
                 "dropping shadowing temp type must not cascade to public-bound dep")
    (assert-sqlstate
     (lambda () (exec-drop-type db "public.public_base"))
     "2BP01" "public dep still blocks dropping public.public_base")
    (exec-drop-type db "public.public_base" :cascade t)
    (assert-true (null (find-composite-type db "pg_temp.tmp_uses_pub"))
                 "cascade drop public.public_base drops temp dep")

    ;; 11. Audit P1 #4: unknown scalar field type -> 42704 (atomic)
    (assert-sqlstate
     (lambda () (exec-create-type-composite db "bad_field_ty" '(("x" . "no_such_type"))))
     "42704" "unknown scalar field type")
    (assert-true (null (find-composite-type db "bad_field_ty"))
                 "bad_field_ty not stored")

    ;; 11b. Audit R2 P1 #1: search path resolved before self-ref check
    (exec-create-type-composite db "pg_temp.shadow_self" '(("k" . "int")))
    (exec-create-type-composite db "public.shadow_self" '(("x" . "shadow_self")))
    (assert-true (equal (asql-type-deps (find-composite-type db "public.shadow_self"))
                        '(("shadow_self" . t)))
                 "public.shadow_self resolved unqualified field to pg_temp.shadow_self")
    (exec-drop-type db "pg_temp.shadow_self" :cascade t)
    (assert-true (null (find-composite-type db "public.shadow_self"))
                 "cascade drop pg_temp.shadow_self drops public.shadow_self")

    ;; 12. Transaction ROLLBACK & SAVEPOINT
    (exec-sql db "BEGIN")
    (exec-create-type-composite db "tx_t" '(("k" . "int")))
    (assert-true (not (null (find-composite-type db "tx_t"))) "tx_t visible in tx")
    (exec-sql db "ROLLBACK")
    (assert-true (null (find-composite-type db "tx_t")) "tx_t rolled back")

    (exec-sql db "BEGIN")
    (exec-create-type-composite db "sp_t" '(("k" . "int")))
    (exec-sql db "SAVEPOINT s1")
    (exec-drop-type db "sp_t")
    (assert-true (null (find-composite-type db "sp_t")) "sp_t dropped in sp")
    (exec-sql db "ROLLBACK TO SAVEPOINT s1")
    (assert-true (not (null (find-composite-type db "sp_t"))) "sp_t restored by rollback to")
    (exec-sql db "COMMIT")
    (assert-true (not (null (find-composite-type db "sp_t"))) "sp_t persists after commit")

    (format t "ALL_PG_TYPE_TESTS_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("ALL_PG_TYPE_TESTS_OK", out)

    def test_sqlite_dialect_rejects_composite_type_helpers(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:"))
      (create-err nil)
      (drop-err nil))
  (handler-case (exec-create-type-composite db "p" '(("a" . "int")))
    (sql-unsupported-error () (setq create-err t)))
  (handler-case (exec-drop-type db "p")
    (sql-unsupported-error () (setq drop-err t)))
  (unless (and create-err drop-err)
    (error "expected sql-unsupported-error in sqlite dialect"))
  (format t "SQLITE_PARITY_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("SQLITE_PARITY_OK", out)


if __name__ == "__main__":
    unittest.main()
