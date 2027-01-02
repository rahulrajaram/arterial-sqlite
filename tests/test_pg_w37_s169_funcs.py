#!/usr/bin/env python3
"""Wave 37 S169 tests: PostgreSQL user-defined function catalog helpers.

Covers src/exec/ddl.lisp:
1. asql-func-def struct fields & catalog registration
   - schema scoping, pg_temp shadowing, validation SQLSTATEs (42501/3F000/42601)
2. Canonical type normalization & overload handling
   - int/int4/integer, varchar/character varying, pg_catalog prefix, whitespace, arrays
   - duplicate signature -> 42723
   - overload matching by arg-count and exact arg-types list
3. CREATE OR REPLACE semantics
   - replaces body/language/volatility/strict-p
   - rejects return-type change with 42P13
4. DROP FUNCTION semantics
   - exact signature, unique unqualified, ambiguous -> 42725
   - missing -> 42883 unless IF EXISTS
   - unknown schema -> 3F000 unless IF EXISTS; pg_catalog -> 42883 unless IF EXISTS
5. Snapshot/restore backwards compatibility (dotted pair, 2/4/6/8-element lists)
6. Transaction ROLLBACK and SAVEPOINT / ROLLBACK TO SAVEPOINT / COMMIT atomicity
7. SQLite dialect parity (sql-unsupported-error on mutating helpers)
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


class TestW37S169FunctionCatalog(unittest.TestCase):
    def test_create_overload_replace_and_drop(self) -> None:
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
    ;; 1. Validation SQLSTATEs
    (assert-sqlstate
     (lambda () (exec-create-function db "pg_catalog.f" '("int") "int"))
     "42501" "pg_catalog denied")
    (assert-sqlstate
     (lambda () (exec-create-function db "bogus_schema.f" '("int") "int"))
     "3F000" "unknown schema denied")
    (assert-sqlstate
     (lambda () (exec-create-function db "public.f" '("int") "int" :temp-p t))
     "42601" "temp in public denied")
    (assert-sqlstate
     (lambda () (exec-create-function db "  " '("int") "int"))
     "42601" "empty name denied")
    (assert-sqlstate
     (lambda () (exec-create-function db "f" "int" "int"))
     "42601" "non-list arg-types denied")
    (assert-sqlstate
     (lambda () (exec-create-function db "f" '("int") "int" :volatility :bogus))
     "42601" "bad volatility denied")
    (assert-sqlstate
     (lambda () (exec-create-function db "f" '("int") "int" :language ""))
     "42601" "empty language denied")
    (assert-sqlstate
     (lambda () (exec-create-function db "f" '("int") "int" :body 123))
     "42601" "non-string body denied")
    (assert-sqlstate
     (lambda () (exec-create-function db "f" '("int") ""))
     "42601" "empty return type denied")

    ;; 2. Create and inspect struct defaults/fields
    (let ((res (exec-create-function db "ADD_ONE" '("INT") "INT4"
                                     :body "SELECT $1 + 1"
                                     :volatility :immutable
                                     :strict-p t)))
      (assert-true (string= (exec-result-tag res) "CREATE FUNCTION") "tag"))
    (let ((fn (find-function-def db "add_one" 1)))
      (assert-true (asql-func-def-p fn) "struct returned")
      (assert-true (string= (asql-func-def-name fn) "add_one") "lowercased name")
      (assert-true (string= (asql-func-def-schema fn) "public") "public schema")
      (assert-true (equal (asql-func-def-arg-types fn) '("integer")) "normalized arg")
      (assert-true (string= (asql-func-def-return-type fn) "integer") "normalized ret")
      (assert-true (string= (asql-func-def-language fn) "sql") "default language sql")
      (assert-true (string= (asql-func-def-body fn) "SELECT $1 + 1") "body")
      (assert-true (eq (asql-func-def-volatility fn) :immutable) "volatility")
      (assert-true (asql-func-def-strict-p fn) "strict-p")
      (assert-true (not (asql-func-def-or-replace-p fn)) "or-replace-p false")
      (assert-true (not (asql-func-def-temp-p fn)) "temp-p false"))

    ;; 3. Duplicate signature via alias normalization -> 42723
    (assert-sqlstate
     (lambda () (exec-create-function db "add_one" '("pg_catalog.integer") "integer"
                                      :body "SELECT $1 + 2"))
     "42723" "duplicate signature rejected")

    ;; 4. Overloading by arg-count and arg-types
    (exec-create-function db "add_one" '() "int" :body "SELECT 1")
    (exec-create-function db "add_one" '("int" "int") "int" :body "SELECT $1 + $2")
    (exec-create-function db "add_one" '("varchar") "text" :body "SELECT $1 || '1'")
    (assert-true (string= (asql-func-def-body (find-function-def db "add_one" 0))
                          "SELECT 1")
                 "0-arg overload by count")
    (assert-true (string= (asql-func-def-body (find-function-def db "add_one" nil))
                          "SELECT 1")
                 "0-arg overload by nil list")
    (assert-true (string= (asql-func-def-body (find-function-def db "add_one" 2))
                          "SELECT $1 + $2")
                 "2-arg overload by count")
    (assert-true (string= (asql-func-def-body (find-function-def db "add_one" '("character varying")))
                          "SELECT $1 || '1'")
                 "normalized varchar overload lookup")
    (assert-true (not (null (find-function-def db "add_one")))
                 "unconstrained lookup returns first overload")
    (assert-true (null (find-function-def db "add_one" 5))
                 "missing arg-count returns nil")

    ;; 5. CREATE OR REPLACE: allowed when return type matches, 42P13 when it differs
    (assert-sqlstate
     (lambda () (exec-create-function db "add_one" '("integer") "text"
                                      :or-replace-p t :body "SELECT 'bad'"))
     "42P13" "return-type change rejected on OR REPLACE")
    (let ((old-fn (find-function-def db "add_one" '("int"))))
      (exec-create-function db "add_one" '("int4") "integer"
                            :or-replace-p t :body "SELECT $1 + 10" :volatility :stable)
      (let ((new-fn (find-function-def db "add_one" '("int"))))
        (assert-true (not (eq old-fn new-fn)) "fresh struct allocated on replace")
        (assert-true (string= (asql-func-def-body old-fn) "SELECT $1 + 1")
                     "old struct unmutated")
        (assert-true (string= (asql-func-def-body new-fn) "SELECT $1 + 10")
                     "new body stored")
        (assert-true (eq (asql-func-def-volatility new-fn) :stable)
                     "new volatility stored")
        (assert-true (asql-func-def-or-replace-p new-fn) "or-replace-p true")))

    ;; 6. DROP FUNCTION semantics
    (assert-sqlstate
     (lambda () (exec-drop-function db "add_one"))
     "42725" "ambiguous unqualified drop")
    (assert-sqlstate
     (lambda () (exec-drop-function db "missing_fn"))
     "42883" "missing drop without IF EXISTS")
    (assert-true (string= (exec-result-tag
                           (exec-drop-function db "missing_fn" :if-exists t))
                          "DROP FUNCTION")
                 "missing drop with IF EXISTS")
    (assert-sqlstate
     (lambda () (exec-drop-function db "unknown_s.missing_fn"))
     "3F000" "drop unknown schema")
    (exec-drop-function db "unknown_s.missing_fn" :if-exists t)
    (assert-sqlstate
     (lambda () (exec-drop-function db "pg_catalog.now"))
     "42883" "drop pg_catalog without IF EXISTS")
    (exec-drop-function db "pg_catalog.now" :if-exists t)

    ;; Drop specific overload leaves others intact
    (exec-drop-function db "add_one" :arg-types '("varchar"))
    (assert-true (null (find-function-def db "add_one" '("varchar"))) "varchar dropped")
    (assert-true (not (null (find-function-def db "add_one" '("int")))) "int survives")

    ;; Drop unique function without arg-types
    (exec-create-function db "solo" '("int[]") "int[]" :body "SELECT $1")
    (exec-drop-function db "solo")
    (assert-true (null (find-function-def db "solo")) "solo dropped")

    ;; 7. pg_temp shadows public
    (exec-create-function db "pg_temp.add_one" '("int") "int" :body "SELECT $1 + 100")
    (assert-true (string= (asql-func-def-body (find-function-def db "add_one" '("int")))
                          "SELECT $1 + 100")
                 "temp shadows public")
    (assert-true (string= (asql-func-def-body (find-function-def db "public.add_one" '("int")))
                          "SELECT $1 + 10")
                 "explicit public still visible")
    (assert-true (asql-func-def-temp-p (find-function-def db "pg_temp.add_one" '("int")))
                 "temp-p flag set")
    (exec-drop-function db "add_one" :arg-types '("int"))
    (assert-true (string= (asql-func-def-body (find-function-def db "add_one" '("int")))
                          "SELECT $1 + 10")
                 "dropping unqualified removes temp shadow first")

    ;; 8. Astra P1: unqualified DROP without arg-types rejects cross-schema ambiguity (42725)
    (exec-create-function db "ambig_fn" '("text") "text" :body "SELECT $1")
    (exec-create-function db "pg_temp.ambig_fn" '("int") "int" :body "SELECT $1")
    (assert-sqlstate
     (lambda () (exec-drop-function db "ambig_fn"))
     "42725" "cross-schema unqualified DROP without arg-types")
    (assert-sqlstate
     (lambda () (exec-drop-function db "ambig_fn" :if-exists t))
     "42725" "cross-schema unqualified DROP IF EXISTS without arg-types")
    ;; Exact signature still prefers pg_temp over public
    (exec-create-function db "pg_temp.ambig_fn" '("text") "text" :body "SELECT 'tmp'")
    (exec-drop-function db "ambig_fn" :arg-types '("text"))
    (assert-true (string= (asql-func-def-body (find-function-def db "ambig_fn" '("text")))
                          "SELECT $1")
                 "exact sig DROP removed pg_temp copy, public survives")

    ;; 9. Astra P2: time / time without time zone / timetz / timestamp aliases
    (exec-create-function db "t_fn" '("time") "time without time zone" :body "SELECT $1")
    (assert-sqlstate
     (lambda () (exec-create-function db "t_fn" '("time without time zone") "time"))
     "42723" "time vs time without time zone duplicate")
    (exec-create-function db "t_fn" '("time without time zone") "time"
                          :or-replace-p t :body "SELECT $1")
    (exec-drop-function db "t_fn" :arg-types '("time without time zone"))
    (assert-true (null (find-function-def db "t_fn" '("time"))) "time alias dropped")

    (exec-create-function db "tz_fn" '("timetz") "time with time zone" :body "SELECT $1")
    (assert-sqlstate
     (lambda () (exec-create-function db "tz_fn" '("time with time zone") "timetz"))
     "42723" "timetz vs time with time zone duplicate")
    (exec-create-function db "tz_fn" '("time with time zone") "timetz"
                          :or-replace-p t :body "SELECT $1")
    (exec-drop-function db "tz_fn" :arg-types '("time with time zone"))
    (assert-true (null (find-function-def db "tz_fn" '("timetz"))) "timetz alias dropped")

    (format t "ALL_FUNC_CATALOG_TESTS_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("ALL_FUNC_CATALOG_TESTS_OK", out)

    def test_tx_savepoint_and_snapshot_compat(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (exec-sql (db sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
  (let ((db (open-db ":memory:")))
    ;; 1. ROLLBACK undoes CREATE FUNCTION
    (exec-sql db "BEGIN")
    (exec-create-function db "txf" '("int") "int" :body "SELECT $1")
    (assert-true (not (null (find-function-def db "txf" 1))) "visible in tx")
    (exec-sql db "ROLLBACK")
    (assert-true (null (find-function-def db "txf" 1)) "rolled back")

    ;; 2. SAVEPOINT / ROLLBACK TO SAVEPOINT / COMMIT for CREATE, REPLACE, DROP
    (exec-sql db "BEGIN")
    (exec-create-function db "txf" '("int") "int" :body "SELECT 1")
    (exec-sql db "SAVEPOINT s1")
    (exec-create-function db "txf" '("int") "int" :or-replace-p t :body "SELECT 2")
    (exec-create-function db "txf_temp" '() "int" :temp-p t :body "SELECT 99")
    (assert-true (string= (asql-func-def-body (find-function-def db "txf" 1)) "SELECT 2")
                 "replaced inside savepoint")
    (exec-sql db "ROLLBACK TO SAVEPOINT s1")
    (assert-true (string= (asql-func-def-body (find-function-def db "txf" 1)) "SELECT 1")
                 "restored original body on rollback to savepoint")
    (assert-true (null (find-function-def db "txf_temp" 0))
                 "temp function rolled back by savepoint")
    (exec-sql db "SAVEPOINT s2")
    (exec-drop-function db "txf" :arg-types '("int"))
    (assert-true (null (find-function-def db "txf" 1)) "dropped inside s2")
    (exec-sql db "ROLLBACK TO SAVEPOINT s2")
    (assert-true (not (null (find-function-def db "txf" 1))) "restored after drop rollback")
    (exec-sql db "COMMIT")
    (assert-true (string= (asql-func-def-body (find-function-def db "txf" 1)) "SELECT 1")
                 "persists after commit")

    ;; 3. Snapshot restore backwards compatibility (dotted pair, 2/4/6/8-element lists)
    (let ((snap8 (%type-catalog-snapshot db)))
      (assert-true (= (length snap8) 8) "8-element snapshot")
      ;; Restore legacy dotted pair -> clears functions safely
      (%type-catalog-restore db (cons nil nil))
      (assert-true (null (find-function-def db "txf" 1)) "dotted pair clears funcs")
      ;; Restore 2-element list
      (%type-catalog-restore db (list nil nil))
      (assert-true (null (find-function-def db "txf" 1)) "2-elem list safe")
      ;; Restore 4-element list
      (%type-catalog-restore db (list nil nil nil nil))
      (assert-true (null (find-function-def db "txf" 1)) "4-elem list safe")
      ;; Restore 6-element list
      (%type-catalog-restore db (list nil nil nil nil nil nil))
      (assert-true (null (find-function-def db "txf" 1)) "6-elem list safe")
      ;; Restore 8-element snapshot -> brings txf back
      (%type-catalog-restore db snap8)
      (assert-true (string= (asql-func-def-body (find-function-def db "txf" 1)) "SELECT 1")
                   "8-elem snapshot restores funcs"))

    (format t "ALL_FUNC_TX_COMPAT_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("ALL_FUNC_TX_COMPAT_OK", out)

    def test_sqlite_dialect_rejects_function_helpers(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:"))
      (c-err nil)
      (d-err nil))
  (handler-case (exec-create-function db "f" '("int") "int" :body "SELECT $1")
    (sql-unsupported-error () (setq c-err t)))
  (handler-case (exec-drop-function db "f" :arg-types '("int"))
    (sql-unsupported-error () (setq d-err t)))
  (unless (and c-err d-err (null (find-function-def db "f")))
    (error "expected sql-unsupported-error in sqlite dialect"))
  (format t "FUNC_SQLITE_PARITY_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("FUNC_SQLITE_PARITY_OK", out)


if __name__ == "__main__":
    unittest.main()
