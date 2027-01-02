#!/usr/bin/env python3
"""Wave 31 S118 tests: DDL dispatch wiring for CREATE TYPE / DROP TYPE.

Covers src/exec/engine-ddl-core.lisp:
1. Standalone safety before S117 merges (fboundp guards):
   - stmt-schema-mutating-p, tx-replayable-p, stmt-declares-temp-p return NIL
     for unrelated objects when S117 AST predicates are absent
2. Exact S117 AST contract dispatch (stubbed in-process in ASQL.SQL):
   - stmt-create-type-p / name / fields / temp / if-not-exists / kind
   - stmt-drop-type-p / names / if-exists / cascade
   - stmt-schema-mutating-p and tx-replayable-p return T for both
   - stmt-declares-temp-p reflects stmt-create-type-temp
   - exec-statement-1 creates composite type (kind :composite and nil),
     honors temp and if-not-exists, rejects unsupported kind (:enum)
   - exec-statement-1 drops single/multiple types, honors if-exists and
     cascade/restrict (2BP01)
3. SQLite dialect parity:
   - exec-statement-1 rejects both CREATE TYPE and DROP TYPE (and non-composite
     kind) with sql-unsupported-error outside PG dialect
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg", prelude: str = "") -> str:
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
        f'{prelude}\n'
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


_STUB_DEFS = r'''
(in-package #:asql.sql)
(unless (fboundp 'stmt-create-type-p)
  (defstruct stmt-create-type
    name fields temp if-not-exists (kind :composite)))
(unless (fboundp 'stmt-drop-type-p)
  (defstruct stmt-drop-type
    names if-exists cascade))
(in-package #:asql.exec)
'''


class TestW31S118TypeDispatch(unittest.TestCase):
    def test_standalone_guards_without_s117(self) -> None:
        expr = r'''
(let ((dummy :not-a-stmt))
  (when (or (stmt-schema-mutating-p dummy)
            (tx-replayable-p dummy)
            (stmt-declares-temp-p dummy))
    (error "expected NIL for non-stmt object"))
  (format t "STANDALONE_GUARDS_OK~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("STANDALONE_GUARDS_OK", out)

    def test_pg_dispatch_create_and_drop_type(self) -> None:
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
         (assert-unsupported (fn msg)
           (let ((got nil))
             (handler-case (funcall fn)
               (sql-unsupported-error () (setq got t)))
             (unless got
               (error "ASSERT-FAIL: ~A (expected sql-unsupported-error)" msg)))))
  (let* ((db (open-db ":memory:"))
         (s-create (asql.sql::make-stmt-create-type
                    :name "pair"
                    :fields '(("a" . "int") ("b" . "text"))
                    :kind :composite))
         (s-create-nil-kind (asql.sql::make-stmt-create-type
                             :name "solo"
                             :fields '(("x" . "int"))
                             :kind nil))
         (s-create-temp (asql.sql::make-stmt-create-type
                         :name "tmp_t"
                         :fields '(("k" . "bigint"))
                         :temp t
                         :kind :composite))
         (s-create-ine (asql.sql::make-stmt-create-type
                        :name "pair"
                        :fields '(("z" . "int"))
                        :if-not-exists t
                        :kind :composite))
         (s-create-enum (asql.sql::make-stmt-create-type
                         :name "mood"
                         :fields '("ok" "sad")
                         :kind :enum))
         (s-outer (asql.sql::make-stmt-create-type
                   :name "outer_pair"
                   :fields '(("p" . "pair"))
                   :kind :composite))
         (s-drop-restrict (asql.sql::make-stmt-drop-type
                           :names '("pair")))
         (s-drop-missing-ie (asql.sql::make-stmt-drop-type
                             :names '("no_such_type")
                             :if-exists t))
         (s-drop-cascade (asql.sql::make-stmt-drop-type
                          :names '("pair")
                          :cascade t))
         (s-drop-multi (asql.sql::make-stmt-drop-type
                        :names '("solo" "tmp_t"))))

    ;; Predicates
    (assert-true (stmt-schema-mutating-p s-create) "create schema-mutating")
    (assert-true (stmt-schema-mutating-p s-drop-restrict) "drop schema-mutating")
    (assert-true (tx-replayable-p s-create) "create tx-replayable")
    (assert-true (tx-replayable-p s-drop-restrict) "drop tx-replayable")
    (assert-true (not (stmt-declares-temp-p s-create)) "non-temp create")
    (assert-true (stmt-declares-temp-p s-create-temp) "temp create")

    ;; Dispatch CREATE TYPE
    (let ((r (exec-statement-1 db s-create nil)))
      (assert-true (string= (exec-result-tag r) "CREATE TYPE") "create tag"))
    (assert-true (equal (resolve-composite-type-fields db "pair")
                        '(:composite (("a" . "int") ("b" . "text"))))
                 "pair resolved")
    (exec-statement-1 db s-create-nil-kind nil)
    (assert-true (not (null (find-composite-type db "solo"))) "nil kind accepted")
    (exec-statement-1 db s-create-temp nil)
    (assert-true (not (null (find-composite-type db "pg_temp.tmp_t"))) "temp created")
    (assert-true (null (find-composite-type db "public.tmp_t")) "temp not in public")
    (let ((r (exec-statement-1 db s-create-ine nil)))
      (assert-true (string= (exec-result-tag r) "CREATE TYPE") "if-not-exists tag"))
    (assert-unsupported (lambda () (exec-statement-1 db s-create-enum nil))
                        "enum kind rejected")

    ;; Dispatch DROP TYPE
    (exec-statement-1 db s-outer nil)
    (assert-sqlstate (lambda () (exec-statement-1 db s-drop-restrict nil))
                     "2BP01" "restrict blocks drop")
    (let ((r (exec-statement-1 db s-drop-missing-ie nil)))
      (assert-true (string= (exec-result-tag r) "DROP TYPE") "if-exists tag"))
    (exec-statement-1 db s-drop-cascade nil)
    (assert-true (null (find-composite-type db "pair")) "pair dropped")
    (assert-true (null (find-composite-type db "outer_pair")) "outer_pair cascaded")
    (exec-statement-1 db s-drop-multi nil)
    (assert-true (null (find-composite-type db "solo")) "solo dropped")
    (assert-true (null (find-composite-type db "pg_temp.tmp_t")) "tmp_t dropped")

    (format t "PG_DISPATCH_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg", prelude=_STUB_DEFS)
        self.assertIn("PG_DISPATCH_OK", out)

    def test_sqlite_dialect_rejects_dispatched_type_stmts(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:"))
      (s-create (asql.sql::make-stmt-create-type
                 :name "p" :fields '(("a" . "int")) :kind :composite))
      (s-enum (asql.sql::make-stmt-create-type
               :name "m" :fields '("a") :kind :enum))
      (s-drop (asql.sql::make-stmt-drop-type :names '("p")))
      (c1 nil) (c2 nil) (d1 nil))
  (handler-case (exec-statement-1 db s-create nil)
    (sql-unsupported-error () (setq c1 t)))
  (handler-case (exec-statement-1 db s-enum nil)
    (sql-unsupported-error () (setq c2 t)))
  (handler-case (exec-statement-1 db s-drop nil)
    (sql-unsupported-error () (setq d1 t)))
  (unless (and c1 c2 d1)
    (error "expected sql-unsupported-error in sqlite dialect"))
  (format t "SQLITE_DISPATCH_PARITY_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite", prelude=_STUB_DEFS)
        self.assertIn("SQLITE_DISPATCH_PARITY_OK", out)


if __name__ == "__main__":
    unittest.main()
