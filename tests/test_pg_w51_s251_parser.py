#!/usr/bin/env python3
"""Wave 51 S251 tests:
1. ALTER TABLE ... ALTER CONSTRAINT <name> [NOT] DEFERRABLE [INITIALLY DEFERRED | INITIALLY IMMEDIATE]
   emits (:alter-constraint table name deferrable-p init-deferred-p).
2. ALTER TABLE ... ALTER [COLUMN] <col> { SET DEFAULT <expr> | DROP DEFAULT | [SET DATA] TYPE <type> [USING <expr>] }
   emits:
   - (:set-default table col-name expr expr-text)
   - (:drop-default table col-name)
   - (:alter-type table col-name new-type-str using-expr)
   Standalone for single-action, wrapped in (:alter-multi . actions) for multi-action.
3. Feature flag *pg-enable-next-ast* nil preserves legacy 0A000.
4. SQLite dialect rejects all new ALTER TABLE ... ALTER forms with 42601 (sql-syntax-error).
5. Confirms constraints.sql:309 (UNIQUE NULLS NOT DISTINCT) raises 0A000.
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


class TestW51S251AlterParser(unittest.TestCase):
    def test_alter_constraint_pg(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err (sql expected-kind msg)
           (let ((kind nil))
             (handler-case (parse-sql sql)
               (sql-syntax-error () (setq kind :syntax))
               (sql-unsupported-error () (setq kind :unsupported))
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (assert-equal kind expected-kind msg))))
  ;; Standalone ALTER CONSTRAINT deferrability combinations
  (assert-equal (parse-sql "ALTER TABLE ref ALTER CONSTRAINT ref_f1_f2_fkey DEFERRABLE")
                '(:alter-constraint "ref" "ref_f1_f2_fkey" t nil)
                "deferrable")
  (assert-equal (parse-sql "ALTER TABLE ref ALTER CONSTRAINT ref_f1_f2_fkey DEFERRABLE INITIALLY DEFERRED")
                '(:alter-constraint "ref" "ref_f1_f2_fkey" t t)
                "deferrable initially deferred")
  (assert-equal (parse-sql "ALTER TABLE ref22 ALTER CONSTRAINT ref_f1_f2_fkey DEFERRABLE INITIALLY IMMEDIATE")
                '(:alter-constraint "ref22" "ref_f1_f2_fkey" t nil)
                "deferrable initially immediate")
  (assert-equal (parse-sql "ALTER TABLE fktable ALTER CONSTRAINT fktable_fk_fkey NOT DEFERRABLE")
                '(:alter-constraint "fktable" "fktable_fk_fkey" nil nil)
                "not deferrable")
  (assert-equal (parse-sql "ALTER TABLE fktable ALTER CONSTRAINT fktable_fk_fkey NOT DEFERRABLE INITIALLY IMMEDIATE")
                '(:alter-constraint "fktable" "fktable_fk_fkey" nil nil)
                "not deferrable initially immediate")
  (assert-equal (parse-sql "ALTER TABLE fktable ALTER CONSTRAINT fktable_fk_fkey INITIALLY IMMEDIATE")
                '(:alter-constraint "fktable" "fktable_fk_fkey" nil nil)
                "initially immediate")
  (assert-equal (parse-sql "ALTER TABLE t ALTER CONSTRAINT \"MyCon\" DEFERRABLE INITIALLY DEFERRED")
                '(:alter-constraint "t" "mycon" t t)
                "quoted constraint name (canonicalized)")
  ;; Invalid / unsupported options
  (assert-err "ALTER TABLE fktable ALTER CONSTRAINT fktable_fk_fkey NOT DEFERRABLE INITIALLY DEFERRED"
              :syntax "not deferrable initially deferred -> 42601")
  (assert-err "ALTER TABLE fktable ALTER CONSTRAINT fktable_fk_fkey INITIALLY DEFERRED"
              :syntax "initially deferred alone -> 42601")
  (assert-err "ALTER TABLE t ALTER CONSTRAINT c1"
              :syntax "missing option -> 42601")
  (assert-err "ALTER TABLE fktable ALTER CONSTRAINT fktable_fk_fkey NO INHERIT"
              :unsupported "no inherit -> 0A000")
  (assert-err "ALTER TABLE fktable ALTER CONSTRAINT fktable_fk_fkey NOT VALID"
              :unsupported "not valid -> 0A000")
  ;; Flag off preserves legacy 0A000
  (let ((*pg-enable-next-ast* nil))
    (assert-err "ALTER TABLE ref ALTER CONSTRAINT ref_f1_f2_fkey DEFERRABLE"
                :unsupported "flag off alter constraint -> 0A000"))
  (format t "PASS-ALTER-CONSTRAINT-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-ALTER-CONSTRAINT-PG", out)

    def test_alter_column_default_and_type_pg(self) -> None:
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
  ;; SET DEFAULT
  (let ((st (parse-sql "ALTER TABLE defc ALTER COLUMN f1 SET DEFAULT 1")))
    (assert-equal (first st) :set-default "set-default tag")
    (assert-equal (second st) "defc" "set-default table")
    (assert-equal (third st) "f1" "set-default col")
    (assert-equal (lit-expr-value (fourth st)) 1 "set-default expr")
    (assert-equal (fifth st) "1" "set-default text"))
  (let ((st (parse-sql "ALTER TABLE defc ALTER f1 SET DEFAULT 'abc'")))
    (assert-equal (first st) :set-default "set-default no COLUMN tag")
    (assert-equal (third st) "f1" "set-default no COLUMN col")
    (assert-equal (lit-expr-value (fourth st)) "abc" "set-default string val")
    (assert-equal (fifth st) "'abc'" "set-default string text"))
  (let ((st (parse-sql "ALTER TABLE t ALTER COLUMN a SET DEFAULT -1")))
    (assert-equal (fifth st) "-1" "set-default negative text"))
  (let ((st (parse-sql "ALTER TABLE t ALTER COLUMN a SET DEFAULT nextval('s')")))
    (assert-equal (first st) :set-default "set-default func tag")
    (assert-true (func-expr-p (fourth st)) "set-default func expr")
    (assert-equal (fifth st) "nextval('s')" "set-default func text"))
  ;; Quoted column named "constraint" must not hit ALTER CONSTRAINT branch
  (let ((st (parse-sql "ALTER TABLE t ALTER \"constraint\" SET DEFAULT 42")))
    (assert-equal (first st) :set-default "quoted constraint col tag")
    (assert-equal (third st) "constraint" "quoted constraint col name")
    (assert-equal (fifth st) "42" "quoted constraint col default text"))
  ;; DROP DEFAULT
  (assert-equal (parse-sql "ALTER TABLE t ALTER COLUMN a DROP DEFAULT")
                '(:drop-default "t" "a")
                "drop default with COLUMN")
  (assert-equal (parse-sql "ALTER TABLE t ALTER a DROP DEFAULT")
                '(:drop-default "t" "a")
                "drop default without COLUMN")
  ;; [SET DATA] TYPE [USING expr]
  (assert-equal (parse-sql "ALTER TABLE PKTABLE ALTER COLUMN ptest1 TYPE bigint")
                '(:alter-type "pktable" "ptest1" "bigint" nil)
                "alter type bigint")
  (assert-equal (parse-sql "ALTER TABLE t ALTER a TYPE varchar(20)")
                '(:alter-type "t" "a" "varchar(20)" nil)
                "alter type no COLUMN varchar(20)")
  (assert-equal (parse-sql "ALTER TABLE t ALTER COLUMN a SET DATA TYPE numeric(10, 2)")
                '(:alter-type "t" "a" "numeric(10, 2)" nil)
                "alter set data type numeric(10, 2)")
  (let ((st (parse-sql "ALTER TABLE t ALTER COLUMN a SET DATA TYPE double precision USING a::double precision")))
    (assert-equal (first st) :alter-type "alter-type using tag")
    (assert-equal (second st) "t" "alter-type using table")
    (assert-equal (third st) "a" "alter-type using col")
    (assert-equal (fourth st) "double precision" "alter-type using type")
    (assert-true (not (null (fifth st))) "alter-type using expr present"))
  (let ((st (parse-sql "ALTER TABLE t ALTER COLUMN a TYPE integer USING a + 1")))
    (assert-equal (first st) :alter-type "alter-type binop tag")
    (assert-equal (fourth st) "integer" "alter-type binop type")
    (assert-true (binary-expr-p (fifth st)) "alter-type binary expr"))
  ;; Missing operands are syntax errors
  (assert-err "ALTER TABLE t ALTER COLUMN a SET DEFAULT" :syntax "set default missing expr")
  (assert-err "ALTER TABLE t ALTER COLUMN a TYPE" :syntax "type missing name")
  (assert-err "ALTER TABLE t ALTER COLUMN a TYPE bigint USING" :syntax "using missing expr")
  ;; Multi-action ALTER TABLE mixing all new and existing actions
  (let ((st (parse-sql "ALTER TABLE t ALTER CONSTRAINT c1 DEFERRABLE, ALTER COLUMN a SET DEFAULT 1, ALTER b DROP DEFAULT, ALTER c SET DATA TYPE bigint, ALTER d SET NOT NULL")))
    (assert-true (and (consp st) (eq (car st) :alter-multi)) "multi tag")
    (let ((acts (cdr st)))
      (assert-equal (length acts) 5 "multi len")
      (assert-equal (first acts) '(:alter-constraint "t" "c1" t nil) "multi[0] alter-constraint")
      (assert-equal (first (second acts)) :set-default "multi[1] set-default")
      (assert-equal (fifth (second acts)) "1" "multi[1] text")
      (assert-equal (third acts) '(:drop-default "t" "b") "multi[2] drop-default")
      (assert-equal (fourth acts) '(:alter-type "t" "c" "bigint" nil) "multi[3] alter-type")
      (assert-equal (fifth acts) '(:alter-col-set-not-null "t" "d") "multi[4] set-not-null")))
  ;; Flag off preserves legacy 0A000
  (let ((*pg-enable-next-ast* nil))
    (assert-err "ALTER TABLE t ALTER COLUMN a SET DEFAULT 1" :unsupported "flag off set default")
    (assert-err "ALTER TABLE t ALTER COLUMN a DROP DEFAULT" :unsupported "flag off drop default")
    (assert-err "ALTER TABLE t ALTER COLUMN a TYPE bigint" :unsupported "flag off alter type"))
  ;; Confirm constraints.sql:309 UNIQUE NULLS NOT DISTINCT parses cleanly in Wave 52 (S255)
  (let ((st (parse-sql "CREATE TABLE UNIQUE_TBL (i int UNIQUE NULLS NOT DISTINCT, t text)")))
    (assert-equal (stmt-create-table-uniques st) '((:unique-nnd ("i")))
                  "unique nulls not distinct -> (:unique-nnd (\"i\"))"))
  (format t "PASS-ALTER-COL-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-ALTER-COL-PG", out)

    def test_sqlite_dialect_rejects_new_alter_forms(self) -> None:
        expr = r'''
(labels ((assert-sqlite-syntax-err (sql msg)
           (let ((kind nil)
                 (code nil))
             (handler-case (parse-sql sql)
               (sql-syntax-error (e)
                 (setq kind :syntax
                       code (asql.util:asql-error-code e)))
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (unless (and (eq kind :syntax) (equal code "42601"))
               (error "ASSERT-FAIL: ~A (got ~S code ~S)" msg kind code)))))
  (assert-sqlite-syntax-err "ALTER TABLE t ALTER CONSTRAINT c1 DEFERRABLE"
                            "sqlite rejects alter constraint")
  (assert-sqlite-syntax-err "ALTER TABLE t ALTER COLUMN a SET DEFAULT 1"
                            "sqlite rejects set default")
  (assert-sqlite-syntax-err "ALTER TABLE t ALTER COLUMN a DROP DEFAULT"
                            "sqlite rejects drop default")
  (assert-sqlite-syntax-err "ALTER TABLE t ALTER COLUMN a TYPE bigint"
                            "sqlite rejects alter type")
  (assert-sqlite-syntax-err "ALTER TABLE t ALTER COLUMN a SET DATA TYPE text USING a"
                            "sqlite rejects set data type using")
  (format t "PASS-ALTER-SQLITE~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("PASS-ALTER-SQLITE", out)


if __name__ == "__main__":
    unittest.main()
