#!/usr/bin/env python3
"""Wave 48 S235 parser tests:
1. UPDATE ... SET (c1, c2, ...) = (SELECT ...) -> (:multi-col (c1 c2 ...) subquery-expr)
   in stmt-update-sets (and in ON CONFLICT ... DO UPDATE SET ...).
   Rejects empty column lists (42601) and duplicate column names (42701).
   Preserves row-constructor SET (a, b) = (e1, e2) / ROW(e1, e2).
2. ON CONFLICT (expr [COLLATE c] [opclass], ...) [WHERE pred] in PG dialect:
   - Preserves plain column-only target '("col1" "col2") and :any unchanged.
   - Emits (:target-elems ((:expr E :collation C :opclass O) ...) :where P)
     when any element has an expression, COLLATE, or opclass, or when a
     partial-index WHERE predicate is present.
   - Keeps DO UPDATE ... WHERE in stmt-insert-upsert-where separate from
     target-level WHERE.
   - Preserves ON CONFLICT ON CONSTRAINT as 0A000.
   - Preserves SQLite 3.53.1 dialect parity (ASQL_DIALECT=sqlite).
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


_ASSERT_HELPERS = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-true (x msg)
           (unless x
             (error "ASSERT-FAIL: ~A (expected true, got ~S)" msg x)))
         (assert-err-code (sql expected msg)
           (let ((got nil))
             (handler-case (parse-sql sql)
               (asql.util:asql-error (e)
                 (setq got (asql.util:asql-error-code e)))
               (error (e)
                 (setq got (format nil "OTHER:~A" e))))
             (assert-equal got expected msg))))
'''


class TestPgW48S235Parser(unittest.TestCase):
    def test_update_multi_col_subquery_pg(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  ;; Uncorrelated sub-SELECT
  (let* ((st (parse-sql "UPDATE update_test SET (b, a) = (SELECT a, b FROM update_test WHERE b = 41 AND c = 'car') WHERE a = 100 AND b = 20"))
         (sets (stmt-update-sets st))
         (item (first sets)))
    (assert-true (stmt-update-p st) "stmt-update-p")
    (assert-equal (length sets) 1 "one multi-col assignment")
    (assert-equal (first item) :multi-col "tag :multi-col")
    (assert-equal (second item) '("b" "a") "cols order")
    (assert-true (subquery-expr-p (third item)) "subquery-expr AST node")
    (assert-true (stmt-select-p (subquery-expr-query (third item))) "inner stmt-select"))

  ;; Correlated sub-SELECT with alias
  (let* ((st (parse-sql "UPDATE update_test o SET (b, a) = (SELECT a+1, b FROM update_test i WHERE i.a=o.a AND i.b=o.b AND i.c IS NOT DISTINCT FROM o.c)"))
         (item (first (stmt-update-sets st))))
    (assert-equal (stmt-update-alias st) "o" "alias preserved")
    (assert-equal (first item) :multi-col "correlated tag")
    (assert-equal (second item) '("b" "a") "correlated cols")
    (assert-true (subquery-expr-p (third item)) "correlated subquery-expr"))

  ;; Mixed scalar + multi-col subquery + scalar assignments in order
  (let* ((st (parse-sql "UPDATE t SET x = 1, (b, a) = (SELECT 2, 3), y = 4"))
         (sets (stmt-update-sets st)))
    (assert-equal (length sets) 3 "three assignments")
    (assert-equal (car (first sets)) "x" "first col")
    (assert-equal (first (second sets)) :multi-col "second multi-col")
    (assert-equal (second (second sets)) '("b" "a") "second cols")
    (assert-true (subquery-expr-p (third (second sets))) "second subq")
    (assert-equal (car (third sets)) "y" "third col"))

  ;; Compound sub-SELECT with parenthesized branches
  (let* ((st (parse-sql "UPDATE t SET (a, b) = ((SELECT 1, 2) UNION (SELECT 3, 4))"))
         (item (first (stmt-update-sets st))))
    (assert-equal (first item) :multi-col "union tag")
    (assert-equal (second item) '("a" "b") "union cols")
    (assert-true (subquery-expr-p (third item)) "union subq"))

  ;; WITH / VALUES subqueries
  (let* ((st1 (parse-sql "UPDATE t SET (a, b) = (WITH s AS (SELECT 1, 2) SELECT * FROM s)"))
         (st2 (parse-sql "UPDATE t SET (a, b) = (VALUES (1, 2))")))
    (assert-equal (first (first (stmt-update-sets st1))) :multi-col "with subq tag")
    (assert-true (subquery-expr-p (third (first (stmt-update-sets st1)))) "with subq")
    (assert-equal (first (first (stmt-update-sets st2))) :multi-col "values subq tag")
    (assert-true (subquery-expr-p (third (first (stmt-update-sets st2)))) "values subq"))

  ;; Multiple rows of scalar subqueries remain row-constructor assignments
  (let* ((st (parse-sql "UPDATE t SET (a, b) = ((SELECT 1), (SELECT 2))"))
         (sets (stmt-update-sets st)))
    (assert-equal (length sets) 2 "two scalar subq assignments")
    (assert-equal (car (first sets)) "a" "first scalar col")
    (assert-true (subquery-expr-p (cdr (first sets))) "first scalar subq")
    (assert-equal (car (second sets)) "b" "second scalar col")
    (assert-true (subquery-expr-p (cdr (second sets))) "second scalar subq"))

  ;; Existing row-constructor forms remain intact
  (let* ((st1 (parse-sql "UPDATE t SET (c, b, a) = ('bugle', b + 11, DEFAULT)"))
         (st2 (parse-sql "UPDATE t SET (c, b) = ROW('car', a + b), a = a + 1")))
    (assert-equal (mapcar #'car (stmt-update-sets st1)) '("c" "b" "a") "tuple row")
    (assert-equal (cdr (third (stmt-update-sets st1))) :default "default rhs")
    (assert-equal (mapcar #'car (stmt-update-sets st2)) '("c" "b" "a") "ROW() tuple"))

  ;; Inside ON CONFLICT ... DO UPDATE SET (b, a) = (SELECT ...)
  (let* ((st (parse-sql "INSERT INTO upsert_test VALUES (1, 'a') ON CONFLICT (a) DO UPDATE SET (b, a) = (SELECT b, a FROM aaa) RETURNING *"))
         (sets (stmt-insert-upsert-sets st))
         (item (first sets)))
    (assert-equal (stmt-insert-upsert-target st) '("a") "plain conflict target")
    (assert-equal (first item) :multi-col "upsert multi-col tag")
    (assert-equal (second item) '("b" "a") "upsert multi-col cols")
    (assert-true (subquery-expr-p (third item)) "upsert multi-col subq"))

  ;; Validation errors: empty col list (42601), duplicate col names (42701)
  (assert-err-code "UPDATE t SET () = (SELECT 1)" "42601" "empty col list")
  (assert-err-code "UPDATE t SET (a, a) = (SELECT 1, 2)" "42701" "dup in multi-col list")
  (assert-err-code "UPDATE t SET a = 1, (a, b) = (SELECT 1, 2)" "42701" "dup prior then multi-col")
  (assert-err-code "UPDATE t SET (a, b) = (SELECT 1, 2), b = 3" "42601" "dup multi-col then plain")
  (format t "S235_UPDATE_PG_OK~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("S235_UPDATE_PG_OK", out)

    def test_on_conflict_pg(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  ;; Plain column target and :any stay unchanged
  (let ((st1 (parse-sql "INSERT INTO t VALUES (1, 'a') ON CONFLICT (key, fruit) DO NOTHING"))
        (st2 (parse-sql "INSERT INTO t VALUES (1, 'a') ON CONFLICT DO NOTHING")))
    (assert-equal (stmt-insert-upsert-target st1) '("key" "fruit") "plain target")
    (assert-equal (stmt-insert-upsert-action st1) :nothing "plain action")
    (assert-equal (stmt-insert-upsert-target st2) :any "omitted target"))

  ;; Expression target: (lower(fruit), key, lower(fruit), key)
  (let* ((st (parse-sql "INSERT INTO insertconflicttest VALUES (0, 'Crowberry') ON CONFLICT (lower(fruit), key, lower(fruit), key) DO NOTHING"))
         (tgt (stmt-insert-upsert-target st))
         (elems (getf tgt :target-elems)))
    (assert-equal (getf tgt :where) nil "no target where")
    (assert-equal (length elems) 4 "4 elems")
    (assert-true (func-expr-p (getf (first elems) :expr)) "elem 0 func-expr")
    (assert-equal (string-downcase (func-expr-name (getf (first elems) :expr))) "lower" "elem 0 lower")
    (assert-equal (getf (first elems) :collation) nil "elem 0 no coll")
    (assert-equal (getf (first elems) :opclass) nil "elem 0 no opclass")
    (assert-true (col-expr-p (getf (second elems) :expr)) "elem 1 col-expr")
    (assert-equal (col-expr-name (getf (second elems) :expr)) "key" "elem 1 key"))

  ;; Operator class: (key, fruit text_pattern_ops)
  (let* ((st (parse-sql "INSERT INTO insertconflicttest VALUES (0, 'Crowberry') ON CONFLICT (key, fruit text_pattern_ops) DO NOTHING"))
         (elems (getf (stmt-insert-upsert-target st) :target-elems)))
    (assert-equal (length elems) 2 "2 elems")
    (assert-equal (col-expr-name (getf (first elems) :expr)) "key" "first key")
    (assert-equal (getf (first elems) :opclass) nil "first no opclass")
    (assert-equal (col-expr-name (getf (second elems) :expr)) "fruit" "second fruit")
    (assert-equal (getf (second elems) :collation) nil "second no coll")
    (assert-equal (getf (second elems) :opclass) "text_pattern_ops" "second opclass"))

  ;; Collation: (key, fruit collate "C")
  (let* ((st (parse-sql "INSERT INTO insertconflicttest VALUES (0, 'Crowberry') ON CONFLICT (key, fruit COLLATE \"C\") DO NOTHING"))
         (elems (getf (stmt-insert-upsert-target st) :target-elems)))
    (assert-equal (col-expr-name (getf (second elems) :expr)) "fruit" "unwrapped fruit")
    (assert-equal (getf (second elems) :collation) "C" "collation C")
    (assert-equal (getf (second elems) :opclass) nil "no opclass"))

  ;; Collation + opclass on column and expression
  (let* ((st (parse-sql "INSERT INTO insertconflicttest VALUES (0, 'Crowberry') ON CONFLICT (lower(fruit) COLLATE \"C\" text_pattern_ops, key) DO NOTHING"))
         (elems (getf (stmt-insert-upsert-target st) :target-elems))
         (e1 (first elems)))
    (assert-true (func-expr-p (getf e1 :expr)) "unwrapped func-expr")
    (assert-equal (string-downcase (func-expr-name (getf e1 :expr))) "lower" "func lower")
    (assert-equal (getf e1 :collation) "C" "collation C")
    (assert-equal (getf e1 :opclass) "text_pattern_ops" "opclass text_pattern_ops")
    (assert-equal (col-expr-name (getf (second elems) :expr)) "key" "second key"))

  ;; Schema-qualified operator class
  (let* ((st (parse-sql "INSERT INTO t VALUES (1, 'a') ON CONFLICT (fruit pg_catalog.text_pattern_ops) DO NOTHING"))
         (elems (getf (stmt-insert-upsert-target st) :target-elems)))
    (assert-equal (getf (first elems) :opclass) "pg_catalog.text_pattern_ops" "qualified opclass"))

  ;; Partial index WHERE on simple column target + separate DO UPDATE WHERE
  (let* ((st (parse-sql "INSERT INTO insertconflicttest VALUES (23, 'Blackberry') ON CONFLICT (key) WHERE fruit LIKE '%berry' DO UPDATE SET fruit = excluded.fruit WHERE excluded.fruit != 'Elderberry'"))
         (tgt (stmt-insert-upsert-target st))
         (elems (getf tgt :target-elems)))
    (assert-equal (length elems) 1 "1 elem")
    (assert-equal (col-expr-name (getf (first elems) :expr)) "key" "key col")
    (assert-true (like-expr-p (getf tgt :where)) "target where is like-expr")
    (assert-equal (stmt-insert-upsert-action st) :update "update action")
    (assert-true (binary-expr-p (stmt-insert-upsert-where st)) "action where is binary-expr"))

  ;; Partial index WHERE with DO NOTHING and alias
  (let* ((st (parse-sql "INSERT INTO insertconflicttest AS t VALUES (23, 'Blackberry') ON CONFLICT (key) WHERE fruit LIKE '%berry' AND t.fruit = 'inconsequential' DO NOTHING"))
         (tgt (stmt-insert-upsert-target st)))
    (assert-equal (stmt-insert-alias st) "t" "alias t")
    (assert-true (binary-expr-p (getf tgt :where)) "compound target where")
    (assert-equal (stmt-insert-upsert-action st) :nothing "do nothing")
    (assert-equal (stmt-insert-upsert-where st) nil "no action where"))

  ;; Chained ON CONFLICT clauses preserve target-where on extra-conflicts
  (let* ((st (parse-sql "INSERT INTO t VALUES (1, 'a') ON CONFLICT (key) WHERE key > 0 DO NOTHING ON CONFLICT (lower(fruit) COLLATE \"C\" text_pattern_ops) DO UPDATE SET fruit = excluded.fruit"))
         (extra (first (stmt-insert-extra-conflicts st)))
         (etgt (first extra)))
    (assert-true (binary-expr-p (getf (stmt-insert-upsert-target st) :where)) "first target where")
    (assert-true (func-expr-p (getf (first (getf etgt :target-elems)) :expr)) "extra func expr")
    (assert-equal (getf (first (getf etgt :target-elems)) :collation) "C" "extra coll")
    (assert-equal (getf (first (getf etgt :target-elems)) :opclass) "text_pattern_ops" "extra opclass"))

  ;; ON CONFLICT ON CONSTRAINT parsed in W57 S273 ((:constraint "pk"))
  (let ((st (parse-sql "INSERT INTO t VALUES (1) ON CONFLICT ON CONSTRAINT pk DO NOTHING")))
    (assert-equal (stmt-insert-upsert-target st) '(:constraint "pk") "on constraint target")
    (assert-equal (stmt-insert-upsert-action st) :nothing "on constraint do nothing"))
  (assert-err-code "INSERT INTO t VALUES (1) ON CONFLICT () DO NOTHING" "42601" "empty target")
  (assert-err-code "INSERT INTO t VALUES (1) ON CONFLICT WHERE key > 0 DO NOTHING" "42601" "where without target")
  (assert-err-code "INSERT INTO t VALUES (1) ON CONFLICT (fruit COLLATE \"C\" COLLATE \"POSIX\") DO NOTHING" "42601" "double collate")
  (assert-err-code "INSERT INTO t VALUES (1) ON CONFLICT (fruit COLLATE \"en_US\") DO NOTHING" "42704" "unknown collate")
  (format t "S235_ON_CONFLICT_PG_OK~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("S235_ON_CONFLICT_PG_OK", out)

    def test_sqlite_dialect_parity(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  (let ((st1 (parse-sql "INSERT INTO t VALUES (1, 'a') ON CONFLICT (key, fruit) DO NOTHING"))
        (st2 (parse-sql "INSERT INTO t VALUES (1, 'a') ON CONFLICT DO NOTHING")))
    (assert-equal (stmt-insert-upsert-target st1) '("key" "fruit") "sqlite plain target")
    (assert-equal (stmt-insert-upsert-target st2) :any "sqlite omitted target"))
  (assert-err-code "INSERT INTO t VALUES (1, 'a') ON CONFLICT (key) WHERE key > 0 DO NOTHING" "0A000" "sqlite target WHERE stays 0A000")
  (assert-err-code "INSERT INTO t VALUES (1, 'a') ON CONFLICT WHERE key > 0 DO NOTHING" "0A000" "sqlite bare WHERE stays 0A000")
  (assert-err-code "INSERT INTO t VALUES (1, 'a') ON CONFLICT (lower(fruit)) DO NOTHING" "42601" "sqlite expr target stays 42601")
  (assert-err-code "UPDATE t SET (a, b) = (SELECT 1, 2)" "42601" "sqlite multi-col SET stays 42601")
  (format t "S235_SQLITE_PARITY_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("S235_SQLITE_PARITY_OK", out)


if __name__ == "__main__":
    unittest.main()
