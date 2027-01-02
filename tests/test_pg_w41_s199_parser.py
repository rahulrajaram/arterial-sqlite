#!/usr/bin/env python3
"""Wave 41 S199 tests:
1. Expression partition keys, COLLATE, and custom opclasses in PARTITION BY
   raise sql-unsupported-error (0A000) instead of 42601 syntax errors.
2. INSERT INTO table AS alias populates stmt-insert-alias in PostgreSQL mode
   while preserving SQLite dialect rejection.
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


class TestW41S199Parser(unittest.TestCase):
    def test_pg_partition_by_expr_and_opclass(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-unsupported (sql msg)
           (let ((kind nil))
             (handler-case (parse-sql sql)
               (sql-unsupported-error () (setq kind :unsupported))
               (sql-syntax-error (e) (setq kind (list :syntax (format nil "~A" e)))))
             (assert-equal kind :unsupported msg)))
         (assert-syntax-err (sql msg)
           (let ((kind nil))
             (handler-case (parse-sql sql)
               (sql-syntax-error () (setq kind :syntax))
               (sql-unsupported-error (e) (setq kind (list :unsupported (format nil "~A" e)))))
             (assert-equal kind :syntax msg))))
  ;; update.sql:197 — function expression partition key
  (assert-unsupported
   "CREATE TABLE part_c_100_200 (e varchar, c numeric, a text, b bigint, d int) PARTITION BY range (abs(d))"
   "abs(d) partition key -> 0A000")
  ;; Parenthesized expression partition key
  (assert-unsupported
   "CREATE TABLE p_expr (a int, b int) PARTITION BY range ((a + b))"
   "(a + b) partition key -> 0A000")
  ;; update.sql:650 — custom opclass
  (assert-unsupported
   "create table hash_parted (a int, b int) partition by hash (a custom_opclass, b custom_opclass)"
   "custom_opclass -> 0A000")
  ;; Qualified opclass
  (assert-unsupported
   "create table hash_q (a int) partition by hash (a pg_catalog.int4_ops)"
   "qualified opclass -> 0A000")
  ;; COLLATE in PARTITION BY
  (assert-unsupported
   "create table range_col (a text) partition by range (a COLLATE \"C\")"
   "COLLATE in PARTITION BY -> 0A000")
  ;; Plain column keys remain supported
  (let ((st (parse-sql "create table rp (a int, b int) partition by range (a, b)")))
    (assert-true (stmt-create-table-p st) "plain partition stmt")
    (assert-equal (stmt-create-table-partition-by st)
                  '(:strategy :range :keys ("a" "b")) "plain partition keys"))
  ;; Genuine syntax errors remain 42601
  (assert-syntax-err
   "create table bad_part (d int) partition by range (abs(d)"
   "missing closing paren -> 42601")
  (assert-syntax-err
   "create table bad_empty (d int) partition by range ()"
   "empty partition key -> 42601")
  (format t "PASS-PARTITION-BY~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-PARTITION-BY", out)

    def test_pg_insert_as_alias(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  (let ((st (parse-sql "INSERT INTO t AS tgt VALUES (1)")))
    (assert-true (stmt-insert-p st) "insert alias stmt")
    (assert-equal (stmt-insert-table st) "t" "insert alias table")
    (assert-equal (stmt-insert-alias st) "tgt" "insert alias value"))
  (let ((st (parse-sql "INSERT INTO t AS tgt (a, b) VALUES (1, 2) ON CONFLICT (a) DO UPDATE SET b = excluded.b WHERE tgt.b < 10")))
    (assert-equal (stmt-insert-table st) "t" "insert upsert table")
    (assert-equal (stmt-insert-alias st) "tgt" "insert upsert alias")
    (assert-equal (stmt-insert-columns st) '("a" "b") "insert upsert cols"))
  (let ((st (parse-sql "INSERT INTO t VALUES (1)")))
    (assert-equal (stmt-insert-alias st) nil "no alias -> nil"))
  (format t "PASS-INSERT-ALIAS-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-INSERT-ALIAS-PG", out)

    def test_sqlite_insert_as_alias_rejected(self) -> None:
        expr = r'''
(let ((kind nil))
  (handler-case (parse-sql "INSERT INTO t AS tgt VALUES (1)")
    (sql-syntax-error () (setq kind :syntax))
    (error (e) (setq kind (list :other (format nil "~A" e)))))
  (unless (eq kind :syntax)
    (error "ASSERT-FAIL: expected sqlite syntax error, got ~S" kind))
  (format t "PASS-INSERT-ALIAS-SQLITE~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("PASS-INSERT-ALIAS-SQLITE", out)


if __name__ == "__main__":
    unittest.main()
