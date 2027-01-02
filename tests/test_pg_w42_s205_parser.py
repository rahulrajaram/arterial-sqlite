#!/usr/bin/env python3
"""Wave 42 S205 tests:
Multi-action ALTER TABLE parsing in PostgreSQL mode:
  ALTER TABLE t action1, action2, ...
returns (cons :alter-multi actions) where actions is the ordered list of
stmt-alter-* AST structs (stmt-alter-add, stmt-alter-add-constraint,
stmt-alter-drop-column). Single-action ALTER TABLE continues to return the
individual struct directly. SQLite dialect continues to reject multi-action
ALTER TABLE with a syntax error.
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


class TestW42S205MultiAlterParser(unittest.TestCase):
    def test_pg_multi_action_alter_table(self) -> None:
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
  ;; 1. Multi-DROP (fk_partitioned_fk_3 pattern, 4 columns)
  (let ((st (parse-sql "ALTER TABLE fk_partitioned_fk_3 DROP COLUMN fdrop1, DROP COLUMN fdrop2, DROP fdrop3, DROP COLUMN fdrop4")))
    (assert-true (and (consp st) (eq (car st) :alter-multi)) "multi-drop tag")
    (assert-equal (length (cdr st)) 4 "multi-drop count")
    (assert-equal (mapcar #'stmt-alter-drop-column-col (cdr st))
                  '("fdrop1" "fdrop2" "fdrop3" "fdrop4") "multi-drop cols")
    (assert-true (every (lambda (a) (equal (stmt-alter-drop-column-table a) "fk_partitioned_fk_3"))
                        (cdr st))
                 "multi-drop table"))
  ;; 2. Multi-ADD
  (let ((st (parse-sql "ALTER TABLE t ADD COLUMN a int, ADD b text")))
    (assert-true (and (consp st) (eq (car st) :alter-multi)) "multi-add tag")
    (assert-equal (length (cdr st)) 2 "multi-add count")
    (assert-true (every #'stmt-alter-add-p (cdr st)) "multi-add structs")
    (assert-equal (mapcar (lambda (a) (col-def-name (stmt-alter-add-col a))) (cdr st))
                  '("a" "b") "multi-add names"))
  ;; 3. Mixed DROP + ADD + ADD CONSTRAINT
  (let ((st (parse-sql "ALTER TABLE t DROP COLUMN old_c, ADD COLUMN new_c int, ADD CONSTRAINT uq_new UNIQUE (new_c)")))
    (assert-true (and (consp st) (eq (car st) :alter-multi)) "mixed tag")
    (let ((acts (cdr st)))
      (assert-equal (length acts) 3 "mixed count")
      (assert-true (stmt-alter-drop-column-p (first acts)) "mixed[0] drop")
      (assert-equal (stmt-alter-drop-column-col (first acts)) "old_c" "mixed[0] col")
      (assert-true (stmt-alter-add-p (second acts)) "mixed[1] add")
      (assert-equal (col-def-name (stmt-alter-add-col (second acts))) "new_c" "mixed[1] col")
      (assert-true (stmt-alter-add-constraint-p (third acts)) "mixed[2] add-constraint")
      (assert-equal (stmt-alter-add-constraint-cname (third acts)) "uq_new" "mixed[2] cname")
      (assert-equal (stmt-alter-add-constraint-kind (third acts)) :unique "mixed[2] kind")))
  ;; 4. Multi ADD CONSTRAINT
  (let ((st (parse-sql "ALTER TABLE t ADD CONSTRAINT c1 UNIQUE (a), ADD CONSTRAINT c2 CHECK (b > 0)")))
    (assert-true (and (consp st) (eq (car st) :alter-multi)) "multi-con tag")
    (assert-equal (length (cdr st)) 2 "multi-con count")
    (assert-true (every #'stmt-alter-add-constraint-p (cdr st)) "multi-con structs")
    (assert-equal (mapcar #'stmt-alter-add-constraint-cname (cdr st))
                  '("c1" "c2") "multi-con names"))
  ;; 5. Single-action ALTER TABLE remains unwrapped
  (let ((s-add (parse-sql "ALTER TABLE t ADD COLUMN a int"))
        (s-drop (parse-sql "ALTER TABLE t DROP COLUMN a"))
        (s-con (parse-sql "ALTER TABLE t ADD CONSTRAINT c1 PRIMARY KEY (a)")))
    (assert-true (stmt-alter-add-p s-add) "single add unwrapped")
    (assert-true (stmt-alter-drop-column-p s-drop) "single drop unwrapped")
    (assert-true (stmt-alter-add-constraint-p s-con) "single con unwrapped"))
  ;; 6. DROP CONSTRAINT and ALTER COLUMN SET NOT NULL now parse inside :alter-multi (Wave 43 S209)
  (let ((s-dc (parse-sql "ALTER TABLE t DROP COLUMN a, DROP CONSTRAINT c1"))
        (s-nn (parse-sql "ALTER TABLE t ADD COLUMN a int, ALTER COLUMN b SET NOT NULL")))
    (assert-true (and (consp s-dc) (eq (car s-dc) :alter-multi)
                      (consp (second (cdr s-dc)))
                      (eq (car (second (cdr s-dc))) :alter-drop-constraint))
                 "multi with DROP CONSTRAINT -> :alter-drop-constraint")
    (assert-true (and (consp s-nn) (eq (car s-nn) :alter-multi)
                      (consp (second (cdr s-nn)))
                      (eq (car (second (cdr s-nn))) :alter-col-set-not-null))
                 "multi with ALTER COLUMN SET NOT NULL -> :alter-col-set-not-null"))
  (let ((s-ty (parse-sql "ALTER TABLE t DROP COLUMN a, ALTER COLUMN b TYPE text")))
    (assert-true (and (consp s-ty) (eq (car s-ty) :alter-multi)
                      (consp (second (cdr s-ty)))
                      (eq (car (second (cdr s-ty))) :alter-type))
                 "multi with ALTER COLUMN TYPE -> :alter-type"))
  ;; 7. Feature flag off preserves legacy 0A000
  (let ((*pg-enable-next-ast* nil))
    (assert-unsupported
     "ALTER TABLE t DROP COLUMN a, DROP COLUMN b"
     "*pg-enable-next-ast* nil -> 0A000"))
  ;; 8. Trailing comma is a syntax error
  (assert-syntax-err
   "ALTER TABLE t DROP COLUMN a,"
   "trailing comma -> 42601")
  (format t "PASS-MULTI-ALTER-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-MULTI-ALTER-PG", out)

    def test_sqlite_multi_action_alter_table_rejected(self) -> None:
        expr = r'''
(labels ((assert-syntax-err (sql msg)
           (let ((kind nil))
             (handler-case (parse-sql sql)
               (sql-syntax-error () (setq kind :syntax))
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (unless (eq kind :syntax)
               (error "ASSERT-FAIL: ~A (got ~S)" msg kind)))))
  (assert-syntax-err "ALTER TABLE t ADD COLUMN a int, ADD COLUMN b int"
                     "sqlite rejects multi-add")
  (assert-syntax-err "ALTER TABLE t DROP COLUMN a, DROP COLUMN b"
                     "sqlite rejects multi-drop")
  (assert-syntax-err "ALTER TABLE t DROP COLUMN a, ADD COLUMN b int"
                     "sqlite rejects mixed multi-alter")
  (format t "PASS-MULTI-ALTER-SQLITE~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("PASS-MULTI-ALTER-SQLITE", out)


if __name__ == "__main__":
    unittest.main()
