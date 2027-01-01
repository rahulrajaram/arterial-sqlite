#!/usr/bin/env python3
"""Unit tests for Slice S11: DISTINCT ON executor, E'...' hex/octal escapes,
and ILIKE preservation across optimizer constant folding."""

import os
import shutil
import subprocess
import unittest


REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def find_arterial_bin():
    env_bin = os.environ.get("ARTERIAL_BIN")
    if env_bin:
        return env_bin
    found = shutil.which("arterial")
    if found:
        return found
    raise RuntimeError("arterial binary not found; set ARTERIAL_BIN or add arterial to PATH")


def run_lisp(expr, dialect="pg"):
    arterial = find_arterial_bin()
    load_path = os.path.join(REPO_ROOT, "load.lisp")
    env = os.environ.copy()
    env["ASQL_ROOT"] = REPO_ROOT
    env.pop("ASQL_MODE", None)
    if dialect is None:
        env.pop("ASQL_DIALECT", None)
    else:
        env["ASQL_DIALECT"] = dialect

    wrapped = (
        f'(load "{load_path}") '
        '(let ((asql.util:*sql-dialect* '
        '(or (asql.util:parse-dialect-name (asql.util:get-env "ASQL_DIALECT")) :sqlite))) '
        f'{expr})'
    )
    proc = subprocess.run(
        [arterial, "eval", "-p", wrapped],
        env=env,
        capture_output=True,
        text=True,
        timeout=60,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial eval failed (rc={proc.returncode})\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout.strip()


class TestPgDistinctOn(unittest.TestCase):
    def test_s11_distinct_on_escape_ilike(self):
        lisp = r'''
(progn
  ;; 1. DISTINCT ON executor (PostgreSQL 17 first-row-per-group semantics)
  (let ((db (asql.exec:open-db ":memory:")))
    (asql.exec:execute-sql db "CREATE TABLE t (grp INT, val INT, tag TEXT)")
    (asql.exec:execute-sql db "INSERT INTO t VALUES (1, 10, 'a'), (1, 30, 'b'), (1, 20, 'c'), (2, 5, 'd'), (2, 15, 'e'), (3, 7, 'f')")
    (let ((rows (asql.exec:result-rows
                 (asql.exec:execute-sql db "SELECT DISTINCT ON (grp) grp, val FROM t ORDER BY grp, val DESC"))))
      (assert (equal rows '((1 30) (2 15) (3 7)))))
    ;; Non-selected key column
    (let ((rows (asql.exec:result-rows
                 (asql.exec:execute-sql db "SELECT DISTINCT ON (grp) val, tag FROM t ORDER BY grp, val DESC"))))
      (assert (equal rows '((30 "b") (15 "e") (7 "f")))))
    ;; Aggregate path with DISTINCT ON
    (asql.exec:execute-sql db "CREATE TABLE s (grp INT, sub INT, score INT)")
    (asql.exec:execute-sql db "INSERT INTO s VALUES (1, 1, 10), (1, 2, 50), (2, 1, 20), (2, 2, 40)")
    (let ((rows (asql.exec:result-rows
                 (asql.exec:execute-sql db "SELECT DISTINCT ON (grp) grp, sub, SUM(score) FROM s GROUP BY grp, sub ORDER BY grp, SUM(score) DESC"))))
      (assert (equal rows '((1 2 50) (2 2 40)))))
    (asql.exec:close-db db))

  ;; 2. E'...' hex and octal escapes in PG mode
  (let ((toks (asql.sql:tokenize "E'\\x41\\102\\n'")))
    (assert (eq (asql.sql:token-kind (first toks)) :str))
    (assert (string= (asql.sql:token-val (first toks))
                     (format nil "AB~C" #\Newline))))
  (let ((toks (asql.sql:tokenize "E'\\x9\\7\\b\\f'")))
    (assert (eq (asql.sql:token-kind (first toks)) :str))
    (assert (string= (asql.sql:token-val (first toks))
                     (format nil "~C~C~C~C" (code-char 9) (code-char 7) (code-char 8) (code-char 12)))))
  (let ((bad nil))
    (handler-case (asql.sql:tokenize "E'\\xZZ'")
      (asql.util:sql-syntax-error () (setq bad t)))
    (assert bad))

  ;; 3. ILIKE / NOT ILIKE preserved through optimizer constant folding
  (let ((e1 (asql.sql:select-item-expr
             (first (asql.sql:stmt-select-columns
                     (asql.sql:parse-sql "SELECT 'Abc' ILIKE 'abc'")))))
        (e2 (asql.sql:select-item-expr
             (first (asql.sql:stmt-select-columns
                     (asql.sql:parse-sql "SELECT 'Abc' NOT ILIKE 'abc'"))))))
    (assert (asql.sql:like-expr-ilike-p (asql.plan:fold-expr e1)))
    (assert (asql.sql:like-expr-ilike-p (asql.plan:fold-expr e2)))
    (assert (asql.sql:like-expr-not-p (asql.plan:fold-expr e2))))
  (let ((db (asql.exec:open-db ":memory:")))
    (let ((rows (asql.exec:result-rows
                 (asql.exec:execute-sql db "SELECT 'Abc' ILIKE 'abc'"))))
      (assert (equal rows '((1)))))
    (let ((rows (asql.exec:result-rows
                 (asql.exec:execute-sql db "SELECT 'Abc' NOT ILIKE 'abc'"))))
      (assert (equal rows '((0)))))
    (asql.exec:close-db db))
  'ok)
'''
        self.assertEqual(run_lisp(lisp, dialect="pg").splitlines()[-1], "OK")


if __name__ == "__main__":
    unittest.main()
