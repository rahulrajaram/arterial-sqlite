#!/usr/bin/env python3
"""Wave 43 S209 tests:
1. ALTER TABLE ... DROP CONSTRAINT [IF EXISTS] cname [CASCADE|RESTRICT]
   and ALTER [COLUMN] col SET/DROP NOT NULL (standalone and inside :alter-multi).
2. CTE SEARCH {BREADTH|DEPTH} FIRST BY ... SET ... and
   CYCLE ... SET ... [TO ... DEFAULT ...] USING ...
3. SUBSTRING(str SIMILAR pat [ESCAPE esc]) and expr [NOT] SIMILAR TO pat [ESCAPE esc].
Also verifies SQLite dialect parity (ASQL_DIALECT=sqlite).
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


class TestW43S209Parser(unittest.TestCase):
    def test_alter_drop_constraint_and_not_null_pg(self) -> None:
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
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (assert-equal kind :unsupported msg))))
  ;; Standalone DROP CONSTRAINT variants
  (assert-equal (parse-sql "ALTER TABLE t DROP CONSTRAINT c1")
                '(:alter-drop-constraint "t" "c1" nil nil)
                "drop constraint basic")
  (assert-equal (parse-sql "ALTER TABLE t DROP CONSTRAINT IF EXISTS c1")
                '(:alter-drop-constraint "t" "c1" t nil)
                "drop constraint if exists")
  (assert-equal (parse-sql "ALTER TABLE t DROP CONSTRAINT IF EXISTS c1 CASCADE")
                '(:alter-drop-constraint "t" "c1" t t)
                "drop constraint if exists cascade")
  (assert-equal (parse-sql "ALTER TABLE t DROP CONSTRAINT c1 RESTRICT")
                '(:alter-drop-constraint "t" "c1" nil nil)
                "drop constraint restrict")
  ;; Standalone ALTER [COLUMN] SET/DROP NOT NULL
  (assert-equal (parse-sql "ALTER TABLE t ALTER COLUMN a SET NOT NULL")
                '(:alter-col-set-not-null "t" "a")
                "alter column set not null")
  (assert-equal (parse-sql "ALTER TABLE t ALTER a SET NOT NULL")
                '(:alter-col-set-not-null "t" "a")
                "alter col (no COLUMN kw) set not null")
  (assert-equal (parse-sql "ALTER TABLE t ALTER COLUMN a DROP NOT NULL")
                '(:alter-col-drop-not-null "t" "a")
                "alter column drop not null")
  (assert-equal (parse-sql "ALTER TABLE t ALTER a DROP NOT NULL")
                '(:alter-col-drop-not-null "t" "a")
                "alter col (no COLUMN kw) drop not null")
  ;; Multi-action ALTER TABLE mixing all new actions
  (let ((st (parse-sql "ALTER TABLE t DROP CONSTRAINT c1, ALTER COLUMN a SET NOT NULL, ALTER b DROP NOT NULL, DROP COLUMN old_c")))
    (assert-true (and (consp st) (eq (car st) :alter-multi)) "multi tag")
    (assert-equal (length (cdr st)) 4 "multi len")
    (assert-equal (first (cdr st)) '(:alter-drop-constraint "t" "c1" nil nil) "multi[0]")
    (assert-equal (second (cdr st)) '(:alter-col-set-not-null "t" "a") "multi[1]")
    (assert-equal (third (cdr st)) '(:alter-col-drop-not-null "t" "b") "multi[2]")
    (assert-true (stmt-alter-drop-column-p (fourth (cdr st))) "multi[3] drop col"))
  ;; Supported ALTER COLUMN/CONSTRAINT sub-actions emit tagged forms in Wave 51 (S251)
  (assert-equal (first (parse-sql "ALTER TABLE t ALTER COLUMN a SET DEFAULT 1"))
                :set-default "alter column set default -> :set-default")
  (assert-equal (parse-sql "ALTER TABLE t ALTER CONSTRAINT c1 DEFERRABLE")
                '(:alter-constraint "t" "c1" t nil) "alter constraint -> :alter-constraint")
  ;; Feature flag off restores legacy 0A000
  (let ((*pg-enable-next-ast* nil))
    (assert-unsupported "ALTER TABLE t DROP CONSTRAINT c1"
                        "flag off drop constraint -> 0A000")
    (assert-unsupported "ALTER TABLE t ALTER COLUMN a SET NOT NULL"
                        "flag off alter col set not null -> 0A000"))
  (format t "PASS-ALTER-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-ALTER-PG", out)

    def test_cte_search_and_cycle_pg(self) -> None:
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
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (assert-equal kind :unsupported msg))))
  ;; SEARCH BREADTH
  (let* ((st (parse-sql "WITH RECURSIVE r(id, p) AS (SELECT 1, NULL) SEARCH BREADTH FIRST BY id, p SET seq SELECT * FROM r"))
         (cte (first (stmt-with-ctes st))))
    (assert-equal (cte-def-search-clause cte)
                  '(:mode :breadth :cols ("id" "p") :seq-col "seq")
                  "search breadth")
    (assert-equal (cte-def-cycle-clause cte) nil "no cycle clause"))
  ;; SEARCH DEPTH
  (let* ((st (parse-sql "WITH RECURSIVE r(id) AS (SELECT 1) SEARCH DEPTH FIRST BY id SET ordercol SELECT * FROM r"))
         (cte (first (stmt-with-ctes st))))
    (assert-equal (cte-def-search-clause cte)
                  '(:mode :depth :cols ("id") :seq-col "ordercol")
                  "search depth"))
  ;; CYCLE with defaults ('t', 'f')
  (let* ((st (parse-sql "WITH RECURSIVE r(id, p) AS (SELECT 1, 2) CYCLE id, p SET is_cycle USING path SELECT * FROM r"))
         (cte (first (stmt-with-ctes st)))
         (cyc (cte-def-cycle-clause cte)))
    (assert-equal (getf cyc :cols) '("id" "p") "cycle cols")
    (assert-equal (getf cyc :mark-col) "is_cycle" "cycle mark-col")
    (assert-equal (lit-expr-value (getf cyc :true-val)) "t" "cycle default true")
    (assert-equal (lit-expr-value (getf cyc :false-val)) "f" "cycle default false")
    (assert-equal (getf cyc :path-col) "path" "cycle path-col"))
  ;; CYCLE with explicit TO / DEFAULT
  (let* ((st (parse-sql "WITH RECURSIVE r(id) AS (SELECT 1) CYCLE id SET is_cycle TO 'Y' DEFAULT 'N' USING path SELECT * FROM r"))
         (cte (first (stmt-with-ctes st)))
         (cyc (cte-def-cycle-clause cte)))
    (assert-equal (lit-expr-value (getf cyc :true-val)) "Y" "cycle custom true")
    (assert-equal (lit-expr-value (getf cyc :false-val)) "N" "cycle custom false")
    (assert-equal (getf cyc :path-col) "path" "cycle custom path-col"))
  ;; Both SEARCH and CYCLE on same CTE
  (let* ((st (parse-sql "WITH RECURSIVE r(id) AS (SELECT 1) SEARCH BREADTH FIRST BY id SET ord CYCLE id SET is_cyc USING p SELECT * FROM r"))
         (cte (first (stmt-with-ctes st))))
    (assert-equal (cte-def-search-clause cte)
                  '(:mode :breadth :cols ("id") :seq-col "ord")
                  "both search")
    (assert-equal (getf (cte-def-cycle-clause cte) :mark-col) "is_cyc" "both cycle"))
  ;; Feature flag off restores legacy 0A000
  (let ((*pg-enable-next-ast* nil))
    (assert-unsupported "WITH RECURSIVE r(id) AS (SELECT 1) SEARCH BREADTH FIRST BY id SET seq SELECT * FROM r"
                        "flag off search -> 0A000")
    (assert-unsupported "WITH RECURSIVE r(id) AS (SELECT 1) CYCLE id SET c USING p SELECT * FROM r"
                        "flag off cycle -> 0A000"))
  (format t "PASS-CTE-SC-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-CTE-SC-PG", out)

    def test_similar_to_and_substring_similar_pg(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err-code (sql expected msg)
           (let ((got nil))
             (handler-case (parse-sql sql)
               (asql.util:sql-runtime-error (e)
                 (setq got (asql.util:asql-error-code e)))
               (error (e)
                 (setq got (format nil "OTHER:~A" e))))
             (assert-equal got expected msg))))
  ;; Translator unit checks
  (assert-equal (%pg-similar-to-regex "_bcd%" #\\) "^(.bcd.*)$" "basic _ and %")
  (assert-equal (%pg-similar-to-regex "_bcd#%" #\#) "^(.bcd%)$" "custom escape #")
  (assert-equal (%pg-similar-to-regex "_bcd\\%" nil) "^(.bcd\\\\.*)$" "empty escape disables backslash")
  (assert-equal (%pg-similar-to-regex "a.b^c$d" #\\) "^(a\\.b\\^c\\$d)$" "regex metachars escaped")
  (assert-equal (%pg-similar-to-regex "a{2,3}" #\\) "^(a{2,3})$" "braced quant preserved")
  (assert-equal (%pg-similar-to-regex "[]%][^]%]" #\\) "^([]%][^]%])$" "leading ] in class")
  (assert-equal (%pg-similar-to-regex "[|a]%" #\|) "^([a].*)$" "escape inside class")
  (multiple-value-bind (re sub) (%pg-similar-to-regex "a#\"(b_d)#\"%" #\# :substring-p t)
    (assert-equal re "^(?:a)((b.d))(?:.*)$" "substring 2 seps regex")
    (assert-equal sub 1 "substring 2 seps subexpr"))
  (multiple-value-bind (re sub) (%pg-similar-to-regex "a#\"%g" #\# :substring-p t)
    (assert-equal re "^(?:a)(.*g)$" "substring 1 sep regex")
    (assert-equal sub 1 "substring 1 sep subexpr"))
  (multiple-value-bind (re sub) (%pg-similar-to-regex "a%g" #\# :substring-p t)
    (assert-equal re "^(?:a.*g)$" "substring 0 sep regex")
    (assert-equal sub 0 "substring 0 sep subexpr"))
  ;; Error codes
  (assert-err-code "SELECT 'abcdefg' SIMILAR TO '_bcd#%' ESCAPE '##'" "22025" "multi-char escape -> 22025")
  (assert-err-code "SELECT SUBSTRING('abcdefg' SIMILAR 'a*#\"%#\"g*#\"x' ESCAPE '#')" "2200C" ">2 separators -> 2200C")
  ;; End-to-end execution checks
  (let ((db (asql.exec:open-db ":memory:")))
    (labels ((q1 (sql) (first (first (asql.exec::exec-result-rows (asql.exec:execute-sql db sql))))))
      (assert-equal (q1 "SELECT 'abcdefg' SIMILAR TO '_bcd%'") 1 "exec similar true")
      (assert-equal (q1 "SELECT 'abcdefg' SIMILAR TO 'bcd%'") 0 "exec similar false")
      (assert-equal (q1 "SELECT 'abcdefg' NOT SIMILAR TO 'bcd%'") 1 "exec not similar true")
      (assert-equal (q1 "SELECT 'abcd%' SIMILAR TO '_bcd#%' ESCAPE '#'") 1 "exec similar escape #")
      (assert-equal (q1 "SELECT 'abcdefg' SIMILAR TO '_bcd#%' ESCAPE '#'") 0 "exec similar escape # false")
      (assert-equal (q1 "SELECT 'abcd\\efg' SIMILAR TO '_bcd\\%' ESCAPE ''") 1 "exec similar empty escape")
      (assert-equal (q1 "SELECT 'abcdefg' SIMILAR TO '_bcd%' ESCAPE NULL IS NULL") 1 "exec similar escape null")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR 'a#\"(b_d)#\"%' ESCAPE '#')") "bcd" "exec substring 2 sep")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR '#\"(b_d)#\"%' ESCAPE '#') IS NULL") 1 "exec substring no match null")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR '%' ESCAPE NULL) IS NULL") 1 "exec substring escape null")
      (assert-equal (q1 "SELECT SUBSTRING(NULL SIMILAR '%' ESCAPE '#') IS NULL") 1 "exec substring null str")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR NULL ESCAPE '#') IS NULL") 1 "exec substring null pat")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR 'a#\"%#\"g' ESCAPE '#')") "bcdef" "exec substring bcdef")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR 'a|b#\"%#\"g' ESCAPE '#')") "bcdef" "exec substring alt prefix")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR 'a#\"%#\"x|g' ESCAPE '#')") "bcdef" "exec substring alt suffix")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR 'a#\"%|ab#\"g' ESCAPE '#')") "bcdef" "exec substring alt mid")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR 'a#\"%g' ESCAPE '#')") "bcdefg" "exec substring 1 sep")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR 'a%g' ESCAPE '#')") "abcdefg" "exec substring 0 sep")))
  (format t "PASS-SIMILAR-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-SIMILAR-PG", out)

    def test_sqlite_dialect_parity(self) -> None:
        expr = r'''
(labels ((assert-syntax-err (sql msg)
           (let ((kind nil))
             (handler-case (parse-sql sql)
               (sql-syntax-error () (setq kind :syntax))
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (unless (eq kind :syntax)
               (error "ASSERT-FAIL: ~A (got ~S)" msg kind))))
         (assert-unsupported (sql msg)
           (let ((kind nil))
             (handler-case (parse-sql sql)
               (sql-unsupported-error () (setq kind :unsupported))
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (unless (eq kind :unsupported)
               (error "ASSERT-FAIL: ~A (got ~S)" msg kind)))))
  (assert-unsupported "ALTER TABLE t DROP CONSTRAINT c1"
                      "sqlite keeps legacy 0A000 for drop constraint")
  (assert-syntax-err "ALTER TABLE t ALTER COLUMN a SET NOT NULL"
                     "sqlite rejects alter column set not null")
  (assert-syntax-err "ALTER TABLE t ADD COLUMN a int, DROP COLUMN b"
                     "sqlite rejects multi-action alter")
  (assert-syntax-err "WITH r(id) AS (SELECT 1) SEARCH BREADTH FIRST BY id SET s SELECT * FROM r"
                     "sqlite rejects cte search")
  (assert-syntax-err "WITH r(id) AS (SELECT 1) CYCLE id SET c USING p SELECT * FROM r"
                     "sqlite rejects cte cycle")
  (assert-syntax-err "SELECT 'abc' SIMILAR TO 'a%'"
                     "sqlite rejects similar to")
  (format t "PASS-SQLITE-PARITY~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("PASS-SQLITE-PARITY", out)


if __name__ == "__main__":
    unittest.main()
