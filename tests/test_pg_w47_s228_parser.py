#!/usr/bin/env python3
"""Wave 47 S228 parser tests:
1. DROP SCHEMA [IF EXISTS] s1 [, s2 ...] [CASCADE | RESTRICT] -> stmt-drop-schema.
2. WITHIN GROUP (ORDER BY sort_item [, ...]) -> func-expr-within-group.
3. Preserve explicit typmods for CHAR/CHARACTER/BPCHAR/VARCHAR/CHARACTER VARYING.
4. SUBSTRING(... SIMILAR ... ESCAPE ...) shortest-prefix/longest-capture semantics.
Also verifies SQLite 3.53.1 dialect parity (ASQL_DIALECT=sqlite).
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


class TestPgW47S228Parser(unittest.TestCase):
    def test_drop_schema_pg(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err-code (sql expected msg)
           (let ((got nil))
             (handler-case (parse-sql sql)
               (asql.util:asql-error (e)
                 (setq got (asql.util:asql-error-code e)))
               (error (e)
                 (setq got (format nil "OTHER:~A" e))))
             (assert-equal got expected msg))))
  (let ((st (parse-sql "DROP SCHEMA s1")))
    (assert (stmt-drop-schema-p st))
    (assert-equal (stmt-drop-schema-names st) '("s1") "single name")
    (assert-equal (stmt-drop-schema-if-exists st) nil "no if exists")
    (assert-equal (stmt-drop-schema-cascade st) nil "no cascade"))
  (let ((st (parse-sql "DROP SCHEMA IF EXISTS s1, s2 CASCADE")))
    (assert (stmt-drop-schema-p st))
    (assert-equal (stmt-drop-schema-names st) '("s1" "s2") "multi names")
    (assert-equal (stmt-drop-schema-if-exists st) t "if exists t")
    (assert-equal (stmt-drop-schema-cascade st) t "cascade t"))
  (let ((st (parse-sql "DROP SCHEMA s1, s2 RESTRICT")))
    (assert (stmt-drop-schema-p st))
    (assert-equal (stmt-drop-schema-names st) '("s1" "s2") "restrict names")
    (assert-equal (stmt-drop-schema-if-exists st) nil "restrict if exists nil")
    (assert-equal (stmt-drop-schema-cascade st) nil "restrict cascade nil"))
  (assert-err-code "DROP SCHEMA" "42601" "empty name list")
  (assert-err-code "DROP SCHEMA IF EXISTS" "42601" "if exists empty name list")
  (assert-err-code "DROP SCHEMA s1," "42601" "trailing comma")
  (assert-err-code "DROP SCHEMA s1.s2" "42601" "qualified schema name")
  (format t "PASS-DROP-SCHEMA-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-DROP-SCHEMA-PG", out)

    def test_within_group_pg(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err-code (sql expected msg)
           (let ((got nil))
             (handler-case (parse-sql sql)
               (asql.util:asql-error (e)
                 (setq got (asql.util:asql-error-code e)))
               (error (e)
                 (setq got (format nil "OTHER:~A" e))))
             (assert-equal got expected msg)))
         (first-expr (sql)
           (select-item-expr (first (stmt-select-columns (parse-sql sql))))))
  (let ((fn (first-expr "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY x) FROM t")))
    (assert (func-expr-p fn))
    (assert-equal (func-expr-name fn) "percentile_cont" "fn name")
    (assert-equal (length (func-expr-args fn)) 1 "1 direct arg")
    (let ((wg (func-expr-within-group fn)))
      (assert-equal (length wg) 1 "1 within-group order item")
      (let ((oi (first wg)))
        (assert (order-item-p oi))
        (assert (col-expr-p (order-item-expr oi)))
        (assert-equal (col-expr-name (order-item-expr oi)) "x" "order col x")
        (assert-equal (order-item-dir oi) :asc "default asc")
        (assert-equal (order-item-nulls oi) nil "default nulls nil"))))
  (let ((fn (first-expr "SELECT percentile_disc(ARRAY[0.25, 0.75]) WITHIN GROUP (ORDER BY x DESC NULLS FIRST, y ASC NULLS LAST) FROM t")))
    (let ((wg (func-expr-within-group fn)))
      (assert-equal (length wg) 2 "2 within-group order items")
      (assert-equal (order-item-dir (first wg)) :desc "item1 desc")
      (assert-equal (order-item-nulls (first wg)) :first "item1 nulls first")
      (assert-equal (order-item-dir (second wg)) :asc "item2 asc")
      (assert-equal (order-item-nulls (second wg)) :last "item2 nulls last")))
  (let ((fn (first-expr "SELECT rank() WITHIN GROUP (ORDER BY x) FROM t")))
    (assert-equal (func-expr-args fn) nil "rank() zero args")
    (assert-equal (length (func-expr-within-group fn)) 1 "rank() within-group"))
  (let ((fn (first-expr "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY x) FILTER (WHERE y > 0) FROM t")))
    (assert-equal (length (func-expr-within-group fn)) 1 "within-group with filter")
    (assert (not (null (func-expr-filter fn)))))
  (let ((fn (first-expr "SELECT sum(x) FROM t")))
    (assert-equal (func-expr-within-group fn) nil "absent within-group is nil"))
  (let ((it (first (stmt-select-columns (parse-sql "SELECT 1 within")))))
    (assert-equal (select-item-alias it) "within" "within alias preserved"))
  (assert-err-code "SELECT percentile_cont(0.5) WITHIN GROUP (x) FROM t" "42601" "missing ORDER BY")
  (assert-err-code "SELECT percentile_cont(0.5) WITHIN GROUP () FROM t" "42601" "empty parens")
  (assert-err-code "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY) FROM t" "42601" "empty order list")
  (assert-err-code "SELECT percentile_cont(DISTINCT 0.5) WITHIN GROUP (ORDER BY x) FROM t" "42601" "DISTINCT + WITHIN GROUP")
  (assert-err-code "SELECT string_agg(x, ',' ORDER BY x) WITHIN GROUP (ORDER BY y) FROM t" "42601" "in-agg ORDER BY + WITHIN GROUP")
  (format t "PASS-WITHIN-GROUP-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-WITHIN-GROUP-PG", out)

    def test_char_varchar_typmod_preserved_pg(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (first-expr (sql)
           (select-item-expr (first (stmt-select-columns (parse-sql sql))))))
  (let ((e (first-expr "SELECT CAST(name 'namefield' AS char(10))")))
    (assert (cast-expr-p e))
    (assert-equal (cast-expr-type e) "CHAR(10)" "outer cast type CHAR(10)")
    (assert (cast-expr-p (cast-expr-arg e)))
    (assert-equal (cast-expr-type (cast-expr-arg e)) "NAME" "inner cast type NAME"))
  (dolist (pair '(("SELECT CAST('abc' AS character(5))" . "CHARACTER(5)")
                  ("SELECT CAST('abc' AS bpchar(5))" . "BPCHAR(5)")
                  ("SELECT CAST('abcdef' AS varchar(4))" . "VARCHAR(4)")
                  ("SELECT CAST('abcdef' AS character varying(4))" . "CHARACTER VARYING(4)")
                  ("SELECT CAST('ab' AS pg_catalog.char(4))" . "CHAR(4)")
                  ("SELECT CAST('ab' AS char(4)[])" . "CHAR(4)[]")
                  ("SELECT CAST('ab' AS char)" . "CHAR")
                  ("SELECT CAST('ab' AS character)" . "CHARACTER")
                  ("SELECT CAST('ab' AS bpchar)" . "BPCHAR")
                  ("SELECT CAST('ab' AS varchar)" . "VARCHAR")
                  ("SELECT CAST('ab' AS character varying)" . "CHARACTER VARYING")))
    (let ((e (first-expr (car pair))))
      (assert-equal (cast-expr-type e) (cdr pair) (car pair))))
  ;; End-to-end CAST execution honors preserved typmod
  (let ((db (asql.exec:open-db ":memory:")))
    (labels ((q1 (sql) (first (first (asql.exec::exec-result-rows (asql.exec:execute-sql db sql))))))
      (assert-equal (q1 "SELECT CAST(name 'namefield' AS char(10))") "namefield " "exec char(10) padded")
      (assert-equal (q1 "SELECT CAST('abc' AS character(5))") "abc  " "exec character(5) padded")
      (assert-equal (q1 "SELECT CAST('abc' AS bpchar(5))") "abc  " "exec bpchar(5) padded")
      (assert-equal (q1 "SELECT CAST('abcdef' AS varchar(4))") "abcd" "exec varchar(4) truncated")
      (assert-equal (q1 "SELECT CAST('abcdef' AS character varying(4))") "abcd" "exec char varying(4) truncated")))
  (format t "PASS-CHAR-TYPMOD-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-CHAR-TYPMOD-PG", out)

    def test_substring_similar_prefix_pg(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  (multiple-value-bind (re sub) (%pg-similar-to-regex "a*#\"%#\"g*" #\# :substring-p t)
    (assert-equal re "^(?:a*?)(.*)(?:g*)$" "lazy prefix regex")
    (assert-equal sub 1 "lazy prefix subexpr"))
  (multiple-value-bind (re sub) (%pg-similar-to-regex "a#\"(b_d)#\"%" #\# :substring-p t)
    (assert-equal re "^(?:a)((b.d))(?:.*)$" "no-quant prefix unchanged")
    (assert-equal sub 1 "no-quant prefix subexpr"))
  (multiple-value-bind (re sub) (%pg-similar-to-regex "a%g" #\# :substring-p t)
    (assert-equal re "^(?:a.*g)$" "0-sep stays greedy")
    (assert-equal sub 0 "0-sep subexpr"))
  (let ((db (asql.exec:open-db ":memory:")))
    (labels ((q1 (sql) (first (first (asql.exec::exec-result-rows (asql.exec:execute-sql db sql))))))
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR 'a*#\"%#\"g*' ESCAPE '#')") "abcdefg" "strings.sql:160")
      (assert-equal (q1 "SELECT SUBSTRING('foo123bar456' SIMILAR '%#\"[0-9]+#\"%' ESCAPE '#')") "123" "first match")
      (assert-equal (q1 "SELECT SUBSTRING('a*b' SIMILAR 'a#*#\"b#\"%' ESCAPE '#')") "b" "escaped star literal")
      (assert-equal (q1 "SELECT SUBSTRING('abc' SIMILAR '[a*]#\"b#\"c' ESCAPE '#')") "b" "a in class")
      (assert-equal (q1 "SELECT SUBSTRING('*bc' SIMILAR '[a*]#\"b#\"c' ESCAPE '#')") "b" "star inside class")
      (assert-equal (q1 "SELECT SUBSTRING('abcdefg' SIMILAR 'a#\"(b_d)#\"%' ESCAPE '#')") "bcd" "2 sep literal prefix")
      (assert-equal (q1 "SELECT SUBSTRING('aaaab' SIMILAR 'a{1,3}#\"a*#\"b' ESCAPE '#')") "aaa" "braced quant lazy prefix")))
  (format t "PASS-SUBSTRING-SIMILAR-PG~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-SUBSTRING-SIMILAR-PG", out)

    def test_sqlite_dialect_parity(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err-code (sql expected msg)
           (let ((got nil))
             (handler-case (parse-sql sql)
               (asql.util:asql-error (e)
                 (setq got (asql.util:asql-error-code e)))
               (error (e)
                 (setq got (format nil "OTHER:~A" e))))
             (assert-equal got expected msg)))
         (first-expr (sql)
           (select-item-expr (first (stmt-select-columns (parse-sql sql))))))
  (assert-err-code "DROP SCHEMA s1" "42601" "sqlite rejects DROP SCHEMA")
  (assert-err-code "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY x) FROM t" "42601" "sqlite rejects WITHIN GROUP")
  (assert-err-code "SELECT SUBSTRING('abc' SIMILAR 'a%' ESCAPE '#')" "42601" "sqlite rejects SUBSTRING SIMILAR")
  (dolist (sql '("SELECT CAST('abc' AS char(5))"
                 "SELECT CAST('abc' AS character(5))"
                 "SELECT CAST('abc' AS varchar(5))"))
    (assert-equal (cast-expr-type (first-expr sql)) "TEXT" sql))
  (assert-err-code "SELECT CAST('abc' AS character varying(5))" "42601" "sqlite rejects multi-word character varying")
  (format t "PASS-SQLITE-PARITY~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("PASS-SQLITE-PARITY", out)


if __name__ == "__main__":
    unittest.main()
