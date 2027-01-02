#!/usr/bin/env python3
"""Wave 60 S285 tests: PG ORDER BY ... USING and (tbl.*).field parser unlocks.

Covers:
1. ORDER BY ... USING <op> under (and (postgres-dialect-p) *pg-enable-next-ast*):
   - Standard < / > and OPERATOR([pg_catalog.]<|>) map to :asc / :desc with NO wrapper.
   - Non-standard operators (<=, >=, =, +, *<, ~<~, OPERATOR(public.<),
     OPERATOR(pg_catalog.<=)) record (:using-op "<op>") on order-item-dir AND
     wrap the statement in (:order-by-using <stmt>) so current executors cannot
     silently treat them as :asc.
   - NULLS FIRST / NULLS LAST preserved cleanly.
   - parse-sql-all isolates (:order-by-using ...) per statement.
   - Runtime execution verifies USING < / > sort properly and custom USING ops
     fail loudly with 0A000 (zero silent divergence).
2. Composite field access on parenthesized table-star expressions:
   - (t2.*).unique1 and ((t2.*)).unique1 parse to col-expr(:table "t2" :name "unique1").
   - (t2.*).* inside a SELECT target list parses to star-expr(:table "t2").
   - (t2.*).* outside a SELECT target list stays 0A000.
   - Unimplemented (f1[1]).c2, ((1, 2)).f1, (json_populate_record(...)).*,
     (jsonb_populate_record(...)).* stay crisp 0A000 (no leaked __asql_pg_* name).
   - Runtime execution verifies (t2.*).y matches t2.y on LEFT JOIN including NULL rows.
3. Wave 59 regression lines from /fast/tmp/wave59.json (when present):
   - All 11 SELECT/DISTINCT/DISTINCT ON ORDER BY USING lines + join:1637 match PG 42P01.
   - All custom USING lines fail loudly with 0A000.
   - join:89,93,3097 remain 0A000 (matching tests/test_pg_w57_s273_parser.py).
4. Flag-off (*pg-enable-next-ast* NIL) preserves legacy 0A000.
5. SQLite dialect remains strictly fail-closed (42601).
6. Invalid syntax raises sql-syntax-error (42601).
"""

from __future__ import annotations

import json
import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")
WAVE59_JSON = "/fast/tmp/wave59.json"


def _run_lisp(expr: str, dialect: str = "pg", package: str = "asql.sql") -> str:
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
        f'(in-package #:{package})\n'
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


def _lisp_escape(s: str) -> str:
    return s.replace("\\", "\\\\").replace('"', '\\"')


class TestW60S285Parser(unittest.TestCase):
    def test_order_by_using_ast(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; Standard < and > (bare and OPERATOR form) yield plain stmt-select with :asc / :desc
  (let* ((st (parse-sql "SELECT a FROM t ORDER BY a USING <, b USING >"))
         (ob (stmt-select-order-by st)))
    (assert-true (stmt-select-p st) "plain stmt-select for standard USING <, >")
    (assert-equal (order-item-dir (first ob)) :asc "USING < -> :asc")
    (assert-equal (order-item-nulls (first ob)) nil "no nulls")
    (assert-equal (order-item-dir (second ob)) :desc "USING > -> :desc")
    (assert-equal (order-item-nulls (second ob)) nil "no nulls"))

  (dolist (pair '(("SELECT a FROM t ORDER BY a USING OPERATOR(<)" :asc)
                  ("SELECT a FROM t ORDER BY a USING OPERATOR(>)" :desc)
                  ("SELECT a FROM t ORDER BY a USING OPERATOR(pg_catalog.<)" :asc)
                  ("SELECT a FROM t ORDER BY a USING OPERATOR(pg_catalog.>)" :desc)
                  ("SELECT a FROM t ORDER BY a USING OPERATOR(\"pg_catalog\".<)" :asc)))
    (let ((st (parse-sql (first pair))))
      (assert-true (stmt-select-p st) (format nil "unwrapped: ~A" (first pair)))
      (assert-equal (order-item-dir (first (stmt-select-order-by st)))
                    (second pair) (first pair))))

  ;; NULLS FIRST / LAST preserved on standard and custom ops
  (let* ((st (parse-sql "SELECT a FROM t ORDER BY a USING < NULLS LAST, b USING > NULLS FIRST"))
         (ob (stmt-select-order-by st)))
    (assert-equal (order-item-nulls (first ob)) :last "USING < NULLS LAST")
    (assert-equal (order-item-nulls (second ob)) :first "USING > NULLS FIRST"))

  ;; Non-standard operators emit (:using-op "<op>") and wrap stmt in (:order-by-using <stmt>)
  (dolist (pair '(("SELECT a FROM t ORDER BY a USING <=" "<=")
                  ("SELECT a FROM t ORDER BY a USING >=" ">=")
                  ("SELECT a FROM t ORDER BY a USING =" "=")
                  ("SELECT a FROM t ORDER BY a USING +" "+")
                  ("SELECT a FROM t ORDER BY a USING *<" "*<")
                  ("SELECT a FROM t ORDER BY a USING ~<~ NULLS LAST" "~<~")
                  ("SELECT a FROM t ORDER BY a USING OPERATOR(public.<)" "public.<")
                  ("SELECT a FROM t ORDER BY a USING OPERATOR(pg_catalog.<=)" "pg_catalog.<=")))
    (let ((st (parse-sql (first pair))))
      (assert-true (and (consp st) (eq (first st) :order-by-using))
                   (format nil "wrapped: ~A" (first pair)))
      (let* ((inner (second st))
             (oi (first (stmt-select-order-by inner))))
        (assert-true (stmt-select-p inner) (format nil "inner select: ~A" (first pair)))
        (assert-equal (order-item-dir oi) (list :using-op (second pair)) (first pair)))))

  ;; Verify NULLS LAST preserved on custom op too
  (let* ((st (parse-sql "SELECT a FROM t ORDER BY a USING ~<~ NULLS LAST"))
         (oi (first (stmt-select-order-by (second st)))))
    (assert-equal (order-item-nulls oi) :last "custom op NULLS LAST"))

  ;; In-aggregate ORDER BY mixing standard and custom USING ops
  (let ((st (parse-sql "SELECT array_agg(r ORDER BY r USING <, r USING *<) FROM v")))
    (assert-equal (first st) :order-by-using "agg custom op wrapped")
    (let* ((fn (select-item-expr (first (stmt-select-columns (second st)))))
           (ob (func-expr-order-by fn)))
      (assert-equal (order-item-dir (first ob)) :asc "agg first key :asc")
      (assert-equal (order-item-dir (second ob)) '(:using-op "*<") "agg second key (:using-op \"*<\")")))

  ;; Per-statement isolation across semicolon (parse-statement binds *pg-order-using-custom-ops*)
  (with-tokens ("SELECT 1 ORDER BY 1 USING ~<~; SELECT 2 ORDER BY 2 USING <")
    (let ((s1 (parse-statement)))
      (skip-semicolons)
      (let ((s2 (parse-statement)))
        (assert-equal (first s1) :order-by-using "first wrapped")
        (assert-equal (order-item-dir (first (stmt-select-order-by (second s1))))
                      '(:using-op "~<~") "first op stopped cleanly before semicolon")
        (assert-true (stmt-select-p s2) "second unwrapped")
        (assert-equal (order-item-dir (first (stmt-select-order-by s2)))
                      :asc "second op :asc"))))

  ;; Nested subquery with custom USING wraps outer statement
  (let ((st (parse-sql "SELECT * FROM (SELECT a FROM t ORDER BY a USING ~<~) s")))
    (assert-equal (first st) :order-by-using "outer wrapped for nested custom USING"))

  (format t "ORDER_USING_AST_OK~%"))
'''
        self.assertIn("ORDER_USING_AST_OK", _run_lisp(expr))

    def test_paren_table_star_field_ast(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err (sql expected-code msg)
           (let ((code nil))
             (handler-case (parse-sql sql)
               (sql-unsupported-error (e) (setq code (asql-error-code e)))
               (sql-syntax-error (e) (setq code (asql-error-code e))))
             (assert-equal code expected-code msg))))
  ;; (t2.*).unique1 in SELECT, WHERE, ORDER BY, EXPLAIN
  (let* ((st (parse-sql "SELECT (t2.*).unique1 AS u FROM t2 WHERE (t2.*).x > 0 ORDER BY (t2.*).unique1"))
         (si (first (stmt-select-columns st)))
         (ex (select-item-expr si))
         (wh (binary-expr-left (stmt-select-where st)))
         (oi (order-item-expr (first (stmt-select-order-by st)))))
    (assert-true (col-expr-p ex) "select col-expr")
    (assert-equal (col-expr-table ex) "t2" "select table")
    (assert-equal (col-expr-name ex) "unique1" "select name")
    (assert-equal (select-item-alias si) "u" "select alias")
    (assert-true (col-expr-p wh) "where col-expr")
    (assert-equal (col-expr-name wh) "x" "where name")
    (assert-true (col-expr-p oi) "order col-expr")
    (assert-equal (col-expr-name oi) "unique1" "order name"))

  ;; Double-parenthesized ((t2.*)).unique1
  (let* ((st (parse-sql "SELECT ((t2.*)).unique1 FROM t2"))
         (ex (select-item-expr (first (stmt-select-columns st)))))
    (assert-true (col-expr-p ex) "double paren col-expr")
    (assert-equal (col-expr-table ex) "t2" "double paren table")
    (assert-equal (col-expr-name ex) "unique1" "double paren name"))

  ;; (t2.*).* inside SELECT list -> star-expr(:table "t2")
  (let* ((st (parse-sql "SELECT (t2.*).* FROM t2"))
         (ex (select-item-expr (first (stmt-select-columns st)))))
    (assert-true (star-expr-p ex) "select star-expr")
    (assert-equal (star-expr-table ex) "t2" "select star table"))

  ;; (t2.*).* outside SELECT list stays 0A000
  (assert-err "SELECT 1 FROM t2 WHERE (t2.*).*" "0A000" "where (t2.*).* stays 0A000")

  ;; Unimplemented parenthesized composite field accesses stay honest 0A000
  (assert-err "select length(fipshash((f1[1]).c2)) from dest" "0A000" "arrays (f1[1]).c2")
  (assert-err "SELECT ((1, 2)).f1" "0A000" "row ((1,2)).f1")
  (assert-err "SELECT (json_populate_record(NULL::jsrec, js)).* FROM jspoptest" "0A000" "json:622")
  (assert-err "SELECT (jsonb_populate_record(NULL::jsbrec, js)).* FROM jsbpoptest" "0A000" "jsonb:813")
  (assert-err "SELECT (1).a" "0A000" "(1).a")

  (format t "PAREN_STAR_FIELD_AST_OK~%"))
'''
        self.assertIn("PAREN_STAR_FIELD_AST_OK", _run_lisp(expr))

    def test_runtime_semantics_and_no_silent_divergence(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (unwind-protect
      (labels ((assert-equal (a b msg)
                 (unless (equal a b)
                   (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
               (assert-code (sql expected msg)
                 (let ((code nil))
                   (handler-case
                       (progn
                         (execute-sql db sql)
                         (error "EXPECTED-ERROR ~A for ~A (got OK)" expected sql))
                     (asql.util:asql-error (e) (setq code (asql.util:asql-error-code e))))
                   (assert-equal code expected msg))))
        (execute-sql db "CREATE TABLE ord_t (x int, y int)")
        (execute-sql db "INSERT INTO ord_t VALUES (2, 20), (1, 10), (3, 30)")
        (execute-sql db "CREATE TABLE l_t (x int)")
        (execute-sql db "INSERT INTO l_t VALUES (1), (4)")

        ;; USING < and USING > sort accurately
        (assert-equal (result-rows (execute-sql db "SELECT x FROM ord_t ORDER BY x USING <"))
                      '((1) (2) (3)) "USING < ascending")
        (assert-equal (result-rows (execute-sql db "SELECT x FROM ord_t ORDER BY x USING >"))
                      '((3) (2) (1)) "USING > descending")
        (assert-equal (result-rows (execute-sql db "SELECT x FROM ord_t ORDER BY x USING OPERATOR(pg_catalog.>)"))
                      '((3) (2) (1)) "OPERATOR(pg_catalog.>) descending")

        ;; Custom/non-standard USING ops fail loudly with 0A000 (never silently sort ASC)
        (assert-code "SELECT x FROM ord_t ORDER BY x USING ~<~" "0A000" "custom ~<~ 0A000")
        (assert-code "SELECT x FROM ord_t ORDER BY x USING <=" "0A000" "non-strict <= 0A000")
        (assert-code "SELECT array_agg(r ORDER BY r USING <, r USING *<) FROM (VALUES (row(-0.0::float8)), (row(0.0::float8))) v(r)"
                     "0A000" "aggregates:674 *< 0A000")

        ;; (t2.*).y matches t2.y on LEFT JOIN including NULL row
        (assert-equal
         (result-rows (execute-sql db "SELECT (t2.*).y, t2.y FROM l_t t1 LEFT JOIN ord_t t2 ON t1.x = t2.x ORDER BY t1.x"))
         '((10 10) (:sql-null :sql-null))
         "(t2.*).y matches t2.y on LEFT JOIN")

        (format t "RUNTIME_OK~%"))
    (close-db db)))
'''
        self.assertIn("RUNTIME_OK", _run_lisp(expr, package="asql.exec"))

    def test_wave59_regress_lines(self) -> None:
        if not os.path.exists(WAVE59_JSON):
            self.skipTest(f"{WAVE59_JSON} not present")
        with open(WAVE59_JSON) as f:
            data = json.load(f)

        expect_42p01 = []
        expect_0a000 = []
        for s in data["suites"]:
            suite = s["suite"]
            for d in s.get("divergences", []):
                art = d.get("art") or {}
                msg = art.get("error_message") or ""
                sql = (d.get("sql") or "").strip()
                ln = d.get("line")
                label = f"{suite}:L{ln}"
                if "ORDER BY ... USING" in msg:
                    if (d.get("pg") or {}).get("sqlstate") == "42P01":
                        expect_42p01.append((label, sql))
                    else:
                        expect_0a000.append((label, sql))
                elif msg == "composite field access on parenthesized expressions is not supported":
                    if (suite, ln) == ("join", 1637):
                        expect_42p01.append((label, sql))
                    else:
                        expect_0a000.append((label, sql))
                elif msg == "column alias list on a parenthesized join is not supported":
                    expect_0a000.append((label, sql))

        self.assertEqual(len(expect_42p01), 12, f"expected 12 42P01 cases, got {expect_42p01}")
        self.assertEqual(len(expect_0a000), 17, f"expected 17 0A000 cases, got {expect_0a000}")

        forms = []
        for label, sql in expect_42p01:
            esc = _lisp_escape(sql)
            forms.append(
                f'(let ((code nil)) '
                f'(handler-case (execute-sql db "{esc}") '
                f'(asql.util:asql-error (e) (setq code (asql.util:asql-error-code e)))) '
                f'(unless (equal code "42P01") (error "EXPECTED-42P01 for {label}, got ~S" code)) '
                f'(incf c42))'
            )
        for label, sql in expect_0a000:
            esc = _lisp_escape(sql)
            forms.append(
                f'(let ((code nil)) '
                f'(handler-case (execute-sql db "{esc}") '
                f'(asql.util:asql-error (e) (setq code (asql.util:asql-error-code e)))) '
                f'(unless (equal code "0A000") (error "EXPECTED-0A000 for {label}, got ~S" code)) '
                f'(incf c0a))'
            )
        expr = (
            '(let ((db (open-db ":memory:")) (c42 0) (c0a 0))\n'
            '  (unwind-protect (progn\n'
            + "\n".join(forms)
            + '\n    (format t "WAVE59_42P01=~D WAVE59_0A000=~D~%" c42 c0a))\n'
            '    (close-db db)))'
        )
        out = _run_lisp(expr, package="asql.exec")
        self.assertIn("WAVE59_42P01=12 WAVE59_0A000=17", out)

    def test_flag_off_and_sqlite_fail_closed(self) -> None:
        cases = [
            ("SELECT a FROM t ORDER BY a USING <", "0A000", "42601"),
            ("SELECT a FROM t ORDER BY a USING >", "0A000", "42601"),
            ("SELECT a FROM t ORDER BY a USING ~<~", "0A000", "42601"),
            ("SELECT (t2.*).unique1 FROM t2", "0A000", "42601"),
            ("SELECT (t2.*).* FROM t2", "0A000", "42601"),
        ]
        pg_forms = []
        sq_forms = []
        for sql, flag_off_code, sqlite_code in cases:
            esc = _lisp_escape(sql)
            pg_cond = "sql-unsupported-error" if flag_off_code == "0A000" else "sql-syntax-error"
            pg_forms.append(
                f'(let ((code nil)) '
                f'(handler-case (parse-sql "{esc}") ({pg_cond} (e) (setq code (asql-error-code e)))) '
                f'(unless (equal code "{flag_off_code}") (error "FLAG-OFF {esc} expected {flag_off_code} got ~S" code)))'
            )
            sq_cond = "sql-unsupported-error" if sqlite_code == "0A000" else "sql-syntax-error"
            sq_forms.append(
                f'(let ((code nil)) '
                f'(handler-case (parse-sql "{esc}") ({sq_cond} (e) (setq code (asql-error-code e)))) '
                f'(unless (equal code "{sqlite_code}") (error "SQLITE {esc} expected {sqlite_code} got ~S" code)))'
            )
        pg_expr = '(let ((*pg-enable-next-ast* nil))\n' + "\n".join(pg_forms) + '\n(format t "FLAG_OFF_OK~%"))'
        sq_expr = "(progn\n" + "\n".join(sq_forms) + '\n(format t "SQLITE_OK~%"))'
        self.assertIn("FLAG_OFF_OK", _run_lisp(pg_expr, dialect="pg"))
        self.assertIn("SQLITE_OK", _run_lisp(sq_expr, dialect="sqlite"))

    def test_invalid_syntax_42601(self) -> None:
        bad = [
            "SELECT 1 ORDER BY 1 USING",
            "SELECT 1 ORDER BY 1 USING foo",
            "SELECT 1 ORDER BY 1 USING < ASC",
            "SELECT 1 ORDER BY 1 USING > DESC",
            "SELECT 1 ORDER BY 1 USING OPERATOR()",
            "SELECT 1 ORDER BY 1 USING OPERATOR(public.nosuch)",
            "SELECT 1 ORDER BY 1 USING OPERATOR(a.b.c)",
            "SELECT 1 ORDER BY 1 USING OPERATOR(pg_catalog.<",
            "SELECT 1 ORDER BY 1 USING < NULLS",
            "SELECT (t2.*).",
            "SELECT (t2.*).123 FROM t2",
        ]
        forms = []
        for sql in bad:
            esc = _lisp_escape(sql)
            forms.append(
                f'(let ((code nil)) '
                f'(handler-case (parse-sql "{esc}") '
                f'(sql-syntax-error (e) (setq code (asql-error-code e)))) '
                f'(unless (equal code "42601") (error "BAD {esc} expected 42601 got ~S" code)))'
            )
        expr = "(progn\n" + "\n".join(forms) + f'\n(format t "BAD_OK=~D~%" {len(bad)}))'
        out = _run_lisp(expr)
        self.assertIn(f"BAD_OK={len(bad)}", out)


if __name__ == "__main__":
    unittest.main()
