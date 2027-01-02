#!/usr/bin/env python3
"""Wave 62 S292 tests: parser parity fixes for remaining Wave 61 42601 diffs.

Covers:
1. window:560, window:564 — UNBOUNDED as unreserved keyword in frame bounds:
   - unbounded(1) PRECEDING / FOLLOWING parses as func-expr bound.
   - unbounded.x PRECEDING / FOLLOWING parses as col-expr bound.
   - Bare UNBOUNDED PRECEDING / FOLLOWING keeps :unbounded-preceding/:following.
   - Missing table yields 42P01 matching live PG 17.12.
2. with:723 — `point ''(1,1)''' typed literal in *pg-typed-literal-heads*:
   - Parses to cast-expr with literal "(1,1)" and type matching "point".
   - with:723 CYCLE clause parses cleanly (42P01 on missing graph table).
3. window:1113 — duplicate named WINDOW in PG mode signals 42P20 (not 42601),
   matching live PG 17.12 on existing tables.
4. arrays:747 — UPDATE composite field on array subscript (f1[5].q2 = 43)
   signals honest 0A000 (matching INSERT arrays:745) instead of 42601.
5. join:3477 — unparenthesized PG VACUUM [FULL] [FREEZE] [VERBOSE] [ANALYZE]
   [table [(cols)] [, ...]] signals honest 0A000 (matching join:3502).
6. subselect:471 — TABLESAMPLE method (args) [REPEATABLE (seed)] stops
   parse-opt-alias and signals honest 0A000 instead of 42601.
7. window:550 — multi-function DROP FUNCTION a, b, ... signals honest 0A000
   instead of 42601 (matching DROP INDEX / DROP VIEW).
8. transactions:54 — CREATE FUNCTION ... SET param = val | FROM CURRENT
   signals honest 0A000 matching live PG 17.12.
9. Negative syntax controls (42601) and SQLite dialect non-regression.
10. CREATE TABLE UNIQUE/PK DEFERRABLE characterization (pending ast.lisp +
    engine-ddl-core.lisp wiring).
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
WAVE61_JSON = "/fast/tmp/wave61.json"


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


_ASSERT_HELPERS = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (err-code-of (sql)
           (handler-case
               (progn (parse-sql sql) nil)
             (asql.util:sql-syntax-error () "42601")
             (asql.util:sql-unsupported-error () "0A000")
             (asql.util:sql-runtime-error (e) (asql.util:asql-error-code e))))
         (assert-err (sql expected msg)
           (let ((got (err-code-of sql)))
             (unless (equal got expected)
               (error "ASSERT-FAIL: ~A (sql=~A got=~S expected=~S)" msg sql got expected)))))
'''


def _lisp_escape(s: str) -> str:
    return s.replace("\\", "\\\\").replace('"', '\\"')


class TestW62S292Parser(unittest.TestCase):
    def test_unbounded_frame_bound_ast(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  ;; window:560 — unbounded(1) parses as func-expr
  (let* ((st (parse-sql "SELECT sum(unique1) OVER (ROWS BETWEEN unbounded(1) PRECEDING AND unbounded(1) FOLLOWING) FROM tenk1"))
         (fn (select-item-expr (first (stmt-select-columns st))))
         (ws (func-expr-over fn))
         (sb (window-spec-start ws))
         (eb (window-spec-end ws)))
    (assert-equal (window-bound-kind sb) :preceding "unbounded(1) start kind")
    (assert-true (func-expr-p (window-bound-expr sb)) "unbounded(1) start func-expr")
    (assert-equal (func-expr-name (window-bound-expr sb)) "unbounded" "unbounded(1) start name")
    (assert-equal (window-bound-kind eb) :following "unbounded(1) end kind")
    (assert-true (func-expr-p (window-bound-expr eb)) "unbounded(1) end func-expr"))

  ;; window:564 — unbounded.x parses as col-expr
  (let* ((st (parse-sql "SELECT sum(unique1) OVER (ROWS BETWEEN unbounded.x PRECEDING AND unbounded.x FOLLOWING) FROM tenk1, (VALUES (1)) AS unbounded(x)"))
         (fn (select-item-expr (first (stmt-select-columns st))))
         (ws (func-expr-over fn))
         (sb (window-spec-start ws))
         (eb (window-spec-end ws)))
    (assert-equal (window-bound-kind sb) :preceding "unbounded.x start kind")
    (assert-true (col-expr-p (window-bound-expr sb)) "unbounded.x start col-expr")
    (assert-equal (col-expr-table (window-bound-expr sb)) "unbounded" "unbounded.x table")
    (assert-equal (col-expr-name (window-bound-expr sb)) "x" "unbounded.x col")
    (assert-equal (window-bound-kind eb) :following "unbounded.x end kind")
    (assert-true (col-expr-p (window-bound-expr eb)) "unbounded.x end col-expr"))

  ;; Standard UNBOUNDED PRECEDING / FOLLOWING preserved
  (let* ((st (parse-sql "SELECT sum(x) OVER (ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING) FROM t"))
         (ws (func-expr-over (select-item-expr (first (stmt-select-columns st))))))
    (assert-equal (window-bound-kind (window-spec-start ws)) :unbounded-preceding "bare start")
    (assert-equal (window-bound-kind (window-spec-end ws)) :unbounded-following "bare end"))

  ;; Arithmetic expression starting with unbounded
  (let* ((st (parse-sql "SELECT sum(x) OVER (ROWS BETWEEN unbounded + 1 PRECEDING AND CURRENT ROW) FROM t"))
         (ws (func-expr-over (select-item-expr (first (stmt-select-columns st))))))
    (assert-equal (window-bound-kind (window-spec-start ws)) :preceding "unbounded+1 kind")
    (assert-true (binary-expr-p (window-bound-expr (window-spec-start ws))) "unbounded+1 binary-expr"))

  ;; Negative controls
  (assert-err "SELECT sum(x) OVER (ROWS BETWEEN unbounded AND CURRENT ROW) FROM t" "42601" "bare unbounded missing dir")
  (assert-err "SELECT sum(x) OVER (ROWS BETWEEN unbounded CURRENT ROW AND CURRENT ROW) FROM t" "42601" "unbounded current row")
  (assert-err "SELECT sum(x) OVER (ROWS BETWEEN unbounded PRECEDING) FROM t" "42601" "unbounded preceding missing AND")
  (format t "UNBOUNDED_OK~%"))
'''
        self.assertIn("UNBOUNDED_OK", _run_lisp(expr))

    def test_point_typed_literal_and_cycle_ast(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  (let* ((st (parse-sql "SELECT point '(1,1)'"))
         (e (select-item-expr (first (stmt-select-columns st)))))
    (assert-true (cast-expr-p e) "point literal cast-expr")
    (assert-true (string-equal (cast-expr-type e) "POINT") "point literal type")
    (assert-equal (lit-expr-value (cast-expr-arg e)) "(1,1)" "point literal value"))

  (let* ((sql "WITH RECURSIVE search_graph(f, t, label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, search_graph sg WHERE g.f = sg.t) CYCLE f, t SET is_cycle TO point '(1,1)' DEFAULT point '(0,0)' USING path SELECT * FROM search_graph")
         (st (parse-sql sql))
         (cte (first (stmt-with-ctes st)))
         (cyc (cte-def-cycle-clause cte)))
    (assert-true (listp cyc) "cycle clause parsed")
    (assert-true (cast-expr-p (getf cyc :true-val)) "cycle true-val cast-expr")
    (assert-true (string-equal (cast-expr-type (getf cyc :true-val)) "POINT") "cycle true-val POINT")
    (assert-equal (lit-expr-value (cast-expr-arg (getf cyc :true-val))) "(1,1)" "cycle true-val lit")
    (assert-true (cast-expr-p (getf cyc :false-val)) "cycle false-val cast-expr")
    (assert-equal (lit-expr-value (cast-expr-arg (getf cyc :false-val))) "(0,0)" "cycle false-val lit"))

  ;; Non-literal identifier named point is unaffected
  (let* ((st (parse-sql "SELECT point FROM t"))
         (e (select-item-expr (first (stmt-select-columns st)))))
    (assert-true (col-expr-p e) "bare point column"))
  (format t "POINT_OK~%"))
'''
        self.assertIn("POINT_OK", _run_lisp(expr))

    def test_duplicate_window_sqlstate_42p20(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  (assert-err "SELECT count(*) OVER w FROM tenk1 WINDOW w AS (ORDER BY unique1), w AS (ORDER BY unique1)"
              "42P20" "duplicate window name")
  (assert-err "SELECT count(*) OVER w FROM (VALUES (1)) v(x) WINDOW w AS (ORDER BY x), W AS (ORDER BY x)"
              "42P20" "duplicate window name case-insensitive")
  (format t "DUPWIN_OK~%"))
'''
        self.assertIn("DUPWIN_OK", _run_lisp(expr))

    def test_honest_0a000_and_negative_controls(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  ;; arrays:747 — UPDATE composite field on array subscript
  (assert-err "UPDATE t1 SET f1[5].q2 = 43" "0A000" "update subscript composite field")
  (assert-err "UPDATE t1 SET f1[5].q2.z[1] = 43" "0A000" "update nested composite field")
  (assert-err "UPDATE t1 SET f1[5].q2 = DEFAULT" "0A000" "update composite field DEFAULT")
  (assert-err "UPDATE t1 SET f1[5]. = 43" "42601" "update missing field name")
  (assert-err "UPDATE t1 SET f1[5].q2 =" "42601" "update missing rhs")
  (assert-err "UPDATE t1 SET j['a'].b = 43" "42601" "jsonb subscript dot rejected")
  (assert-true (stmt-update-p (parse-sql "UPDATE t1 SET f1[5] = 43")) "plain array subscript still parses")

  ;; join:3477 — unparenthesized PG VACUUM options
  (assert-err "VACUUM ANALYZE j3" "0A000" "vacuum analyze tbl")
  (assert-err "VACUUM ANALYZE" "0A000" "vacuum analyze bare")
  (assert-err "VACUUM FULL FREEZE VERBOSE ANALYZE j3(a, b), j4" "0A000" "vacuum full options + cols")
  (assert-err "VACUUM ANALYZE FULL j3" "42601" "vacuum wrong option order")
  (assert-true (stmt-vacuum-p (parse-sql "VACUUM")) "bare VACUUM still parses")
  (assert-true (stmt-vacuum-p (parse-sql "VACUUM main")) "VACUUM main still parses")

  ;; subselect:471 — TABLESAMPLE
  (assert-err "SELECT 1 FROM int4_tbl TABLESAMPLE SYSTEM (10)" "0A000" "tablesample system")
  (assert-err "SELECT 1 FROM int4_tbl AS i4 TABLESAMPLE BERNOULLI (10) REPEATABLE (42)" "0A000" "tablesample alias repeatable")
  (assert-err "SELECT 1 FROM ONLY int4_tbl TABLESAMPLE SYSTEM (50)" "0A000" "only tablesample")
  (assert-err "SELECT 1 FROM int4_tbl TABLESAMPLE SYSTEM ()" "42601" "tablesample empty args")
  (assert-err "SELECT 1 FROM int4_tbl TABLESAMPLE SYSTEM (10" "42601" "tablesample unclosed paren")
  (assert-true (stmt-select-p (parse-sql "SELECT 1 tablesample")) "tablesample still valid col alias")

  ;; window:550 — multi-function DROP FUNCTION
  (assert-err "DROP FUNCTION f1, f2, f3, f4" "0A000" "drop function multi")
  (assert-err "DROP FUNCTION IF EXISTS f1(int), public.f2(text) CASCADE" "0A000" "drop function multi typed cascade")
  (assert-err "DROP FUNCTION f1, " "42601" "drop function trailing comma")
  (assert-true (stmt-drop-function-p (parse-sql "DROP FUNCTION f1")) "single drop function still parses")
  (assert-true (stmt-drop-function-p (parse-sql "DROP FUNCTION IF EXISTS f1(int) CASCADE")) "single typed drop function")

  ;; transactions:54 — CREATE FUNCTION ... SET
  (assert-err "CREATE FUNCTION errfunc() RETURNS int LANGUAGE SQL AS 'SELECT 1' SET transaction_read_only = on"
              "0A000" "create function set = on")
  (assert-err "CREATE FUNCTION f() RETURNS int LANGUAGE SQL SET search_path = public, pg_temp AS 'SELECT 1'"
              "0A000" "create function set multi-val before AS")
  (assert-err "CREATE FUNCTION f() RETURNS int LANGUAGE SQL AS 'SELECT 1' SET work_mem TO '4MB'"
              "0A000" "create function set TO str")
  (assert-err "CREATE FUNCTION f() RETURNS int LANGUAGE SQL AS 'SELECT 1' SET search_path FROM CURRENT"
              "0A000" "create function set FROM CURRENT")
  (assert-err "CREATE FUNCTION f() RETURNS int LANGUAGE SQL AS 'SELECT 1' SET x ="
              "42601" "create function set missing val")
  (assert-err "CREATE FUNCTION f() RETURNS int LANGUAGE SQL AS 'SELECT 1' SET x FROM"
              "42601" "create function set missing CURRENT")
  (assert-true (stmt-create-function-p (parse-sql "CREATE FUNCTION f() RETURNS int LANGUAGE SQL IMMUTABLE STRICT AS 'SELECT 1'"))
               "plain create function still parses")

  ;; CREATE TABLE UNIQUE/PK DEFERRABLE characterization (pending ast.lisp + engine-ddl-core.lisp)
  (assert-true (stmt-create-table-p (parse-sql "CREATE TABLE dt1 (i int UNIQUE DEFERRABLE)")) "col unique deferrable parses")
  (assert-true (stmt-create-table-p (parse-sql "CREATE TABLE dt2 (i int, UNIQUE (i) DEFERRABLE INITIALLY IMMEDIATE)")) "tbl unique deferrable parses")
  (assert-err "CREATE TABLE dt3 (i int UNIQUE DEFERRABLE INITIALLY DEFERRED)" "0A000" "col unique initially deferred refused until wired")
  (assert-err "CREATE TABLE dt4 (i int PRIMARY KEY DEFERRABLE INITIALLY DEFERRED)" "0A000" "col pk initially deferred refused until wired")
  (assert-err "CREATE TABLE dt5 (i int, PRIMARY KEY (i) DEFERRABLE INITIALLY DEFERRED)" "0A000" "tbl pk initially deferred refused until wired")
  (format t "HONEST_0A000_OK~%"))
'''
        self.assertIn("HONEST_0A000_OK", _run_lisp(expr))

    def test_sqlite_non_regression(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  ;; Duplicate window stays sql-syntax-error (42601) in SQLite mode
  (assert-err "SELECT count(*) OVER w FROM t WINDOW w AS (ORDER BY x), w AS (ORDER BY x)"
              "42601" "sqlite dup window stays 42601")
  ;; UNBOUNDED without PRECEDING/FOLLOWING stays 42601 in SQLite mode
  (assert-err "SELECT sum(x) OVER (ROWS BETWEEN unbounded(1) PRECEDING AND CURRENT ROW) FROM t"
              "42601" "sqlite unbounded(1) stays 42601")
  ;; VACUUM analyze parses as schema name in SQLite mode
  (let ((st (parse-sql "VACUUM analyze")))
    (assert-true (stmt-vacuum-p st) "sqlite vacuum analyze")
    (assert-equal (stmt-vacuum-schema st) "analyze" "sqlite vacuum schema"))
  ;; point literal not enabled in SQLite mode
  (assert-err "SELECT point '(1,1)'" "42601" "sqlite point literal rejected")
  (format t "SQLITE_OK~%"))
'''
        self.assertIn("SQLITE_OK", _run_lisp(expr, dialect="sqlite"))

    @unittest.skipUnless(os.path.exists(WAVE61_JSON), "wave61.json not present")
    def test_wave61_target_sqlstates(self) -> None:
        with open(WAVE61_JSON) as f:
            data = json.load(f)
        expected = {
            ("arrays", 747): "0A000",
            ("int8", 186): "42601",  # lexer.lisp `#` out of scope for S292
            ("join", 3477): "0A000",
            ("strings", 63): "42601",  # matches direct live PG 17.12
            ("subselect", 471): "0A000",
            ("transactions", 54): "0A000",
            ("window", 550): "0A000",
            ("window", 560): "42P01",
            ("window", 564): "42P01",
            ("window", 1113): "42P20",
            ("with", 723): "42P01",
        }
        cases = []
        for s in data["suites"]:
            sname = s["suite"]
            for d in s.get("divergences", []):
                key = (sname, d.get("line"))
                if key in expected:
                    cases.append((f"{sname}:{d['line']}", d["sql"], expected[key]))
        self.assertEqual(len(cases), len(expected), f"missing cases: {set(expected) - {tuple(c[0].split(':')) for c in cases}}")

        items = "\n".join(
            f'("{label}" "{_lisp_escape(sql)}" "{want}")'
            for label, sql, want in cases
        )
        expr = f'''
(let ((db (open-db ":memory:")))
  (unwind-protect
      (dolist (spec '({items}))
        (let* ((label (first spec))
               (sql (second spec))
               (want (third spec))
               (got (handler-case
                        (progn (execute-sql db sql nil) "OK")
                      (asql.util:sql-syntax-error () "42601")
                      (asql.util:sql-unsupported-error () "0A000")
                      (asql.util:sql-runtime-error (e) (asql.util:asql-error-code e)))))
          (unless (equal got want)
            (error "ASSERT-FAIL: ~A got=~S expected=~S" label got want))))
    (close-db db))
  (format t "WAVE61_OK~%"))
'''
        self.assertIn("WAVE61_OK", _run_lisp(expr, package="asql.exec"))


if __name__ == "__main__":
    unittest.main()
