#!/usr/bin/env python3
"""Wave 61 S289 tests: PG right-nested JOIN chains and table* inheritance syntax.

Covers:
1. Right-nested / unparenthesized qualified JOIN chains under
   (and (postgres-dialect-p) *pg-enable-next-ast*):
   - a LEFT JOIN b LEFT JOIN c ON c1 ON c2 -> a LEFT (b LEFT c)
   - CROSS / NATURAL JOIN inside a qualified join RHS do not consume outer ON/USING
   - Mixed chains (LEFT/CROSS/LEFT, LEFT/LEFT/CROSS, LEFT/LEFT/LEFT, USING AS j)
   - Standard left-associative chains (a LEFT JOIN b ON c1 LEFT JOIN c ON c2) preserved
   - Qualified joins missing ON/USING fail closed with 42601
   - CROSS/NATURAL joins with ON/USING fail closed with 42601
2. PostgreSQL inheritance star syntax (relation_expr -> qualified_name '*'):
   - FROM parent*, FROM person* p, FROM person* AS p, FROM public.person* p,
     FROM parent* p(pid, pname) parse to table-ref(:only-p nil).
   - ONLY parent*, parent* *, (SELECT 1) * s, parent* (a, b),
     generate_series(1,2)*, generate_series*(1,2) fail closed with 42601.
3. Runtime execution matches live PostgreSQL 17.12 row-for-row (including
   INHERITS parent* vs ONLY parent).
4. Wave 60 regression lines from /fast/tmp/wave60.json (when present):
   - All 17 42P01-vs-42601 diffs (7+6+1 join + 3 person*) now return 42P01.
5. Flag-off (*pg-enable-next-ast* NIL) and SQLite dialect remain fail-closed (42601).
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
WAVE60_JSON = "/fast/tmp/wave60.json"
REGRESS_SQL_DIR = "/workspace/.agent-state/arterial-sql/pg17-regress/sql"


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


def _load_full_regress_sql(suite: str, line_no: int) -> str:
    path = os.path.join(REGRESS_SQL_DIR, f"{suite}.sql")
    with open(path) as f:
        lines = f.readlines()
    buf = []
    for i in range(line_no - 1, len(lines)):
        buf.append(lines[i].rstrip())
        if ";" in lines[i]:
            break
    return " ".join(buf).strip().rstrip(";").strip()


class TestW61S289Parser(unittest.TestCase):
    def test_right_nested_join_ast(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (shape (node)
           (cond
             ((table-ref-p node) (or (table-ref-alias node) (table-ref-name node)))
             ((join-ref-p node)
              (let ((tag (if (join-ref-natural node)
                             (list :natural (join-ref-type node))
                             (join-ref-type node))))
                (list tag (shape (join-ref-left node)) (shape (join-ref-right node)))))
             (t (error "unexpected FROM node: ~S" node)))))
  (dolist (pair
           '(("SELECT * FROM a LEFT JOIN b LEFT JOIN c ON b.x = c.x ON a.x = b.x"
              (:left "a" (:left "b" "c")))
             ("SELECT * FROM a LEFT JOIN b CROSS JOIN c ON a.x = b.x"
              (:left "a" (:cross "b" "c")))
             ("SELECT * FROM a LEFT JOIN b NATURAL JOIN c ON a.x = b.x"
              (:left "a" ((:natural :inner) "b" "c")))
             ("SELECT * FROM a LEFT JOIN b LEFT JOIN c ON b.x = c.x CROSS JOIN d ON a.x = d.x"
              (:left "a" (:cross (:left "b" "c") "d")))
             ("SELECT * FROM a LEFT JOIN b LEFT JOIN c ON b.x = c.x LEFT JOIN d ON c.x = d.x ON a.x = d.x"
              (:left "a" (:left (:left "b" "c") "d")))
             ("SELECT * FROM a LEFT JOIN b CROSS JOIN c LEFT JOIN d ON c.x = d.x ON a.x = b.x"
              (:left "a" (:left (:cross "b" "c") "d")))
             ("SELECT * FROM a t1 LEFT JOIN (b t2 LEFT JOIN c t3 FULL JOIN d t4 ON false ON false) LEFT JOIN a t5 ON t2.x = t5.x ON t2.x = 1"
              (:left "t1" (:left (:left "t2" (:full "t3" "t4")) "t5")))
             ("SELECT * FROM a t1 LEFT JOIN t2 LEFT JOIN t3 LEFT JOIN t4 ON t3.x = t4.x ON t2.x = t3.x ON t1.x = t2.x"
              (:left "t1" (:left "t2" (:left "t3" "t4"))))
             ;; Left-associative standard chaining preserved
             ("SELECT * FROM a LEFT JOIN b ON a.x = b.x LEFT JOIN c ON b.x = c.x"
              (:left (:left "a" "b") "c"))
             ("SELECT * FROM a LEFT JOIN b ON true CROSS JOIN c"
              (:cross (:left "a" "b") "c"))
             ("SELECT * FROM a CROSS JOIN b LEFT JOIN c ON b.x = c.x"
              (:left (:cross "a" "b") "c"))))
    (let ((st (parse-sql (first pair))))
      (assert-true (stmt-select-p st) (first pair))
      (assert-equal (shape (stmt-select-from st)) (second pair) (first pair))))

  ;; USING (...) AS j inside right-nested join preserves using-alias
  (let* ((st (parse-sql "SELECT * FROM a LEFT JOIN b LEFT JOIN c USING (x) AS j ON a.x = j.x"))
         (outer (stmt-select-from st))
         (inner (join-ref-right outer)))
    (assert-equal (join-ref-type outer) :left "outer left")
    (assert-equal (join-ref-type inner) :left "inner left")
    (assert-equal (join-ref-using inner) '("x") "inner using")
    (assert-equal (join-ref-using-alias inner) "j" "inner using alias"))

  (format t "JOIN_AST_OK~%"))
'''
        self.assertIn("JOIN_AST_OK", _run_lisp(expr))

    def test_table_inheritance_star_ast(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  (dolist (spec '(("SELECT * FROM parent*" "parent" nil nil)
                  ("SELECT p.name, p.age FROM person* p" "person" "p" nil)
                  ("SELECT p.name, p.age FROM person* AS p" "person" "p" nil)
                  ("SELECT p.name FROM public.person* p" "person" "p" "public")))
    (let* ((st (parse-sql (first spec)))
           (ref (stmt-select-from st)))
      (assert-true (table-ref-p ref) (format nil "table-ref: ~A" (first spec)))
      (assert-equal (table-ref-name ref) (second spec) (first spec))
      (assert-equal (table-ref-alias ref) (third spec) (first spec))
      (assert-equal (table-ref-schema ref) (fourth spec) (first spec))
      (assert-equal (table-ref-only-p ref) nil (first spec))))

  ;; table* with alias and column alias list: FROM parent* p(pid, pname)
  (let* ((st (parse-sql "SELECT pid, pname FROM parent* p(pid, pname)"))
         (fr (stmt-select-from st)))
    (assert-true (subquery-ref-p fr) "col-alias wrapper subquery-ref")
    (assert-equal (subquery-ref-alias fr) "p" "col-alias wrapper alias")
    (let* ((wq (subquery-ref-query fr))
           (inner (stmt-with-query wq))
           (ref (stmt-select-from inner)))
      (assert-true (stmt-with-p wq) "col-alias sentinel with")
      (assert-true (stmt-select-p inner) "inner select")
      (assert-true (table-ref-p ref) "inner table-ref")
      (assert-equal (table-ref-name ref) "parent" "inner table name")
      (assert-equal (table-ref-only-p ref) nil "inner only-p nil")))

  (format t "STAR_AST_OK~%"))
'''
        self.assertIn("STAR_AST_OK", _run_lisp(expr))

    def test_runtime_pg17_parity(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (unwind-protect
      (labels ((assert-equal (a b msg)
                 (unless (equal a b)
                   (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
        (execute-sql db "CREATE TABLE a(x int)")
        (execute-sql db "INSERT INTO a VALUES (1),(2)")
        (execute-sql db "CREATE TABLE b(x int)")
        (execute-sql db "INSERT INTO b VALUES (2),(3)")
        (execute-sql db "CREATE TABLE c(x int)")
        (execute-sql db "INSERT INTO c VALUES (3),(4)")
        (execute-sql db "CREATE TABLE d(x int)")
        (execute-sql db "INSERT INTO d VALUES (1),(4)")
        (execute-sql db "CREATE TABLE parent(id int, name text)")
        (execute-sql db "CREATE TABLE child(extra text) INHERITS (parent)")
        (execute-sql db "INSERT INTO parent VALUES (1, 'p')")
        (execute-sql db "INSERT INTO child VALUES (2, 'c', 'e')")

        ;; All expected results verified against live PostgreSQL 17.12
        (dolist (pair
                 '(("SELECT a.x, b.x, c.x FROM a LEFT JOIN b CROSS JOIN c ON (a.x = b.x) ORDER BY 1,2,3"
                    ((1 :sql-null :sql-null) (2 2 3) (2 2 4)))
                   ("SELECT a.x, b.x, c.x FROM a LEFT JOIN b CROSS JOIN c ON (a.x = c.x) ORDER BY 1,2,3"
                    ((1 :sql-null :sql-null) (2 :sql-null :sql-null)))
                   ("SELECT a.x, b.x, c.x FROM a LEFT JOIN b NATURAL JOIN c ON (a.x = b.x) ORDER BY 1,2,3"
                    ((1 :sql-null :sql-null) (2 :sql-null :sql-null)))
                   ("SELECT a.x, b.x, c.x FROM a CROSS JOIN b LEFT JOIN c ON (b.x = c.x) ORDER BY 1,2,3"
                    ((1 2 :sql-null) (1 3 3) (2 2 :sql-null) (2 3 3)))
                   ("SELECT a.x, b.x, c.x FROM a LEFT JOIN b LEFT JOIN c ON (b.x = c.x) ON (a.x = b.x) ORDER BY 1,2,3"
                    ((1 :sql-null :sql-null) (2 2 :sql-null)))
                   ("SELECT a.x, b.x, c.x FROM a LEFT JOIN b LEFT JOIN c ON (b.x = c.x) ON (a.x = c.x) ORDER BY 1,2,3"
                    ((1 :sql-null :sql-null) (2 :sql-null :sql-null)))
                   ("SELECT a.x, b.x, c.x, d.x FROM a LEFT JOIN b CROSS JOIN c LEFT JOIN d ON c.x=d.x ON a.x=b.x ORDER BY 1,2,3,4"
                    ((1 :sql-null :sql-null :sql-null) (2 2 3 :sql-null) (2 2 4 4)))
                   ("SELECT a.x, b.x, c.x, d.x FROM a LEFT JOIN b LEFT JOIN c ON (b.x=c.x) CROSS JOIN d ON (a.x=d.x) ORDER BY 1,2,3,4"
                    ((1 2 :sql-null 1) (1 3 3 1) (2 :sql-null :sql-null :sql-null)))
                   ("SELECT a.x, b.x, c.x, d.x FROM a LEFT JOIN b LEFT JOIN c ON (b.x=c.x) LEFT JOIN d ON (c.x=d.x) ON (a.x=d.x) ORDER BY 1,2,3,4"
                    ((1 :sql-null :sql-null :sql-null) (2 :sql-null :sql-null :sql-null)))
                   ("SELECT a.x, b.x, c.x, d.x FROM a LEFT JOIN b LEFT JOIN c ON (b.x=c.x) CROSS JOIN d ON (a.x=b.x) ORDER BY 1,2,3,4"
                    ((1 :sql-null :sql-null :sql-null) (2 2 :sql-null 1) (2 2 :sql-null 4)))
                   ("SELECT a.x, b.x, c.x FROM a LEFT JOIN b INNER JOIN c ON (b.x=c.x) ON (a.x=b.x) ORDER BY 1,2,3"
                    ((1 :sql-null :sql-null) (2 :sql-null :sql-null)))
                   ("SELECT a.x, b.x, c.x FROM a LEFT JOIN b LEFT JOIN c USING (x) ON a.x=b.x ORDER BY 1,2,3"
                    ((1 :sql-null :sql-null) (2 2 :sql-null)))
                   ("SELECT a.x, j.x FROM a LEFT JOIN b LEFT JOIN c USING (x) AS j ON a.x=j.x ORDER BY 1,2"
                    ((1 :sql-null) (2 2)))
                   ("SELECT a.x, b.x, c.x FROM a LEFT JOIN b JOIN c ON true ON true LIMIT 1"
                    ((1 2 3)))
                   ("SELECT count(*) FROM a LEFT JOIN b ON true CROSS JOIN c"
                    ((8)))
                   ("SELECT t1.x, t2.x, t3.x, t4.x, t5.x FROM a t1 LEFT JOIN (b t2 LEFT JOIN c t3 FULL JOIN d t4 ON false ON false) LEFT JOIN a t5 ON t2.x = t5.x ON t2.x = 1 ORDER BY 1,2,3,4,5"
                    ((1 :sql-null :sql-null :sql-null :sql-null) (2 :sql-null :sql-null :sql-null :sql-null)))
                   ;; parent* includes descendants; ONLY parent excludes them
                   ("SELECT id, name FROM parent* ORDER BY id"
                    ((1 "p") (2 "c")))
                   ("SELECT p.id, p.name FROM parent* p ORDER BY p.id"
                    ((1 "p") (2 "c")))
                   ("SELECT p.id, p.name FROM parent* AS p ORDER BY p.id"
                    ((1 "p") (2 "c")))
                   ("SELECT p.id, p.name FROM public.parent* p ORDER BY p.id"
                    ((1 "p") (2 "c")))
                   ("SELECT pid, pname FROM parent* p(pid, pname) ORDER BY pid"
                    ((1 "p") (2 "c")))
                   ("SELECT id, name FROM ONLY parent ORDER BY id"
                    ((1 "p")))))
          (assert-equal (result-rows (execute-sql db (first pair))) (second pair) (first pair)))

        (format t "RUNTIME_OK~%"))
    (close-db db)))
'''
        self.assertIn("RUNTIME_OK", _run_lisp(expr, package="asql.exec"))

    def test_wave60_regress_lines(self) -> None:
        if not os.path.exists(WAVE60_JSON):
            self.skipTest(f"{WAVE60_JSON} not present")
        if not os.path.isdir(REGRESS_SQL_DIR):
            self.skipTest(f"{REGRESS_SQL_DIR} not present")
        with open(WAVE60_JSON) as f:
            data = json.load(f)

        targets = []
        for s in data["suites"]:
            suite = s["suite"]
            for d in s.get("divergences", []):
                if d.get("bucket") != "SQLSTATE_DIFF":
                    continue
                pg_st = (d.get("pg") or {}).get("sqlstate")
                art = d.get("art") or {}
                art_st = art.get("sqlstate")
                msg = art.get("error_message") or ""
                if (pg_st, art_st) == ("42P01", "42601") and (
                    msg in (
                        'expected ";" or end of input (near "on")',
                        'EXPLAIN takes exactly one statement (near "on")',
                        'expected ")" (near "on")',
                        'expected ";" or end of input (near "*")',
                    )
                ):
                    ln = d["line"]
                    targets.append((f"{suite}:L{ln}", _load_full_regress_sql(suite, ln)))

        self.assertEqual(len(targets), 17, f"expected 17 wave60 cases, got {[t[0] for t in targets]}")

        forms = []
        for label, sql in targets:
            esc = _lisp_escape(sql)
            forms.append(
                f'(let ((code nil)) '
                f'(handler-case (execute-sql db "{esc}") '
                f'(asql.util:asql-error (e) (setq code (asql.util:asql-error-code e)))) '
                f'(unless (equal code "42P01") (error "EXPECTED-42P01 for {label}, got ~S" code)) '
                f'(incf c42))'
            )
        expr = (
            '(let ((db (open-db ":memory:")) (c42 0))\n'
            '  (unwind-protect (progn\n'
            + "\n".join(forms)
            + '\n    (format t "WAVE60_42P01=~D~%" c42))\n'
            '    (close-db db)))'
        )
        out = _run_lisp(expr, package="asql.exec")
        self.assertIn("WAVE60_42P01=17", out)

    def test_flag_off_and_sqlite_fail_closed(self) -> None:
        cases = [
            "SELECT * FROM a LEFT JOIN b LEFT JOIN c ON b.x = c.x ON a.x = b.x",
            "SELECT p.name FROM person* p",
            "SELECT * FROM parent*",
        ]
        pg_forms = []
        sq_forms = []
        for sql in cases:
            esc = _lisp_escape(sql)
            pg_forms.append(
                f'(let ((code nil)) '
                f'(handler-case (parse-sql "{esc}") (sql-syntax-error (e) (setq code (asql-error-code e)))) '
                f'(unless (equal code "42601") (error "FLAG-OFF {esc} expected 42601 got ~S" code)))'
            )
            sq_forms.append(
                f'(let ((code nil)) '
                f'(handler-case (parse-sql "{esc}") (sql-syntax-error (e) (setq code (asql-error-code e)))) '
                f'(unless (equal code "42601") (error "SQLITE {esc} expected 42601 got ~S" code)))'
            )
        pg_expr = '(let ((*pg-enable-next-ast* nil))\n' + "\n".join(pg_forms) + '\n(format t "FLAG_OFF_OK~%"))'
        sq_expr = "(progn\n" + "\n".join(sq_forms) + '\n(format t "SQLITE_OK~%"))'
        self.assertIn("FLAG_OFF_OK", _run_lisp(pg_expr, dialect="pg"))
        self.assertIn("SQLITE_OK", _run_lisp(sq_expr, dialect="sqlite"))

    def test_invalid_syntax_42601(self) -> None:
        bad = [
            "SELECT * FROM a LEFT JOIN b JOIN c ON true",
            "SELECT * FROM a LEFT JOIN b",
            "SELECT * FROM a INNER JOIN b",
            "SELECT * FROM a JOIN b, c",
            "SELECT * FROM a CROSS JOIN b ON true",
            "SELECT * FROM a CROSS JOIN b USING (x)",
            "SELECT * FROM a NATURAL JOIN b ON true",
            "SELECT * FROM a NATURAL JOIN b USING (x)",
            "SELECT * FROM a LEFT JOIN b LEFT JOIN c ON true ON true ON true",
            "SELECT * FROM a LEFT JOIN b ON true LEFT JOIN c ON true ON true",
            "SELECT * FROM a LEFT JOIN b USING (x) LEFT JOIN c ON true ON true",
            "SELECT * FROM a LEFT JOIN b CROSS JOIN c ON true ON true",
            "SELECT * FROM a LEFT JOIN b NATURAL JOIN c ON true ON true",
            "SELECT * FROM a LEFT JOIN (b) LEFT JOIN c ON true ON true",
            "SELECT * FROM ONLY parent* p",
            "SELECT * FROM parent* * p",
            "SELECT * FROM (SELECT 1) * s",
            "SELECT * FROM parent* (id, name)",
            "SELECT * FROM generate_series(1,2)*",
            "SELECT * FROM generate_series*(1,2)",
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
