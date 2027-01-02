#!/usr/bin/env python3
"""Wave 42 S208 tests: PostgreSQL STAR-EXPR evaluation/comparison and
TABLEOID system column resolution in src/exec/operators.lisp.

Note: SUBSTRING(... SIMILAR ...) and SIMILAR TO are blocked upstream in
src/sql/parser.lisp (lines 2509-2514 and 1241-1250), so S208 targets the
highest-ROI remaining operators.lisp fixes:
1. STAR-EXPR (`alias.*`) in eval-expr, eval-row-or-scalar, row comparisons
   (`=`, `!=`), `IS [NOT] NULL`, `IS [NOT] DISTINCT FROM`, and splicing inside
   `ROW(x.*, ...)`.
2. PostgreSQL `tableoid` system column resolution in `resolve-column`
   returning deterministic `pg-class-oid` (castable to `regclass`).
3. SQLite dialect parity (`ASQL_DIALECT=sqlite`): neither feature is enabled
   in `:sqlite` mode.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def _run_sql(statements: list[str], dialect: str = "pg") -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    stmts_lisp = "\n".join(
        f"""
(handler-case
    (let ((res (exec-statement db (asql.sql:parse-sql {_lisp_str(s)}) nil)))
      (format t "OK|{i}|~S~%"
              (when (and (typep res 'asql.exec::exec-result)
                         (asql.exec::exec-result-rows res))
                (mapcar (lambda (r) (coerce r 'list))
                        (asql.exec::exec-result-rows res)))))
  (asql-error (e)
    (format t "ERR|{i}|~A|~A~%" (asql-error-code e) (asql-error-message e))))"""
        for i, s in enumerate(statements)
    )
    driver = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'      (db (open-db ":memory:")))\n'
        f'  (unwind-protect\n'
        f'       (progn\n{stmts_lisp}\n       )\n'
        f'    (close-db db)))\n'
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
        if res.returncode != 0:
            raise AssertionError(f"arterial exited {res.returncode}: {res.stderr}")
        return res.stdout
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)


def _parse_lines(out: str) -> dict[int, str]:
    parsed: dict[int, str] = {}
    for line in out.splitlines():
        if line.startswith("OK|") or line.startswith("ERR|"):
            parts = line.split("|", 2)
            parsed[int(parts[1])] = line
    return parsed


class TestWave42S208Ops(unittest.TestCase):
    def test_star_expr_on_conflict_and_text(self) -> None:
        stmts = [
            "CREATE TABLE ic (k int PRIMARY KEY, fruit text)",
            "INSERT INTO ic VALUES (23, 'Jackfruit')",
            "INSERT INTO ic AS i VALUES (23, 'Jackfruit') ON CONFLICT (k) DO UPDATE SET fruit = excluded.fruit WHERE i.* != excluded.* RETURNING *",
            "INSERT INTO ic AS i VALUES (23, 'Jackfruit') ON CONFLICT (k) DO UPDATE SET fruit = excluded.fruit WHERE i.* = excluded.* RETURNING *",
            "INSERT INTO ic AS i VALUES (23, 'Avocado') ON CONFLICT (k) DO UPDATE SET fruit = excluded.*::text RETURNING *",
        ]
        res = _parse_lines(_run_sql(stmts, dialect="pg"))
        self.assertEqual(res[2], "OK|2|NIL")
        self.assertEqual(res[3], 'OK|3|((23 "Jackfruit"))')
        self.assertEqual(res[4], 'OK|4|((23 "(23,Avocado)"))')

    def test_star_expr_row_splice_and_subselect(self) -> None:
        stmts = [
            "CREATE TABLE va (x int)",
            "INSERT INTO va VALUES (42)",
            "SELECT (SELECT (a.*)::text) FROM va a",
            "SELECT ROW(a.*, 99)::text FROM va a",
            "SELECT a.* IS NULL, a.* IS NOT NULL FROM va a",
        ]
        res = _parse_lines(_run_sql(stmts, dialect="pg"))
        self.assertEqual(res[2], 'OK|2|(("(42)"))')
        self.assertEqual(res[3], 'OK|3|(("(42,99)"))')
        self.assertEqual(res[4], "OK|4|((0 1))")

    def test_tableoid_pg(self) -> None:
        stmts = [
            "CREATE TABLE t_oid (id int, name text)",
            "INSERT INTO t_oid VALUES (1, 'a')",
            "SELECT tableoid::regclass::text, id, name FROM t_oid",
            "SELECT t_oid.tableoid::regclass::text, t_oid.id FROM t_oid",
            "SELECT tableoid > 0 FROM t_oid",
            "SELECT t.tableoid > 0 FROM t_oid t",
        ]
        res = _parse_lines(_run_sql(stmts, dialect="pg"))
        self.assertEqual(res[2], 'OK|2|(("t_oid" 1 "a"))')
        self.assertEqual(res[3], 'OK|3|(("t_oid" 1))')
        self.assertEqual(res[4], "OK|4|((1))")
        self.assertEqual(res[5], "OK|5|((1))")

    def test_sqlite_dialect_parity(self) -> None:
        stmts = [
            "CREATE TABLE sq (id int)",
            "INSERT INTO sq VALUES (1)",
            "SELECT tableoid FROM sq",
        ]
        res = _parse_lines(_run_sql(stmts, dialect="sqlite"))
        self.assertTrue(res[2].startswith("ERR|2|42703|"), res[2])


if __name__ == "__main__":
    unittest.main()
