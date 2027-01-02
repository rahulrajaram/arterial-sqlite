#!/usr/bin/env python3
"""Wave 40 S196 tests: booleq, boolne, nextval/currval/lastval,
pg_relation_size, and pg_constraint conislocal/coninhcount columns.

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


def _lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def _run_sql(statements: list[str], dialect: str = "pg") -> list[tuple[str, ...]]:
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
    finally:
        try:
            os.unlink(tf_path)
        except OSError:
            pass
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    out: list[tuple[str, ...]] = []
    for line in res.stdout.splitlines():
        if line.startswith(("OK|", "ERR|")):
            out.append(tuple(line.split("|", 3)))
    return out


class TestW40S196Ops(unittest.TestCase):
    def test_booleq_and_boolne(self) -> None:
        rows = _run_sql([
            "SELECT booleq(true, true)",
            "SELECT booleq(true, false)",
            "SELECT booleq(false, false)",
            "SELECT boolne(true, false)",
            "SELECT boolne(true, true)",
            "SELECT boolne(false, false)",
            "SELECT booleq(NULL, true)",
            "SELECT boolne(true, NULL)",
            "SELECT booleq('true', 't')",
            "SELECT boolne('yes', 'off')",
            "SELECT booleq('bogus', true)",
            "SELECT booleq(true)",
        ])
        self.assertEqual(rows[0][0], "OK")
        self.assertEqual(rows[0][2], "((1))")
        self.assertEqual(rows[1][2], "((0))")
        self.assertEqual(rows[2][2], "((1))")
        self.assertEqual(rows[3][2], "((1))")
        self.assertEqual(rows[4][2], "((0))")
        self.assertEqual(rows[5][2], "((0))")
        self.assertEqual(rows[6][2], "((:SQL-NULL))")
        self.assertEqual(rows[7][2], "((:SQL-NULL))")
        self.assertEqual(rows[8][2], "((1))")
        self.assertEqual(rows[9][2], "((1))")
        self.assertEqual((rows[10][0], rows[10][2]), ("ERR", "22P02"))
        self.assertEqual(rows[11][0], "ERR")

    def test_sequence_functions_honest_pg_errors(self) -> None:
        rows = _run_sql([
            "SELECT nextval('missing_seq')",
            "SELECT currval('missing_seq')",
            "SELECT nextval(NULL)",
            "SELECT currval(NULL)",
            "SELECT nextval()",
            "SELECT nextval('a', 'b')",
            "SELECT lastval()",
            "SELECT lastval(1)",
        ])
        self.assertEqual((rows[0][0], rows[0][2]), ("ERR", "42P01"))
        self.assertIn('relation "missing_seq" does not exist', rows[0][3])
        self.assertEqual((rows[1][0], rows[1][2]), ("ERR", "42P01"))
        self.assertEqual(rows[2][0], "OK")
        self.assertEqual(rows[2][2], "((:SQL-NULL))")
        self.assertEqual(rows[3][0], "OK")
        self.assertEqual(rows[3][2], "((:SQL-NULL))")
        self.assertEqual((rows[4][0], rows[4][2]), ("ERR", "42883"))
        self.assertEqual((rows[5][0], rows[5][2]), ("ERR", "42883"))
        self.assertEqual((rows[6][0], rows[6][2]), ("ERR", "55000"))
        self.assertEqual((rows[7][0], rows[7][2]), ("ERR", "42883"))

    def test_pg_relation_size(self) -> None:
        rows = _run_sql([
            "CREATE TABLE sz_t (id int)",
            "SELECT pg_relation_size(0)",
            "SELECT pg_relation_size('missing_tbl')",
            "SELECT pg_relation_size(NULL)",
            "SELECT pg_relation_size('sz_t')",
            "INSERT INTO sz_t VALUES (1)",
            "SELECT pg_relation_size('sz_t')",
            "SELECT pg_relation_size('sz_t', 'main')",
            "SELECT pg_relation_size()",
        ])
        self.assertEqual(rows[0][0], "OK")
        self.assertEqual(rows[1][2], "((:SQL-NULL))")
        self.assertEqual(rows[2][2], "((:SQL-NULL))")
        self.assertEqual(rows[3][2], "((:SQL-NULL))")
        self.assertEqual(rows[4][2], "((0))")
        self.assertEqual(rows[5][0], "OK")
        self.assertEqual(rows[6][2], "((8192))")
        self.assertEqual(rows[7][2], "((8192))")
        self.assertEqual((rows[8][0], rows[8][2]), ("ERR", "42883"))

    def test_pg_constraint_conislocal_coninhcount(self) -> None:
        rows = _run_sql([
            "SELECT conname, conparentid, conislocal, coninhcount FROM pg_constraint",
        ])
        self.assertEqual(rows[0][0], "OK")
        self.assertEqual(rows[0][2], "NIL")

    def test_sqlite_dialect_parity(self) -> None:
        rows = _run_sql([
            "SELECT booleq(1, 1)",
            "SELECT boolne(1, 0)",
            "SELECT nextval('s')",
            "SELECT currval('s')",
            "SELECT lastval()",
            "SELECT pg_relation_size('t')",
        ], dialect="sqlite")
        for r in rows:
            self.assertEqual(r[0], "ERR")
            self.assertIn("no such function", r[3])


if __name__ == "__main__":
    unittest.main()
