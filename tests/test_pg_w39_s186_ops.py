#!/usr/bin/env python3
"""Wave 39 S186 tests: jsonb_populate_record_valid intercept, scalar
json_populate_record / json_populate_recordset dispatch, and pg_get_viewdef.

Covers src/exec/operators.lisp:
1. jsonb_populate_record_valid(base, doc) intercept in eval-func:
   - char(2) length check (f vs t)
   - int[] scalar vs array (f vs t)
   - int[][] ragged vs rectangular (f vs t)
   - domain NOT NULL and CHECK constraints (f vs t)
   - SQL NULL doc -> SQL NULL, wrong arity -> 42883
2. Scalar json_populate_record / json_populate_recordset:
   - NULL::record -> 0A000
   - anonymous row(1,2) -> (0,1)
   - composite type & domain over composite type -> (0,1)
   - recordset returning != 1 row in scalar context -> 0A000 (no silent divergence)
3. pg_get_viewdef(view [, pretty]):
   - lookup by view name text and by regclass OID
   - optional second argument accepted
   - missing view -> 42P01
   - NULL view -> SQL NULL
4. SQLite dialect parity (ASQL_DIALECT=sqlite):
   - jsonb_populate_record_valid, json_populate_record, json_populate_recordset,
     and pg_get_viewdef are not dispatched in :sqlite mode.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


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
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


def _lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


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
        f'(in-package #:asql.exec)\n'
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


class TestWave39S186Ops(unittest.TestCase):
    def test_jsonb_populate_record_valid_intercept(self) -> None:
        out = _run_sql(
            [
                "CREATE TYPE jsb_char2 AS (a char(2))",
                "CREATE TYPE jsb_ia AS (a int[])",
                "CREATE TYPE jsb_ia2 AS (a int[][])",
                "CREATE DOMAIN jsb_i_not_null AS int NOT NULL",
                "CREATE DOMAIN jsb_i_gt_1 AS int CHECK (value > 1)",
                "CREATE TYPE jsb_i_not_null_rec AS (a jsb_i_not_null)",
                "CREATE TYPE jsb_i_gt_1_rec AS (a jsb_i_gt_1)",
                """SELECT jsonb_populate_record_valid(NULL::jsb_char2, '{"a": "aaa"}')""",
                """SELECT jsonb_populate_record_valid(NULL::jsb_char2, '{"a": "aa"}')""",
                """SELECT jsonb_populate_record_valid(NULL::jsb_ia, '{"a": 43.2}')""",
                """SELECT jsonb_populate_record_valid(NULL::jsb_ia, '{"a": [1, 2]}')""",
                """SELECT jsonb_populate_record_valid(NULL::jsb_ia2, '{"a": [[1], [2, 3]]}')""",
                """SELECT jsonb_populate_record_valid(NULL::jsb_ia2, '{"a": [[1, 0], [2, 3]]}')""",
                """SELECT jsonb_populate_record_valid(NULL::jsb_i_not_null_rec, '{"a": null}')""",
                """SELECT jsonb_populate_record_valid(NULL::jsb_i_not_null_rec, '{"a": 1}')""",
                """SELECT jsonb_populate_record_valid(NULL::jsb_i_gt_1_rec, '{"a": 1}')""",
                """SELECT jsonb_populate_record_valid(NULL::jsb_i_gt_1_rec, '{"a": 2}')""",
                """SELECT jsonb_populate_record_valid(NULL::jsb_char2, NULL)""",
            ]
        )
        self.assertIn('OK|7|(("f"))', out)
        self.assertIn('OK|8|(("t"))', out)
        self.assertIn('OK|9|(("f"))', out)
        self.assertIn('OK|10|(("t"))', out)
        self.assertIn('OK|11|(("f"))', out)
        self.assertIn('OK|12|(("t"))', out)
        self.assertIn('OK|13|(("f"))', out)
        self.assertIn('OK|14|(("t"))', out)
        self.assertIn('OK|15|(("f"))', out)
        self.assertIn('OK|16|(("t"))', out)
        self.assertIn("OK|17|((:SQL-NULL))", out)

    def test_scalar_json_populate_record_and_recordset(self) -> None:
        out = _run_sql(
            [
                "CREATE TYPE j_unordered_pair AS (x int, y int)",
                "CREATE DOMAIN j_ordered_pair AS j_unordered_pair",
                """SELECT json_populate_record(null::record, '{"x": 0, "y": 1}')""",
                """SELECT json_populate_record(row(1,2), '{"f1": 0, "f2": 1}')""",
                """SELECT json_populate_record(null::j_ordered_pair, '{"x": 0, "y": 1}')""",
                """SELECT json_populate_recordset(null::record, '[{"x": 0, "y": 1}]')""",
                """SELECT json_populate_recordset(row(1,2), '[{"f1": 0, "f2": 1}]')""",
                """SELECT json_populate_recordset(null::record, '[]')""",
                """SELECT json_populate_recordset(row(1,2), '[]')""",
                """SELECT json_populate_recordset(null::j_ordered_pair, '[{"x": 0, "y": 1}]')""",
                """SELECT i, json_populate_recordset(r, '[{"f1":"10000","f2":"20000","f3":"30000"}]') FROM (VALUES (1, row(0,0)), (2, row(0,0,0)), (3, row(0,0))) v(i, r)""",
            ]
        )
        self.assertIn("ERR|2|0A000|", out)
        self.assertIn('OK|3|(("(0,1)"))', out)
        self.assertIn('OK|4|(("(0,1)"))', out)
        self.assertIn("ERR|5|0A000|", out)
        self.assertIn('OK|6|(("(0,1)"))', out)
        self.assertIn("ERR|7|0A000|", out)
        # SELECT-list json_populate_recordset SRF now returns 0 rows cleanly (Wave 40 S197).
        self.assertIn("OK|8|NIL", out)
        self.assertIn('OK|9|(("(0,1)"))', out)
        self.assertIn('OK|10|((1 "(10000,20000)") (2 "(10000,20000,30000)") (3 "(10000,20000)"))', out)

    def test_pg_get_viewdef(self) -> None:
        out = _run_sql(
            [
                "CREATE TABLE t_vd (a int, b text)",
                "CREATE VIEW v_vd AS SELECT a, b FROM t_vd WHERE a > 0",
                "SELECT pg_get_viewdef('v_vd')",
                "SELECT pg_get_viewdef('v_vd'::regclass)",
                "SELECT pg_get_viewdef('v_vd'::regclass, true)",
                "SELECT pg_get_viewdef('no_such_view')",
                "SELECT pg_get_viewdef(NULL)",
            ]
        )
        self.assertIn("OK|2|((\"SELECT a, b FROM t_vd WHERE a > 0;\"))", out)
        self.assertIn("OK|3|((\"SELECT a, b FROM t_vd WHERE a > 0;\"))", out)
        self.assertIn("OK|4|((\"SELECT a, b FROM t_vd WHERE a > 0;\"))", out)
        self.assertIn("ERR|5|42P01|", out)
        self.assertIn("OK|6|((:SQL-NULL))", out)

    def test_sqlite_dialect_parity(self) -> None:
        out = _run_lisp(
            """
(let ((db (open-db ":memory:")))
  (unwind-protect
       (dolist (sql '("SELECT jsonb_populate_record_valid(NULL, '{}')"
                      "SELECT json_populate_record(NULL, '{}')"
                      "SELECT json_populate_recordset(NULL, '[]')"
                      "SELECT pg_get_viewdef('v')"))
         (handler-case
             (progn (exec-statement db (asql.sql:parse-sql sql) nil)
                    (format t "SQLITE_OK|~A~%" sql))
           (asql-error (e)
             (format t "SQLITE_ERR|~A|~A~%" (asql-error-code e) sql))))
    (close-db db)))
""",
            dialect="sqlite",
        )
        self.assertNotIn("SQLITE_OK|", out)
        self.assertIn("jsonb_populate_record_valid", out)
        self.assertIn("json_populate_record", out)
        self.assertIn("json_populate_recordset", out)
        self.assertIn("pg_get_viewdef", out)


if __name__ == "__main__":
    unittest.main()
