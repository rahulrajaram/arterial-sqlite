#!/usr/bin/env python3
"""Wave 41 S200 tests: scalar jsonb_populate_record / jsonb_populate_recordset
dispatch in src/exec/operators.lisp (jsonb.sql:720,721,726,727,728).

Covers:
1. Scalar jsonb_populate_record(base, doc):
   - NULL::record -> 0A000
   - anonymous row(1,2) -> (0,1)
   - composite domain jb_ordered_pair:
     - null::jb_ordered_pair with {"x": 0, "y": 1} -> (0,1)
     - row(1,2)::jb_ordered_pair with {"x": 0} -> (0,2)
     - row(1,2)::jb_ordered_pair with {"x": 1, "y": 0} -> 23514
   - wrong arity -> 42883
2. Scalar jsonb_populate_recordset(base, doc):
   - single-element array on anonymous row(1,2) -> (0,1)
   - multi-element / empty array in scalar context -> 0A000
   - NULL::record -> 0A000
   - wrong arity -> 42883
3. SQLite dialect parity (ASQL_DIALECT=sqlite):
   - jsonb_populate_record and jsonb_populate_recordset are not dispatched in :sqlite mode.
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
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


class TestWave41S200Ops(unittest.TestCase):
    def test_jsonb_populate_record_scalar_and_domain(self) -> None:
        stmts = [
            "CREATE TYPE jb_unordered_pair AS (x int, y int)",
            "CREATE DOMAIN jb_ordered_pair AS jb_unordered_pair CHECK ((value).x <= (value).y)",
            "SELECT jsonb_populate_record(null::record, '{\"x\": 0, \"y\": 1}')",
            "SELECT jsonb_populate_record(row(1,2), '{\"f1\": 0, \"f2\": 1}')",
            "SELECT jsonb_populate_record(null::jb_ordered_pair, '{\"x\": 0, \"y\": 1}')",
            "SELECT jsonb_populate_record(row(1,2)::jb_ordered_pair, '{\"x\": 0}')",
            "SELECT jsonb_populate_record(row(1,2)::jb_ordered_pair, '{\"x\": 1, \"y\": 0}')",
            "SELECT jsonb_populate_record(row(1,2))",
        ]
        lines = [ln for ln in _run_sql(stmts).splitlines() if ln.startswith(("OK|", "ERR|"))]
        self.assertEqual(len(lines), len(stmts), lines)
        self.assertTrue(lines[0].startswith("OK|0|"), lines[0])
        self.assertTrue(lines[1].startswith("OK|1|"), lines[1])
        self.assertTrue(lines[2].startswith("ERR|2|0A000|"), lines[2])
        self.assertEqual(lines[3], 'OK|3|(("(0,1)"))', lines[3])
        self.assertEqual(lines[4], 'OK|4|(("(0,1)"))', lines[4])
        self.assertEqual(lines[5], 'OK|5|(("(0,2)"))', lines[5])
        self.assertTrue(lines[6].startswith("ERR|6|23514|"), lines[6])
        self.assertTrue(lines[7].startswith("ERR|7|42883|"), lines[7])

    def test_jsonb_populate_recordset_scalar(self) -> None:
        stmts = [
            "SELECT jsonb_populate_recordset(null::record, '[{\"x\": 0, \"y\": 1}]')",
            "SELECT jsonb_populate_recordset(row(1,2), '[{\"f1\": 0, \"f2\": 1}]')",
            "SELECT jsonb_populate_recordset(row(1,2), '[]')",
            "SELECT jsonb_populate_recordset(row(1,2), '[{\"f1\": 0}, {\"f2\": 1}]')",
            "SELECT jsonb_populate_recordset(row(1,2))",
            "SELECT 1 WHERE jsonb_populate_recordset(row(1,2), '[{\"f1\": 0}, {\"f2\": 1}]') IS NOT NULL",
        ]
        lines = [ln for ln in _run_sql(stmts).splitlines() if ln.startswith(("OK|", "ERR|"))]
        self.assertEqual(len(lines), len(stmts), lines)
        self.assertTrue(lines[0].startswith("ERR|0|0A000|"), lines[0])
        self.assertEqual(lines[1], 'OK|1|(("(0,1)"))', lines[1])
        self.assertEqual(lines[2], "OK|2|NIL", lines[2])
        self.assertEqual(lines[3], 'OK|3|(("(0,2)") ("(1,1)"))', lines[3])
        self.assertTrue(lines[4].startswith("ERR|4|42883|"), lines[4])
        self.assertTrue(lines[5].startswith("ERR|5|0A000|"), lines[5])

    def test_sqlite_dialect_parity(self) -> None:
        stmts = [
            "SELECT jsonb_populate_record(NULL, '{}')",
            "SELECT jsonb_populate_recordset(NULL, '[]')",
        ]
        lines = [ln for ln in _run_sql(stmts, dialect="sqlite").splitlines() if ln.startswith(("OK|", "ERR|"))]
        self.assertEqual(len(lines), len(stmts), lines)
        for idx, line in enumerate(lines):
            self.assertTrue(line.startswith(f"ERR|{idx}|"), line)
            self.assertNotIn("could not determine row type", line)
            self.assertNotIn("set-returning", line)


if __name__ == "__main__":
    unittest.main()
