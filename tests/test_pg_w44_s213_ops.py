#!/usr/bin/env python3
"""Wave 44 S213 tests: PG 17.12 subscripted UPDATE array assignment helpers.

Covers src/exec/operators.lisp:
1. `__asql_pg_array_sub_set(arr, val, idx1 [, idx2 ...])`:
   - 1D/ND element updates with PG 17.12 out-of-bounds NULL extension
     (above upper bound and below lower bound with [lb:ub]= prefix)
   - NULL and empty `{}` target arrays
   - NULL RHS element assignment
   - SQLSTATEs: 22004 (NULL subscript), 2202E (dim mismatch), 42883 (arity),
     54000 (>6 dims or array size > 134217727)
2. `__asql_pg_array_slice_set(arr, val, lo, hi)`:
   - In-bounds replacement, omitted lo/hi/both (NULL), upper/lower/both
     out-of-bounds extension with NULL gaps
   - Explicit bounds on NULL / `{}` target, NULL RHS no-op
   - 2D slice update along dimension 1
   - SQLSTATEs: 2202E (missing bounds on NULL/empty, inverted bounds,
     source array too small), 42883 (arity), 54000 (array size overflow)
3. Verification of `__asql_pg_jsonb_sub_set` on remaining jsonb.sql
   subscript UPDATE patterns from /fast/tmp/wave43-v2.json.
4. SQLite dialect parity (`ASQL_DIALECT=sqlite`): both helpers are rejected.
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
    exec_forms = "\n".join(
        f"""
        (handler-case
            (let ((res (exec-statement db (asql.sql:parse-sql {_lisp_str(stmt)}) nil)))
              (let ((rows (and (typep res 'asql.exec::exec-result)
                               (asql.exec::exec-result-rows res))))
                (if rows
                    (dolist (r rows)
                      (format t "ROW|~{{~A~^|~}}~%"
                              (map 'list (lambda (v)
                                           (if (sql-null-p v) "<NULL>" v))
                                   r)))
                    (format t "OK~%"))))
          (sql-runtime-error (e)
            (format t "ERR|~A|~A~%"
                    (asql-error-code e)
                    (asql-error-message e)))
          (asql-error (e)
            (format t "ERR|~A|~A~%"
                    (asql-error-code e)
                    (asql-error-message e)))
          (error (e)
            (format t "ERR|CL|~A~%" e)))"""
        for stmt in statements
    )
    driver = (
        f'(load {_lisp_str(LOAD_LISP)} :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'      (db (open-db ":memory:")))\n'
        f'  (unwind-protect\n'
        f'      (progn {exec_forms})\n'
        f'    (close-db db)))\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
    finally:
        try:
            os.unlink(path)
        except OSError:
            pass
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout.strip()


def _run_jsonb_lisp(expr: str, dialect: str = "pg") -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    driver = (
        f'(load {_lisp_str(LOAD_LISP)} :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym}))\n'
        f'  {expr})\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
    finally:
        try:
            os.unlink(path)
        except OSError:
            pass
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout.strip()


class TestPgArraySubSet(unittest.TestCase):
    def test_1d_update_and_extension_chain(self) -> None:
        # Mirrors PG 17.12 arrays.sql lines 201-209.
        out = _run_sql([
            "SELECT __asql_pg_array_sub_set('{1,2,NULL,4}', 22, 2)",
            "SELECT __asql_pg_array_sub_set('{1,22,NULL,4}', 5, 5)",
            "SELECT __asql_pg_array_sub_set('{1,22,NULL,4,5}', 8, 8)",
            "SELECT __asql_pg_array_sub_set('{1,22,NULL,4,5,NULL,NULL,8}', 0, 0)",
            "SELECT __asql_pg_array_sub_set('[0:8]={0,1,22,NULL,4,5,NULL,NULL,8}', -3, -3)",
        ])
        self.assertEqual(
            out.splitlines(),
            [
                "ROW|{1,22,NULL,4}",
                "ROW|{1,22,NULL,4,5}",
                "ROW|{1,22,NULL,4,5,NULL,NULL,8}",
                "ROW|[0:8]={0,1,22,NULL,4,5,NULL,NULL,8}",
                "ROW|[-3:8]={-3,NULL,NULL,0,1,22,NULL,4,5,NULL,NULL,8}",
            ],
        )

    def test_null_empty_and_null_val(self) -> None:
        out = _run_sql([
            "SELECT __asql_pg_array_sub_set(NULL, 42, 1)",
            "SELECT __asql_pg_array_sub_set(NULL, 42, 3)",
            "SELECT __asql_pg_array_sub_set(NULL, 42, 0)",
            "SELECT __asql_pg_array_sub_set('{}', 42, 1)",
            "SELECT __asql_pg_array_sub_set('{}', 42, -2)",
            "SELECT __asql_pg_array_sub_set(NULL, NULL, 1)",
            "SELECT __asql_pg_array_sub_set(NULL, NULL, 3)",
            "SELECT __asql_pg_array_sub_set('{1,2}', NULL, 4)",
            "SELECT __asql_pg_array_sub_set('{1,2,3}', NULL, 2)",
        ])
        self.assertEqual(
            out.splitlines(),
            [
                "ROW|{42}",
                "ROW|[3:3]={42}",
                "ROW|[0:0]={42}",
                "ROW|{42}",
                "ROW|[-2:-2]={42}",
                "ROW|{NULL}",
                "ROW|[3:3]={NULL}",
                "ROW|{1,2,NULL,NULL}",
                "ROW|{1,NULL,3}",
            ],
        )

    def test_nd_update_and_extension(self) -> None:
        out = _run_sql([
            "SELECT __asql_pg_array_sub_set('{{1,2},{3,4}}', 99, 1, 2)",
            "SELECT __asql_pg_array_sub_set('{{1,2},{3,4}}', 99, 3, 3)",
            "SELECT __asql_pg_array_sub_set('{{1,2},{3,4}}', 9, 0, 1)",
            "SELECT __asql_pg_array_sub_set(NULL, 7, 1, 1)",
            "SELECT __asql_pg_array_sub_set('{}', 7, 2, 3)",
        ])
        self.assertEqual(
            out.splitlines(),
            [
                "ROW|{{1,99},{3,4}}",
                "ROW|{{1,2,NULL},{3,4,NULL},{NULL,NULL,99}}",
                "ROW|[0:2][1:2]={{9,NULL},{1,2},{3,4}}",
                "ROW|{{7}}",
                "ROW|[2:2][3:3]={{7}}",
            ],
        )

    def test_sub_set_errors(self) -> None:
        out = _run_sql([
            "SELECT __asql_pg_array_sub_set('{1,2}', 9, NULL)",
            "SELECT __asql_pg_array_sub_set('{1,2}', 9)",
            "SELECT __asql_pg_array_sub_set('{1,2}', 9, 1, 2)",
            "SELECT __asql_pg_array_sub_set('{1,2}', 9, 2147483647)",
            "SELECT __asql_pg_array_sub_set(NULL, 1, 1, 1, 1, 1, 1, 1, 1)",
        ])
        lines = out.splitlines()
        self.assertTrue(lines[0].startswith("ERR|22004|array subscript in assignment must not be null"), lines[0])
        self.assertTrue(lines[1].startswith("ERR|42883|"), lines[1])
        self.assertTrue(lines[2].startswith("ERR|2202E|"), lines[2])
        self.assertTrue(lines[3].startswith("ERR|54000|array size exceeds the maximum allowed (134217727)"), lines[3])
        self.assertTrue(lines[4].startswith("ERR|54000|number of array dimensions"), lines[4])


class TestPgArraySliceSet(unittest.TestCase):
    def test_slice_replace_and_omitted_bounds(self) -> None:
        # Mirrors PG 17.12 arrays.sql lines 84, 164-169.
        out = _run_sql([
            "SELECT __asql_pg_array_slice_set('{1,2,3,4}', '{16,25}', 1, 2)",
            "SELECT __asql_pg_array_slice_set('{1,2,3,4,5}', '{11,12,13}', NULL, 3)",
            "SELECT __asql_pg_array_slice_set('{11,12,13,4,5}', '{23,24,25}', 3, NULL)",
            "SELECT __asql_pg_array_slice_set('{11,12,23,24,25}', '{1,2,3,4,5}', NULL, NULL)",
            "SELECT __asql_pg_array_slice_set('[0:4]={1,2,3,4,5}', '{11,12,13}', NULL, 2)",
        ])
        self.assertEqual(
            out.splitlines(),
            [
                "ROW|{16,25,3,4}",
                "ROW|{11,12,13,4,5}",
                "ROW|{11,12,23,24,25}",
                "ROW|{1,2,3,4,5}",
                "ROW|[0:4]={11,12,13,4,5}",
            ],
        )

    def test_slice_extension_and_gaps(self) -> None:
        # Mirrors PG 17.12 arrays.sql lines 211-228.
        out = _run_sql([
            "SELECT __asql_pg_array_slice_set('{1,2,NULL,4}', '{0,1,2,NULL,4,5}', 0, 5)",
            "SELECT __asql_pg_array_slice_set('{1,2,3,4}', '{18,NULL,20}', 8, 10)",
            "SELECT __asql_pg_array_slice_set('{1,2,3,4}', '{-15,-14}', -5, -4)",
            "SELECT __asql_pg_array_slice_set(NULL, '{10,20}', 1, 2)",
            "SELECT __asql_pg_array_slice_set('{}', '{10,20}', 3, 4)",
            "SELECT __asql_pg_array_slice_set('{1,2,3}', NULL, 1, 2)",
        ])
        self.assertEqual(
            out.splitlines(),
            [
                "ROW|[0:5]={0,1,2,NULL,4,5}",
                "ROW|{1,2,3,4,NULL,NULL,NULL,18,NULL,20}",
                "ROW|[-5:4]={-15,-14,NULL,NULL,NULL,NULL,1,2,3,4}",
                "ROW|{10,20}",
                "ROW|[3:4]={10,20}",
                "ROW|{1,2,3}",
            ],
        )

    def test_slice_2d(self) -> None:
        # Includes multi-dim (lo1, hi1, lo2, hi2, ...) matching S212 parser output
        # and PG 17.12 arrays.sql lines 88, 164, 167.
        out = _run_sql([
            "SELECT __asql_pg_array_slice_set('{{1,2},{3,4}}', '{{10,20}}', 1, 1)",
            "SELECT __asql_pg_array_slice_set('{{1,2},{3,4}}', '{{7,8}}', 4, 4)",
            "SELECT __asql_pg_array_slice_set('{{{1,2},{3,4}}}', '{113,117}', 1, 1, 1, 1, 1, 2)",
            "SELECT __asql_pg_array_slice_set('{{{113,117},{3,4}}}', '{142,147}', 1, 1, 1, 2, 2, 2)",
            "SELECT __asql_pg_array_slice_set('{{1,2,3},{4,5,6},{7,8,9}}', '{{11,12},{14,15}}', NULL, 2, NULL, 2)",
            "SELECT __asql_pg_array_slice_set('{{11,12,3},{14,15,6},{7,8,9}}', '{{25,26},{28,29}}', 2, NULL, 2, NULL)",
        ])
        self.assertEqual(
            out.splitlines(),
            [
                "ROW|{{10,20},{3,4}}",
                "ROW|{{1,2},{3,4},{NULL,NULL},{7,8}}",
                "ROW|{{{113,117},{3,4}}}",
                "ROW|{{{113,142},{3,147}}}",
                "ROW|{{11,12,3},{14,15,6},{7,8,9}}",
                "ROW|{{11,12,3},{14,25,26},{7,28,29}}",
            ],
        )

    def test_slice_errors(self) -> None:
        out = _run_sql([
            "SELECT __asql_pg_array_slice_set(NULL, '{11,12,13,14,15}', NULL, NULL)",
            "SELECT __asql_pg_array_slice_set('{}', '{11,12}', NULL, 2)",
            "SELECT __asql_pg_array_slice_set('{1,2,3,4,5}', '{23,24,25}', NULL, NULL)",
            "SELECT __asql_pg_array_slice_set('{1,2,3}', '{10,20}', 3, 1)",
            "SELECT __asql_pg_array_slice_set('{1,2}', '{10}', 1)",
            "SELECT __asql_pg_array_slice_set('{1,2}', '{4,2}', 2147483646, 2147483647)",
        ])
        lines = out.splitlines()
        self.assertTrue(lines[0].startswith("ERR|2202E|array slice subscript must provide both boundaries"), lines[0])
        self.assertTrue(lines[1].startswith("ERR|2202E|array slice subscript must provide both boundaries"), lines[1])
        self.assertTrue(lines[2].startswith("ERR|2202E|source array too small"), lines[2])
        self.assertTrue(lines[3].startswith("ERR|2202E|upper bound cannot be less than lower bound"), lines[3])
        self.assertTrue(lines[4].startswith("ERR|42883|"), lines[4])
        self.assertTrue(lines[5].startswith("ERR|54000|array size exceeds the maximum allowed (134217727)"), lines[5])


class TestJsonbSubSetVerification(unittest.TestCase):
    def test_wave43_jsonb_subscript_patterns(self) -> None:
        # Verify __asql_pg_jsonb_sub_set against jsonb.sql subscript UPDATE patterns
        # from /fast/tmp/wave43-v2.json lines 1386, 1393, 1396, 1399, 1406, 1448, 1449, 1499.
        out = _run_jsonb_lisp(
            """
            (labels ((call (doc path val)
                       (handler-case
                           (format t "OK|~A~%"
                                   (jsonb-scalar-func "__asql_pg_jsonb_sub_set"
                                                      (list doc path val)))
                         (sql-runtime-error (e)
                           (format t "ERR|~A|~A~%"
                                   (asql-error-code e)
                                   (asql-error-message e))))))
              (call +sql-null+ "{0}" "1")
              (call "[0]" "{5}" "1")
              (call "[0, null, null, null, null, 1]" "{-4}" "1")
              (call "[0, null, 1, null, null, 1]" "{-8}" "1")
              (call "[]" "{5}" "1")
              (call +sql-null+ "{0,0,0}" "1")
              (call "[[[1]]]" "{0,0,1}" "1")
              (call "{}" "{id1}" "\\"baz\\""))
            """
        )
        lines = out.splitlines()
        self.assertEqual(lines[0], "OK|[1]")
        self.assertEqual(lines[1], "OK|[0, null, null, null, null, 1]")
        self.assertEqual(lines[2], "OK|[0, null, 1, null, null, 1]")
        # Note: builtins-jsonb.lisp raises 2202E (PG 17.12 raises 22023) for negative out-of-range.
        self.assertEqual(lines[3], "ERR|2202E|path element at position 1 is out of range: -8")
        self.assertEqual(lines[4], "OK|[null, null, null, null, null, 1]")
        self.assertEqual(lines[5], "OK|[[[1]]]")
        self.assertEqual(lines[6], "OK|[[[1, 1]]]")
        self.assertEqual(lines[7], 'OK|{"id1": "baz"}')

    def test_jsonb_dispatch_via_array_sub_set(self) -> None:
        # S212 emits __asql_pg_array_sub_set for integer/NULL/expr-keyed jsonb subscripts.
        out = _run_sql([
            "CREATE TABLE tjs (id text, j jsonb)",
            "INSERT INTO tjs VALUES ('id1', NULL)",
            "SELECT __asql_pg_array_sub_set(j, '1', 0) FROM tjs",
            "SELECT __asql_pg_array_sub_set(j, '1', 0, 0, 0) FROM tjs",
            "SELECT __asql_pg_array_sub_set(j, '\"baz\"', id) FROM tjs",
            "SELECT __asql_pg_array_sub_set(j, '1', NULL) FROM tjs",
            "UPDATE tjs SET j = '[0]'",
            "SELECT __asql_pg_array_sub_set(j, '1', 5) FROM tjs",
            "SELECT __asql_pg_array_sub_set('[0, null, null, null, null, 1]'::jsonb, '1', -4)",
            "SELECT __asql_pg_array_sub_set('[[[1]]]'::jsonb, '1', 0, 0, 1)",
        ])
        lines = out.splitlines()
        self.assertEqual(lines[0], "OK")
        self.assertEqual(lines[1], "OK")
        self.assertEqual(lines[2], "ROW|[1]")
        self.assertEqual(lines[3], "ROW|[[[1]]]")
        self.assertEqual(lines[4], 'ROW|{"id1": "baz"}')
        self.assertTrue(lines[5].startswith("ERR|22004|jsonb subscript in assignment must not be null"), lines[5])
        self.assertEqual(lines[6], "OK")
        self.assertEqual(lines[7], "ROW|[0, null, null, null, null, 1]")
        self.assertEqual(lines[8], "ROW|[0, null, 1, null, null, 1]")
        self.assertEqual(lines[9], "ROW|[[[1, 1]]]")


class TestSqliteDialectParity(unittest.TestCase):
    def test_helpers_rejected_in_sqlite_dialect(self) -> None:
        out = _run_sql(
            [
                "SELECT __asql_pg_array_sub_set('{1,2}', 9, 1)",
                "SELECT __asql_pg_array_slice_set('{1,2}', '{9}', 1, 1)",
            ],
            dialect="sqlite",
        )
        for line in out.splitlines():
            self.assertTrue(line.startswith("ERR|"), line)


if __name__ == "__main__":
    unittest.main()
