#!/usr/bin/env python3
"""Wave 48 S238 tests: PG 17.12 parity fixes in src/exec/operators.lisp.

Covers:
1. strings.sql L540/L542: PG `||` strips trailing ASCII spaces from BPCHAR /
   CHAR(n) / CHARACTER(n) operands (table columns and explicit casts), while
   preserving trailing spaces on TEXT and VARCHAR operands and in SQLite mode.
2. arrays.sql L825: 2-arg `width_bucket(operand, thresholds)` checks AST type
   compatibility and raises SQLSTATE 42883 when operand and thresholds element
   families conflict (e.g. `width_bucket('5'::text, ARRAY[3, 4]::integer[])` or
   `width_bucket(NULL::text, ARRAY[3, 4]::integer[])`), while still accepting
   untyped string/NULL literals and compatible types.
3. subselect.sql L540: nested `ROW(...) = ANY (SELECT ROW(...))` decodes PG
   composite text returned by the 1-column subquery against the LHS nested row
   shape instead of raising SQLSTATE 21000 (`row value misused`), preserving
   NULL and arity-mismatch semantics.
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
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym}))\n'
        f'{expr}\n'
        f')\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=85,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if proc.returncode != 0:
        raise AssertionError(
            f"Arterial failed (rc={proc.returncode}):\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


def _parse_kv(stdout: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for line in stdout.splitlines():
        if line.startswith("KV:"):
            _, k, v = line.split(":", 2)
            out[k] = v
    return out


class TestPgW48S238Ops(unittest.TestCase):
    def test_bpchar_concat_strips_trailing_spaces_pg(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((exec-all (sql)
           (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
         (q1 (label sql)
           (let* ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
                  (rows (exec-result-rows res)))
             (format t "KV:~A:~A~%" label (if (sql-null-p (first (first rows)))
                                              "<NULL>"
                                              (first (first rows)))))))
    (q1 "l540" "SELECT char(20) 'characters' || ' and text'")
    (q1 "l542" "SELECT text 'text' || char(20) ' and characters'")
    (q1 "both_bpchar" "SELECT char(5) 'ab' || char(5) 'cd'")
    (q1 "bare_bpchar" "SELECT CAST('xy   ' AS BPCHAR) || 'z'")
    (q1 "all_spaces" "SELECT char(4) '    ' || 'x'")
    (q1 "tab_kept" "SELECT char(6) 'a	' || 'b'")
    (q1 "text_kept" "SELECT text 'a   ' || 'b'")
    (q1 "varchar_kept" "SELECT varchar(10) 'a   ' || 'b'")
    (q1 "null_l" "SELECT NULL::char(5) || 'x'")
    (q1 "null_r" "SELECT 'x' || NULL::char(5)")
    (exec-all "CREATE TABLE s238_ch (c CHAR(6), v VARCHAR(6), t TEXT)")
    (exec-all "INSERT INTO s238_ch VALUES ('hi', 'hi  ', 'hi  ')")
    (q1 "col_c" "SELECT c || '!' FROM s238_ch")
    (q1 "col_c_c" "SELECT c || c FROM s238_ch")
    (q1 "col_v" "SELECT v || '!' FROM s238_ch")
    (q1 "col_t" "SELECT t || '!' FROM s238_ch")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["l540"], "characters and text")
        self.assertEqual(kv["l542"], "text and characters")
        self.assertEqual(kv["both_bpchar"], "abcd")
        self.assertEqual(kv["bare_bpchar"], "xyz")
        self.assertEqual(kv["all_spaces"], "x")
        self.assertEqual(kv["tab_kept"], "a\tb")
        self.assertEqual(kv["text_kept"], "a   b")
        self.assertEqual(kv["varchar_kept"], "a   b")
        self.assertEqual(kv["null_l"], "<NULL>")
        self.assertEqual(kv["null_r"], "<NULL>")
        self.assertEqual(kv["col_c"], "hi!")
        self.assertEqual(kv["col_c_c"], "hihi")
        self.assertEqual(kv["col_v"], "hi  !")
        self.assertEqual(kv["col_t"], "hi  !")

    def test_width_bucket_type_compatibility_pg(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((q1 (label sql)
           (handler-case
               (let* ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
                      (rows (exec-result-rows res)))
                 (format t "KV:~A:OK:~A~%" label (if (sql-null-p (first (first rows)))
                                                     "<NULL>"
                                                     (first (first rows)))))
             (sql-runtime-error (e)
               (format t "KV:~A:ERR:~A:~A~%" label
                       (asql.util:asql-error-code e)
                       (asql.util:asql-error-message e))))))
    (q1 "text_int" "SELECT width_bucket('5'::text, ARRAY[3, 4]::integer[])")
    (q1 "null_text_int" "SELECT width_bucket(NULL::text, ARRAY[3, 4]::integer[])")
    (q1 "int_text" "SELECT width_bucket(5, ARRAY['3', '4']::text[])")
    (q1 "bool_int" "SELECT width_bucket(true, ARRAY[1, 2]::integer[])")
    (q1 "untyped_str" "SELECT width_bucket('5', ARRAY[3, 4]::integer[])")
    (q1 "untyped_null" "SELECT width_bucket(NULL, ARRAY[3, 4]::integer[])")
    (q1 "null_int_arr" "SELECT width_bucket(NULL::int, ARRAY[1, 3, 5]::int[])")
    (q1 "int_float" "SELECT width_bucket(5::int, ARRAY[1, 3.5, 10]::float8[])")
    (q1 "text_text" "SELECT width_bucket('b'::text, ARRAY['a', 'c']::text[])")
    (q1 "empty_arr" "SELECT width_bucket(5, ARRAY[]::int[])")
    (q1 "2d_arr" "SELECT width_bucket(5, ARRAY[ARRAY[1, 2], ARRAY[3, 4]])")
    (q1 "null_elem" "SELECT width_bucket(5, ARRAY[1, NULL, 5])")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["text_int"], "ERR:42883:function width_bucket(text, integer[]) does not exist")
        self.assertEqual(kv["null_text_int"], "ERR:42883:function width_bucket(text, integer[]) does not exist")
        self.assertEqual(kv["int_text"], "ERR:42883:function width_bucket(integer, text[]) does not exist")
        self.assertEqual(kv["bool_int"], "ERR:42883:function width_bucket(boolean, integer[]) does not exist")
        self.assertEqual(kv["untyped_str"], "OK:2")
        self.assertEqual(kv["untyped_null"], "OK:<NULL>")
        self.assertEqual(kv["null_int_arr"], "OK:<NULL>")
        self.assertEqual(kv["int_float"], "OK:2")
        self.assertEqual(kv["text_text"], "OK:1")
        self.assertEqual(kv["empty_arr"], "OK:0")
        self.assertTrue(kv["2d_arr"].startswith("ERR:2202E:"), kv["2d_arr"])
        self.assertTrue(kv["null_elem"].startswith("ERR:22004:"), kv["null_elem"])

    def test_nested_row_any_subselect_pg(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((q1 (label sql)
           (handler-case
               (let* ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
                      (rows (exec-result-rows res)))
                 (format t "KV:~A:OK:~A~%" label (if (sql-null-p (first (first rows)))
                                                     "<NULL>"
                                                     (first (first rows)))))
             (sql-runtime-error (e)
               (format t "KV:~A:ERR:~A:~A~%" label
                       (asql.util:asql-error-code e)
                       (asql.util:asql-error-message e))))))
    (q1 "l540" "SELECT row(row(row(1))) = any (select row(row(1)))")
    (q1 "l540_ne" "SELECT row(row(row(1))) = any (select row(row(2)))")
    (q1 "depth2_eq" "SELECT row(row(1)) = any (select row(1))")
    (q1 "depth2_ne" "SELECT row(row(1)) = any (select row(2))")
    (q1 "depth1_eq" "SELECT row(1) = any (select 1)")
    (q1 "multi_eq" "SELECT row(row(1, 'a b')) = any (select row(1, 'a b'))")
    (q1 "multi_ne" "SELECT row(row(1, 'a b')) = any (select row(1, 'c'))")
    (q1 "null_eq" "SELECT row(row(row(NULL))) = any (select row(row(NULL)))")
    (q1 "null_ne" "SELECT row(row(row(1))) = any (select row(row(NULL)))")
    (q1 "union_eq" "SELECT row(row(row(2))) = any (select row(row(1)) union all select row(row(2)))")
    (q1 "arity_err" "SELECT row(row(row(1))) = any (select row(row(1, 2)))")
    (q1 "nonrow_err" "SELECT row(row(1)) = any (select 'not-a-row')")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["l540"], "OK:1")
        self.assertEqual(kv["l540_ne"], "OK:0")
        self.assertEqual(kv["depth2_eq"], "OK:1")
        self.assertEqual(kv["depth2_ne"], "OK:0")
        self.assertEqual(kv["depth1_eq"], "OK:1")
        self.assertEqual(kv["multi_eq"], "OK:1")
        self.assertEqual(kv["multi_ne"], "OK:0")
        self.assertEqual(kv["null_eq"], "OK:1")
        self.assertEqual(kv["null_ne"], "OK:0")
        self.assertEqual(kv["union_eq"], "OK:1")
        self.assertTrue(kv["arity_err"].startswith("ERR:21000:"), kv["arity_err"])
        self.assertTrue(kv["nonrow_err"].startswith("ERR:21000:"), kv["nonrow_err"])

    def test_sqlite_concat_unchanged(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((exec-all (sql)
           (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
         (q1 (label sql)
           (let* ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
                  (rows (exec-result-rows res)))
             (format t "KV:~A:~A~%" label (first (first rows))))))
    (exec-all "CREATE TABLE s238_sq (c CHAR(6))")
    (exec-all "INSERT INTO s238_sq VALUES ('hi   ')")
    (q1 "cast_c" "SELECT CAST('ab   ' AS CHAR(5)) || '!'")
    (q1 "col_c" "SELECT c || '!' FROM s238_sq")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="sqlite"))
        self.assertEqual(kv["cast_c"], "ab   !")
        self.assertEqual(kv["col_c"], "hi   !")


if __name__ == "__main__":
    unittest.main()
