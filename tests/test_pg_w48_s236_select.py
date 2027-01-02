#!/usr/bin/env python3
"""Wave 48 S236 tests: PG 17.12 select.lisp parity fixes.

Covers:
  1. aggregates.sql:978 — outer-level WITHIN GROUP aggregate with lower-level
     variable in direct arguments raises 42803.
  2. aggregates.sql:989 — hypothetical-set aggregate with mismatched explicit
     collations raises 42P21.
  3. with.sql:511 — recursive CTE with SEARCH or CYCLE where the left side of
     the UNION is not a plain SELECT raises 0A000.
  4. union.sql:365 — compound SELECT coercing untyped string literals against
     explicit numeric cast arms (e.g. '3.4'::numeric UNION 'foo' -> 22P02),
     plus SQLite preservation.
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


_HELPERS = r'''
(defun fmt-val (v)
  (if (sql-null-p v) "NULL" (sql-to-text v)))
(defun fmt-rows (rows)
  (with-output-to-string (out)
    (let ((first-r t))
      (dolist (r rows)
        (unless first-r (write-char #\; out))
        (setq first-r nil)
        (dotimes (i (length r))
          (when (> i 0) (write-char #\| out))
          (write-string (fmt-val (aref r i)) out))))))
(defun run-sql (tag db sql)
  (handler-case
      (let ((last-rows nil))
        (dolist (s (asql.sql:parse-sql-all sql))
          (let ((res (exec-statement-1 db s nil)))
            (when (exec-result-p res)
              (setq last-rows (exec-result-rows res)))))
        (format t "KV:~A:OK=~A~%" tag
                (with-output-to-string (out)
                  (let ((first-r t))
                    (dolist (r last-rows)
                      (unless first-r (write-char #\; out))
                      (setq first-r nil)
                      (let ((first-c t))
                        (dolist (c r)
                          (unless first-c (write-char #\| out))
                          (setq first-c nil)
                          (write-string (if (or (null c) (sql-null-p c)) "NULL" (sql-to-text c)) out))))))))
    (asql.util:asql-error (c)
      (format t "KV:~A:ERR=~A:~A~%" tag
              (asql.util:asql-error-code c)
              (asql.util:asql-error-message c)))))
'''


@unittest.skipUnless(os.path.exists(ARTERIAL_BIN), f"ARTERIAL_BIN missing: {ARTERIAL_BIN}")
class TestPgW48S236Select(unittest.TestCase):
    def test_agg978_outer_level_wg_direct_arg(self) -> None:
        script = _HELPERS + r'''
(let ((db (open-db ":memory:")))
  ;; Exact aggregates.sql:978
  (run-sql "exact" db
    "select array(select percentile_disc(a) within group (order by x) from (values (0.3),(0.7)) v(a) group by a) from generate_series(1,5) g(x)")
  ;; Without inner GROUP BY
  (run-sql "no_gb" db
    "select array(select percentile_disc(a) within group (order by x) from (values (0.3),(0.7)) v(a)) from generate_series(1,5) g(x)")
  ;; Qualified column refs
  (run-sql "qualified" db
    "select array(select percentile_disc(v.a) within group (order by g.x) from (values (0.3),(0.7)) v(a) group by v.a) from generate_series(1,5) g(x)")
  ;; Outer var via FILTER clause makes aggregate outer-level
  (run-sql "filter_outer" db
    "select array(select percentile_disc(a) within group (order by 1) filter (where x > 0) from (values (0.3),(0.7)) v(a) group by a) from generate_series(1,5) g(x)")
  ;; Mixed inner+outer in ORDER BY belongs to inner level 0 -> valid with GROUP BY a
  (run-sql "mixed_inner" db
    "select array(select percentile_disc(a) within group (order by x + a) from (values (0.3),(0.7)) v(a) group by a) from generate_series(1,2) g(x)")
  ;; Literal direct arg with outer ORDER BY -> does not raise 42803
  (run-sql "lit_direct" db
    "select array(select percentile_disc(0.5) within group (order by x) from (values (0.3),(0.7)) v(a)) from generate_series(1,3) g(x)")
  ;; Inner direct arg and inner ORDER BY with GROUP BY -> valid
  (run-sql "all_inner" db
    "select percentile_disc(a) within group (order by a) from (values (0.3),(0.7)) v(a) group by a order by a")
  ;; 3-level nesting: agg level 2, direct arg level 1 -> 42803
  (run-sql "three_level" db
    "select array(select array(select percentile_disc(y) within group (order by z) from (values (1)) u(w)) from (values (0.5)) v(y)) from generate_series(1,2) g(z)")
  (close-db db))
'''
        kv = _parse_kv(_run_lisp(script, dialect="pg"))
        for key in ("exact", "no_gb", "qualified", "filter_outer", "three_level"):
            self.assertEqual(
                kv.get(key),
                "ERR=42803:outer-level aggregate cannot contain a lower-level variable in its direct arguments",
                f"{key}: {kv.get(key)}",
            )
        self.assertTrue(kv.get("mixed_inner", "").startswith("OK="), f"mixed_inner: {kv.get('mixed_inner')}")
        self.assertTrue(kv.get("lit_direct", "").startswith("OK="), f"lit_direct: {kv.get('lit_direct')}")
        self.assertEqual(kv.get("all_inner"), "OK=0.3;0.7")

    def test_agg989_hypothetical_collation_mismatch(self) -> None:
        script = _HELPERS + r'''
(let ((db (open-db ":memory:")))
  ;; Exact aggregates.sql:989
  (run-sql "exact" db
    "select rank('adam'::text collate \"C\") within group (order by x collate \"POSIX\") from (values ('fred'),('jim')) v(x)")
  (run-sql "dense_rank" db
    "select dense_rank('adam'::text collate \"C\") within group (order by x collate \"POSIX\") from (values ('fred'),('jim')) v(x)")
  (run-sql "percent_rank" db
    "select percent_rank('adam'::text collate \"C\") within group (order by x collate \"POSIX\") from (values ('fred'),('jim')) v(x)")
  (run-sql "cume_dist" db
    "select cume_dist('adam'::text collate \"C\") within group (order by x collate \"POSIX\") from (values ('fred'),('jim')) v(x)")
  ;; Mismatch in second argument pair
  (run-sql "second_arg" db
    "select rank(1, 'adam'::text collate \"C\") within group (order by y, x collate \"POSIX\") from (values (1,'fred'),(2,'jim')) v(y,x)")
  ;; Empty input still raises 42P21
  (run-sql "empty" db
    "select rank('adam'::text collate \"C\") within group (order by x collate \"POSIX\") from (values ('fred')) v(x) where false")
  ;; Matching explicit collations succeed
  (run-sql "match_coll" db
    "select rank('adam'::text collate \"C\") within group (order by x collate \"C\") from (values ('fred'),('jim')) v(x)")
  ;; Explicit collation on only direct arg succeeds and applies NOCASE ordering
  (run-sql "direct_only_nocase" db
    "select rank('BETA'::text collate \"NOCASE\") within group (order by x) from (values ('alpha'),('beta'),('gamma')) v(x)")
  ;; Explicit NOCASE vs C raises 42P21
  (run-sql "nocase_vs_c" db
    "select rank('adam'::text collate \"NOCASE\") within group (order by x collate \"C\") from (values ('fred'),('jim')) v(x)")
  (close-db db))
'''
        kv = _parse_kv(_run_lisp(script, dialect="pg"))
        for key in ("exact", "dense_rank", "percent_rank", "cume_dist", "second_arg", "empty"):
            self.assertEqual(
                kv.get(key),
                'ERR=42P21:collation mismatch between explicit collations "C" and "POSIX"',
                f"{key}: {kv}",
            )
        self.assertEqual(
            kv.get("nocase_vs_c"),
            'ERR=42P21:collation mismatch between explicit collations "NOCASE" and "C"',
        )
        self.assertEqual(kv.get("match_coll"), "OK=1")
        self.assertEqual(kv.get("direct_only_nocase"), "OK=2")

    def test_with511_search_cycle_left_side(self) -> None:
        script = _HELPERS + r'''
(let ((db (open-db ":memory:")))
  (run-sql "ddl1" db "CREATE TABLE graph0 (f int, t int, label text)")
  (run-sql "ddl2" db "INSERT INTO graph0 VALUES (1,2,'a'),(2,3,'b')")
  ;; Exact with.sql:511
  (run-sql "search_left_setop" db
    "with recursive search_graph(f, t, label) as (select * from graph0 g union all select * from graph0 g union all select g.* from graph0 g, search_graph sg where g.f = sg.t) search depth first by f, t set seq select * from search_graph")
  ;; Same with CYCLE
  (run-sql "cycle_left_setop" db
    "with recursive search_graph(f, t, label) as (select * from graph0 g union all select * from graph0 g union all select g.* from graph0 g, search_graph sg where g.f = sg.t) cycle f, t set is_cycle using path select * from search_graph")
  ;; VALUES on left side of UNION with SEARCH
  (run-sql "search_left_values" db
    "with recursive search_graph(f, t, label) as (values (1,2,'a') union all select g.* from graph0 g, search_graph sg where g.f = sg.t) search depth first by f, t set seq select * from search_graph")
  ;; Valid 2-arm SELECT UNION ALL SELECT with SEARCH still succeeds
  (run-sql "search_valid" db
    "with recursive search_graph(f, t, label) as (select * from graph0 g where g.f = 1 union all select g.* from graph0 g, search_graph sg where g.f = sg.t) search depth first by f, t set seq select f, t, label, seq from search_graph order by seq")
  (close-db db))
'''
        kv = _parse_kv(_run_lisp(script, dialect="pg"))
        for key in ("search_left_setop", "cycle_left_setop", "search_left_values"):
            self.assertEqual(
                kv.get(key),
                "ERR=0A000:with a SEARCH or CYCLE clause, the left side of the UNION must be a SELECT",
                f"{key}: {kv}",
            )
        self.assertEqual(kv.get("search_valid"), 'OK=1|2|a|{"(1,2)"};2|3|b|{"(1,2)","(2,3)"}')

    def test_union365_numeric_cast_coercion(self) -> None:
        script = _HELPERS + r'''
(let ((db (open-db ":memory:")))
  (run-sql "exact" db "SELECT '3.4'::numeric UNION SELECT 'foo'")
  (run-sql "sym" db "SELECT 'foo' UNION SELECT '3.4'::numeric")
  (run-sql "union_all" db "SELECT '3.4'::numeric UNION ALL SELECT 'foo'")
  (run-sql "intersect" db "SELECT '3.4'::numeric INTERSECT SELECT 'foo'")
  (run-sql "intersect_all" db "SELECT '3.4'::numeric INTERSECT ALL SELECT 'foo'")
  (run-sql "except" db "SELECT '3.4'::numeric EXCEPT SELECT 'foo'")
  (run-sql "except_all" db "SELECT '3.4'::numeric EXCEPT ALL SELECT 'foo'")
  (run-sql "typmod" db "SELECT '3.4'::numeric(5,2) UNION SELECT 'foo'")
  (run-sql "int_bad" db "SELECT '1'::int UNION SELECT 'foo'")
  (run-sql "chained" db "SELECT '3.4'::numeric UNION SELECT '1.2' UNION SELECT 'foo'")
  (run-sql "dedup" db "SELECT '3.4'::numeric UNION SELECT '3.4'")
  (run-sql "typed_text_no_coerce" db "SELECT '3.4'::numeric UNION SELECT 'foo'::text")
  (close-db db))
'''
        kv = _parse_kv(_run_lisp(script, dialect="pg"))
        for key in ("exact", "sym", "union_all", "intersect", "intersect_all", "except", "except_all", "typmod", "chained"):
            self.assertEqual(
                kv.get(key),
                'ERR=22P02:invalid input syntax for type numeric: "foo"',
                f"{key}: {kv}",
            )
        self.assertEqual(
            kv.get("int_bad"),
            'ERR=22P02:invalid input syntax for type integer: "foo"',
        )
        self.assertEqual(kv.get("dedup"), "OK=3.4")
        self.assertEqual(kv.get("typed_text_no_coerce"), "OK=3.4;foo")

    def test_sqlite_preservation(self) -> None:
        script = _HELPERS + r'''
(let ((db (open-db ":memory:")))
  (run-sql "union_mixed" db "SELECT CAST('3.4' AS NUMERIC) UNION SELECT 'foo'")
  (close-db db))
'''
        kv = _parse_kv(_run_lisp(script, dialect="sqlite"))
        self.assertEqual(kv.get("union_mixed"), "OK=3.4;foo")


if __name__ == "__main__":
    unittest.main()
