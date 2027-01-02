#!/usr/bin/env python3
"""Wave 46 S225 tests: PG 17.12 parity in src/exec/select.lisp.

Covers:
1. pg_input_error_info detail column for truncated JSON/JSONB inputs
   (json.sql:87, jsonb.sql:92 -> "The input string ended unexpectedly.").
2. regexp_split_to_table(string, pattern [, flags]) TVF in FROM
   (strings.sql:354,357,359,362,365,375,378), including AS alias column naming,
   empty pattern, \\s+, \\s*, 'i' flag, NULL args, arity/option errors, ordinality,
   and LATERAL.
3. INHERITS parent+child row unioning in SELECT honoring table-ref-only-p, with
   per-row tableoid (insert_conflict.sql:352,358,361), column alignment, JOINs,
   multi-level inheritance, cross-persistence, CTE shadowing, and SQLite isolation.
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


class TestPgW46S225Select(unittest.TestCase):
    def test_pg_input_error_info_detail(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((run (tag sql)
           (handler-case
               (let ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil)))
                 (format t "KV:~A:OK:~S:~S~%"
                         tag (exec-result-columns res) (exec-result-rows res)))
             (asql.util:asql-error (c)
               (format t "KV:~A:ERR:~A:~A~%"
                       tag (asql.util:asql-error-code c)
                       (asql.util:asql-error-message c))))))
    (run "jsonb92" "select * from pg_input_error_info('{\"a\":true', 'jsonb')")
    (run "json87"  "select * from pg_input_error_info('{\"a\":true', 'json')")
    (run "arr_eof" "select * from pg_input_error_info('[1, 2', 'jsonb')")
    (run "str_eof" "select * from pg_input_error_info('\"abc', 'json')")
    (run "com_eof" "select * from pg_input_error_info('{\"a\":1,', 'jsonb')")
    (run "empty"   "select * from pg_input_error_info('', 'jsonb')")
    (run "ws"      "select * from pg_input_error_info('   ', 'json')")
    (run "bad_tok" "select * from pg_input_error_info('{\"a\":1x}', 'jsonb')")
    (run "tru_eof" "select * from pg_input_error_info('{\"a\":tru', 'jsonb')")
    (run "trail"   "select * from pg_input_error_info('{\"a\":true} extra', 'jsonb')")
    (run "num_ovf" "select * from pg_input_error_info('{\"a\":1e1000000}', 'jsonb')")
    (run "valid"   "select * from pg_input_error_info('{\"a\":true}', 'jsonb')")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        eof_row = (
            'OK:("message" "detail" "hint" "sql_error_code"):'
            '(("invalid input syntax for type json" "The input string ended unexpectedly." :SQL-NULL "22P02"))'
        )
        for tag in ("jsonb92", "json87", "arr_eof", "str_eof", "com_eof", "empty", "ws"):
            self.assertEqual(kv[tag], eof_row, f"tag={tag}")
        for tag in ("bad_tok", "tru_eof", "trail"):
            self.assertEqual(
                kv[tag],
                'OK:("message" "detail" "hint" "sql_error_code"):'
                '(("invalid input syntax for type json" :SQL-NULL :SQL-NULL "22P02"))',
                f"tag={tag}",
            )
        self.assertEqual(
            kv["num_ovf"],
            'OK:("message" "detail" "hint" "sql_error_code"):'
            '(("value overflows numeric format" :SQL-NULL :SQL-NULL "22003"))',
        )
        self.assertEqual(
            kv["valid"],
            'OK:("message" "detail" "hint" "sql_error_code"):((:SQL-NULL :SQL-NULL :SQL-NULL :SQL-NULL))',
        )

    def test_regexp_split_to_table(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((run (tag sql)
           (handler-case
               (let ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil)))
                 (format t "KV:~A:OK:~S:~D:~S~%"
                         tag (exec-result-columns res) (length (exec-result-rows res))
                         (exec-result-rows res)))
             (asql.util:asql-error (c)
               (format t "KV:~A:ERR:~A:~A~%"
                       tag (asql.util:asql-error-code c)
                       (asql.util:asql-error-message c))))))
    (run "s354" "SELECT foo, length(foo) FROM regexp_split_to_table('the quick brown fox jumps over the lazy dog', $re$\\s+$re$) AS foo")
    (run "s357" "SELECT foo, length(foo) FROM regexp_split_to_table('the quick brown fox jumps over the lazy dog', $re$\\s*$re$) AS foo")
    (run "s359" "SELECT foo, length(foo) FROM regexp_split_to_table('the quick brown fox jumps over the lazy dog', '') AS foo")
    (run "s362" "SELECT foo, length(foo) FROM regexp_split_to_table('thE QUick bROWn FOx jUMPs ovEr The lazy dOG', 'e', 'i') AS foo")
    (run "s365" "SELECT foo, length(foo) FROM regexp_split_to_table('the quick brown fox jumps over the lazy dog', 'nomatch') AS foo")
    (run "s375" "SELECT foo, length(foo) FROM regexp_split_to_table('thE QUick bROWn FOx jUMPs ovEr The lazy dOG', 'e', 'zippy') AS foo")
    (run "s378" "SELECT foo, length(foo) FROM regexp_split_to_table('thE QUick bROWn FOx jUMPs ovEr The lazy dOG', 'e', 'g') AS foo")
    (run "empty_both" "SELECT * FROM regexp_split_to_table('', '')")
    (run "null_text" "SELECT * FROM regexp_split_to_table(NULL, 'e')")
    (run "null_pat"  "SELECT * FROM regexp_split_to_table('abc', NULL)")
    (run "null_flg"  "SELECT * FROM regexp_split_to_table('abc', 'b', NULL)")
    (run "arity1"    "SELECT * FROM regexp_split_to_table('abc')")
    (run "arity4"    "SELECT * FROM regexp_split_to_table('a', 'b', 'c', 'd')")
    (run "ord"       "SELECT foo, ordinality FROM regexp_split_to_table('a,b,c', ',') WITH ORDINALITY AS foo")
    (run "colalias"  "SELECT tok FROM regexp_split_to_table('a,b', ',') AS foo(tok)")
    (run "pgcat"     "SELECT * FROM pg_catalog.regexp_split_to_table('x:y', ':')")
    (run "lateral"   "SELECT t.id, foo FROM (VALUES (1, 'a b'), (2, 'c')) AS t(id, s), regexp_split_to_table(t.s, ' ') AS foo")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(
            kv["s354"],
            'OK:("foo" "length"):9:'
            '(("the" 3) ("quick" 5) ("brown" 5) ("fox" 3) ("jumps" 5) ("over" 4) ("the" 3) ("lazy" 4) ("dog" 3))',
        )
        self.assertTrue(kv["s357"].startswith('OK:("foo" "length"):35:(("t" 1) ("h" 1) ("e" 1) ("q" 1)'), kv["s357"])
        self.assertTrue(kv["s359"].startswith('OK:("foo" "length"):43:(("t" 1) ("h" 1) ("e" 1) (" " 1) ("q" 1)'), kv["s359"])
        self.assertEqual(
            kv["s362"],
            'OK:("foo" "length"):4:'
            '(("th" 2) (" QUick bROWn FOx jUMPs ov" 25) ("r Th" 4) (" lazy dOG" 9))',
        )
        self.assertEqual(
            kv["s365"],
            'OK:("foo" "length"):1:(("the quick brown fox jumps over the lazy dog" 43))',
        )
        self.assertEqual(kv["s375"], 'ERR:22023:invalid regular expression option: "z"')
        self.assertEqual(kv["s378"], 'ERR:22023:regexp_split_to_table() does not support the "global" option')
        self.assertEqual(kv["empty_both"], 'OK:("regexp_split_to_table"):1:((""))')
        self.assertEqual(kv["null_text"], 'OK:("regexp_split_to_table"):0:NIL')
        self.assertEqual(kv["null_pat"], 'OK:("regexp_split_to_table"):0:NIL')
        self.assertEqual(kv["null_flg"], 'OK:("regexp_split_to_table"):0:NIL')
        self.assertTrue(kv["arity1"].startswith("ERR:42883:"), kv["arity1"])
        self.assertTrue(kv["arity4"].startswith("ERR:42883:"), kv["arity4"])
        self.assertEqual(kv["ord"], 'OK:("foo" "ordinality"):3:(("a" 1) ("b" 2) ("c" 3))')
        self.assertEqual(kv["colalias"], 'OK:("tok"):2:(("a") ("b"))')
        self.assertEqual(kv["pgcat"], 'OK:("regexp_split_to_table"):2:(("x") ("y"))')
        self.assertEqual(kv["lateral"], 'OK:("id" "foo"):3:((1 "a") (1 "b") (2 "c"))')

    def test_inherits_select_union_only_and_tableoid(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((exec-all (sql)
           (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
         (run (tag sql)
           (let ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil)))
             (format t "KV:~A:~S:~S~%"
                     tag (exec-result-columns res) (exec-result-rows res)))))
    (exec-all "CREATE TABLE cities (name text, population int, altitude int)")
    (exec-all "CREATE TABLE capitals (state char(2)) INHERITS (cities)")
    (exec-all "CREATE TABLE state_capitals (region text) INHERITS (capitals)")
    (exec-all "CREATE TABLE tags (city text, tag text)")
    (exec-all "INSERT INTO cities VALUES ('San Francisco', 724000, 63)")
    (exec-all "INSERT INTO cities VALUES ('Mariposa', 1200, 1953)")
    (exec-all "INSERT INTO cities VALUES ('Las Vegas', 583000, 2001)")
    (exec-all "INSERT INTO capitals VALUES ('Madison', 191300, 845, 'WI')")
    (exec-all "INSERT INTO capitals VALUES ('Sacramento', 466400000, 30, 'CA')")
    (exec-all "INSERT INTO state_capitals VALUES ('Austin', 964000, 489, 'TX', 'South')")
    (exec-all "INSERT INTO tags VALUES ('Las Vegas', 'desert')")
    (exec-all "INSERT INTO tags VALUES ('Madison', 'lakes')")
    (exec-all "INSERT INTO tags VALUES ('Austin', 'music')")
    (run "all_toid" "SELECT tableoid::regclass, * FROM cities ORDER BY name")
    (run "all_star" "SELECT * FROM cities ORDER BY name")
    (run "only_toid" "SELECT tableoid::regclass, * FROM ONLY cities ORDER BY name")
    (run "only_star" "SELECT * FROM ONLY cities ORDER BY name")
    (run "cap_toid" "SELECT tableoid::regclass, * FROM capitals ORDER BY name")
    (run "cnt_all" "SELECT count(*) FROM cities")
    (run "cnt_only" "SELECT count(*) FROM ONLY cities")
    (run "where_child" "SELECT tableoid::regclass, name FROM cities WHERE name = 'Madison'")
    (run "join_toid" "SELECT c.tableoid::regclass, c.name, t.tag FROM cities c JOIN tags t ON c.name = t.city ORDER BY c.name")
    (run "cte_toid" "WITH c AS (SELECT tableoid::regclass AS t, name FROM cities) SELECT * FROM c WHERE name IN ('Las Vegas', 'Madison', 'Austin') ORDER BY name")
    (run "cte_shadow" "WITH cities AS (SELECT 'shadow' AS name) SELECT name FROM cities")
    ;; Cross-persistence: temp child inheriting from permanent parent
    (exec-all "CREATE TEMP TABLE tmp_cap (note text) INHERITS (cities)")
    (exec-all "INSERT INTO tmp_cap VALUES ('Olympia', 55000, 95, 'tmp')")
    (format t "KV:tmp_cap_oid:~D~%" (pg-class-oid "r" "tmp_cap"))
    (run "with_temp_child" "SELECT tableoid, name FROM cities WHERE name = 'Olympia'")
    (run "only_no_temp" "SELECT count(*) FROM ONLY cities")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(
            kv["all_toid"],
            '("tableoid" "name" "population" "altitude"):'
            '(("state_capitals" "Austin" 964000 489) '
            '("cities" "Las Vegas" 583000 2001) '
            '("capitals" "Madison" 191300 845) '
            '("cities" "Mariposa" 1200 1953) '
            '("capitals" "Sacramento" 466400000 30) '
            '("cities" "San Francisco" 724000 63))',
        )
        self.assertEqual(
            kv["all_star"],
            '("name" "population" "altitude"):'
            '(("Austin" 964000 489) ("Las Vegas" 583000 2001) ("Madison" 191300 845) '
            '("Mariposa" 1200 1953) ("Sacramento" 466400000 30) ("San Francisco" 724000 63))',
        )
        self.assertEqual(
            kv["only_toid"],
            '("tableoid" "name" "population" "altitude"):'
            '(("cities" "Las Vegas" 583000 2001) '
            '("cities" "Mariposa" 1200 1953) '
            '("cities" "San Francisco" 724000 63))',
        )
        self.assertEqual(
            kv["only_star"],
            '("name" "population" "altitude"):'
            '(("Las Vegas" 583000 2001) ("Mariposa" 1200 1953) ("San Francisco" 724000 63))',
        )
        self.assertEqual(
            kv["cap_toid"],
            '("tableoid" "name" "population" "altitude" "state"):'
            '(("state_capitals" "Austin" 964000 489 "TX") '
            '("capitals" "Madison" 191300 845 "WI") '
            '("capitals" "Sacramento" 466400000 30 "CA"))',
        )
        self.assertEqual(kv["cnt_all"], '("count"):((6))')
        self.assertEqual(kv["cnt_only"], '("count"):((3))')
        self.assertEqual(kv["where_child"], '("tableoid" "name"):(("capitals" "Madison"))')
        self.assertEqual(
            kv["join_toid"],
            '("tableoid" "name" "tag"):'
            '(("state_capitals" "Austin" "music") '
            '("cities" "Las Vegas" "desert") '
            '("capitals" "Madison" "lakes"))',
        )
        self.assertEqual(
            kv["cte_toid"],
            '("t" "name"):'
            '(("state_capitals" "Austin") ("cities" "Las Vegas") ("capitals" "Madison"))',
        )
        self.assertEqual(kv["cte_shadow"], '("name"):(("shadow"))')
        # %pg-oid->regclass (in operators.lisp, out of S225 scope) only scans permanent
        # tables, so assert the raw per-row tableoid matches (pg-class-oid "r" "tmp_cap").
        self.assertEqual(
            kv["with_temp_child"],
            f'("tableoid" "name"):(({kv["tmp_cap_oid"]} "Olympia"))',
        )
        self.assertEqual(kv["only_no_temp"], '("count"):((3))')

    def test_inherits_empty_parent_and_reordered_columns(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (flet ((exec-all (sql)
           (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
         (run (tag sql)
           (let ((res (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil)))
             (format t "KV:~A:~S:~S~%"
                     tag (exec-result-columns res) (exec-result-rows res)))))
    (exec-all "CREATE TABLE parent_empty (a int, b text)")
    (exec-all "CREATE TABLE child_nonempty (c text) INHERITS (parent_empty)")
    (exec-all "INSERT INTO child_nonempty VALUES (10, 'hi', 'extra')")
    (run "empty_p" "SELECT tableoid::regclass, * FROM parent_empty")
    (run "only_empty_p" "SELECT tableoid::regclass, * FROM ONLY parent_empty")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["empty_p"], '("tableoid" "a" "b"):(("child_nonempty" 10 "hi"))')
        self.assertEqual(kv["only_empty_p"], '("tableoid" "a" "b"):NIL')

    def test_sqlite_dialect_unaffected(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (exec-statement-1 db (first (asql.sql:parse-sql-all "CREATE TABLE t (x INTEGER)")) nil)
  (exec-statement-1 db (first (asql.sql:parse-sql-all "INSERT INTO t VALUES (1), (2)")) nil)
  (let ((res (exec-statement-1 db (first (asql.sql:parse-sql-all "SELECT x FROM t ORDER BY x")) nil)))
    (format t "KV:basic:~S:~S~%" (exec-result-columns res) (exec-result-rows res)))
  (let ((rx-err (handler-case
                    (progn
                      (exec-statement-1 db (first (asql.sql:parse-sql-all "SELECT * FROM regexp_split_to_table('a,b', ',')")) nil)
                      "NO_ERR")
                  (asql.util:asql-error (c) (asql.util:asql-error-code c)))))
    (format t "KV:rx:~A~%" rx-err)))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="sqlite"))
        self.assertEqual(kv["basic"], '("x"):((1) (2))')
        self.assertNotEqual(kv["rx"], "NO_ERR")


if __name__ == "__main__":
    unittest.main()
