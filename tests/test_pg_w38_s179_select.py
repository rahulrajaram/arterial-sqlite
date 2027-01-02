"""Wave 38 Slice S179: string_to_table(text, delimiter [, null_string]) TVF in FROM.

Covers:
1. All 14 arrays.sql:634-647 PG 17.12 cases.
2. WITH ORDINALITY support via existing TVF hook.
3. Edge cases: empty input with NULL/empty delim, NULL delim with null_str,
   NULL null_str, default column name without alias, schema-qualified call.
4. Wrong arity (1 arg, 4 args) raises 42883.
5. Empty-left LATERAL schema discovery exercises %tvf-static-out-groups.
6. SQLite dialect parity is unaffected.
"""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent


def _find_arterial() -> str:
    bin_path = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial")
    if not bin_path:
        raise unittest.SkipTest("ARTERIAL_BIN not set and arterial not on PATH")
    return bin_path


def _run_lisp(body: str, dialect: str = "pg") -> str:
    arterial = _find_arterial()
    load_lisp = str(REPO_ROOT / "load.lisp")
    escaped_load = load_lisp.replace("\\", "\\\\").replace('"', '\\"')
    script = f'(load "{escaped_load}")\n{body}\n'
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(script)
        script_path = tf.name
    try:
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        env["ASQL_DIALECT"] = dialect
        proc = subprocess.run(
            [arterial, "run", script_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
            )
        return proc.stdout
    finally:
        try:
            os.unlink(script_path)
        except OSError:
            pass


def _parse_kv_lines(out: str) -> dict[str, str]:
    res: dict[str, str] = {}
    for line in out.splitlines():
        if line.startswith("KV\t"):
            _, key, val = line.split("\t", 2)
            res[key] = val
    return res


def _lisp_escape(s: str) -> str:
    return s.replace("\\", "\\\\").replace('"', '\\"')


class TestPgW38S179Select(unittest.TestCase):
    def _eval_queries(self, queries: list[str], dialect: str = "pg") -> dict[str, str]:
        asql_dialect = ":postgres" if dialect == "pg" else ":sqlite"
        query_forms = "\n".join(
            f"""  (handler-case
      (let ((res (asql.exec:execute-sql db "{_lisp_escape(q)}")))
        (format t "KV~Cq~D~COK:~S~%" #\\Tab {i} #\\Tab
                (if (asql.exec::exec-result-p res)
                    (list (coerce (asql.exec::exec-result-columns res) 'list)
                          (asql.exec::exec-result-rows res))
                    nil)))
    (asql.util:asql-error (e)
      (format t "KV~Cq~D~CERR:~A~%" #\\Tab {i} #\\Tab (asql.util:asql-error-code e))))"""
            for i, q in enumerate(queries)
        )
        body = f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* {asql_dialect}))
{query_forms})"""
        return _parse_kv_lines(_run_lisp(body, dialect=dialect))

    def test_string_to_table_pg_regress_cases(self) -> None:
        queries = [
            "select v, v is null as \"is null\" from string_to_table('1|2|3', '|') g(v)",
            "select v, v is null as \"is null\" from string_to_table('1|2|3|', '|') g(v)",
            "select v, v is null as \"is null\" from string_to_table('1||2|3||', '||') g(v)",
            "select v, v is null as \"is null\" from string_to_table('1|2|3', '') g(v)",
            "select v, v is null as \"is null\" from string_to_table('', '|') g(v)",
            "select v, v is null as \"is null\" from string_to_table('1|2|3', NULL) g(v)",
            "select v, v is null as \"is null\" from string_to_table(NULL, '|') g(v)",
            "select v, v is null as \"is null\" from string_to_table('abc', '') g(v)",
            "select v, v is null as \"is null\" from string_to_table('abc', '', 'abc') g(v)",
            "select v, v is null as \"is null\" from string_to_table('abc', ',') g(v)",
            "select v, v is null as \"is null\" from string_to_table('abc', ',', 'abc') g(v)",
            "select v, v is null as \"is null\" from string_to_table('1,2,3,4,,6', ',') g(v)",
            "select v, v is null as \"is null\" from string_to_table('1,2,3,4,,6', ',', '') g(v)",
            "select v, v is null as \"is null\" from string_to_table('1,2,3,4,*,6', ',', '*') g(v)",
        ]
        res = self._eval_queries(queries, dialect="pg")
        self.assertEqual(res["q0"], 'OK:(("v" "is null") (("1" 0) ("2" 0) ("3" 0)))')
        self.assertEqual(res["q1"], 'OK:(("v" "is null") (("1" 0) ("2" 0) ("3" 0) ("" 0)))')
        self.assertEqual(res["q2"], 'OK:(("v" "is null") (("1" 0) ("2|3" 0) ("" 0)))')
        self.assertEqual(res["q3"], 'OK:(("v" "is null") (("1|2|3" 0)))')
        self.assertEqual(res["q4"], 'OK:(("v" "is null") NIL)')
        self.assertEqual(
            res["q5"],
            'OK:(("v" "is null") (("1" 0) ("|" 0) ("2" 0) ("|" 0) ("3" 0)))',
        )
        self.assertEqual(res["q6"], 'OK:(("v" "is null") NIL)')
        self.assertEqual(res["q7"], 'OK:(("v" "is null") (("abc" 0)))')
        self.assertEqual(res["q8"], 'OK:(("v" "is null") ((:SQL-NULL 1)))')
        self.assertEqual(res["q9"], 'OK:(("v" "is null") (("abc" 0)))')
        self.assertEqual(res["q10"], 'OK:(("v" "is null") ((:SQL-NULL 1)))')
        self.assertEqual(
            res["q11"],
            'OK:(("v" "is null") (("1" 0) ("2" 0) ("3" 0) ("4" 0) ("" 0) ("6" 0)))',
        )
        self.assertEqual(
            res["q12"],
            'OK:(("v" "is null") (("1" 0) ("2" 0) ("3" 0) ("4" 0) (:SQL-NULL 1) ("6" 0)))',
        )
        self.assertEqual(
            res["q13"],
            'OK:(("v" "is null") (("1" 0) ("2" 0) ("3" 0) ("4" 0) (:SQL-NULL 1) ("6" 0)))',
        )

    def test_string_to_table_edge_cases_and_ordinality(self) -> None:
        queries = [
            "select * from string_to_table('1|2|3', '|') with ordinality",
            "select * from string_to_table('', NULL)",
            "select * from string_to_table('', '')",
            "select * from string_to_table('', '', '')",
            "select * from string_to_table('ab', NULL, 'a')",
            "select * from string_to_table('a,b', ',', NULL)",
            "select * from pg_catalog.string_to_table('x:y', ':')",
            "select * from string_to_table('only_one')",
            "select * from string_to_table('a', 'b', 'c', 'd')",
            "select g.v from (select 'a,b' as s where false) t cross join lateral string_to_table(t.s, ',') g(v)",
        ]
        res = self._eval_queries(queries, dialect="pg")
        self.assertEqual(
            res["q0"],
            'OK:(("string_to_table" "ordinality") (("1" 1) ("2" 2) ("3" 3)))',
        )
        self.assertEqual(res["q1"], 'OK:(("string_to_table") NIL)')
        self.assertEqual(res["q2"], 'OK:(("string_to_table") NIL)')
        self.assertEqual(res["q3"], 'OK:(("string_to_table") NIL)')
        self.assertEqual(res["q4"], 'OK:(("string_to_table") ((:SQL-NULL) ("b")))')
        self.assertEqual(res["q5"], 'OK:(("string_to_table") (("a") ("b")))')
        self.assertEqual(res["q6"], 'OK:(("string_to_table") (("x") ("y")))')
        self.assertEqual(res["q7"], "ERR:42883")
        self.assertEqual(res["q8"], "ERR:42883")
        self.assertEqual(res["q9"], 'OK:(("v") NIL)')

    def test_sqlite_dialect_unaffected(self) -> None:
        queries = [
            "create table t (x integer, y integer)",
            "insert into t values (10, 0), (2, 0), (100, 1)",
            "select y, min(x), max(x) from t group by y order by y",
        ]
        res = self._eval_queries(queries, dialect="sqlite")
        self.assertEqual(res["q2"], 'OK:(("y" "min" "max") ((0 2 10) (1 100 100)))')


if __name__ == "__main__":
    unittest.main()
