"""Wave 37 Slice S166: Subquery column array types for PG unnest / v_pagg_test.

Covers:
1. aggregates.sql:837,844 pattern — unnest(a1.a) and unnest(a1.aa) from a
   subquery producing array_agg(x) and array_agg(ARRAY[x]) yield integers so
   min/max compare numerically rather than lexicographically.
2. Direct unnest(a1.a) emits integer elements (not text strings).
3. Nested subquery pass-through preserves element type for unnest.
4. View wrapping the v_pagg_test-style query returns numeric min/max.
5. Subquery VALUES with typed int[] emits integers through unnest.
6. Text array from subquery stays text (min='10', max='2').
7. NULL array from subquery emits 0 rows cleanly.
8. SQLite dialect parity is unaffected.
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


class TestPgW37S166Select(unittest.TestCase):
    def _eval_queries(self, queries: list[str], dialect: str = "pg") -> dict[str, str]:
        asql_dialect = ":postgres" if dialect == "pg" else ":sqlite"
        query_forms = "\n".join(
            f"""  (handler-case
      (let ((res (asql.exec:execute-sql db "{_lisp_escape(q)}")))
        (format t "KV~Cq~D~COK:~S~%" #\\Tab {i} #\\Tab
                (if (asql.exec::exec-result-p res)
                    (asql.exec::exec-result-rows res)
                    nil)))
    (asql.util:asql-error (e)
      (format t "KV~Cq~D~CERR:~A~%" #\\Tab {i} #\\Tab (asql.util:asql-error-code e))))"""
            for i, q in enumerate(queries)
        )
        body = f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* {asql_dialect}))
{query_forms})"""
        return _parse_kv_lines(_run_lisp(body, dialect=dialect))

    def test_subquery_unnest_array_types_pg(self) -> None:
        queries = [
            "create table pt (x int, y int)",
            "insert into pt values (10,0),(2,0),(100,0),(9,0),(11,1),(1011,1),(991,1)",
            # v_pagg_test-style view
            "create view v_pt as "
            "select y, min(a) as amin, max(a) as amax, count(distinct a) as andistinct, "
            "min(aa) as aamin, max(aa) as aamax, count(distinct aa) as aandistinct "
            "from ("
            "  select y, unnest(a1.a) as a, unnest(a1.aa) as aa "
            "  from ("
            "    select y, array_agg(x) as a, array_agg(ARRAY[x]) as aa "
            "    from pt group by y"
            "  ) a1"
            ") a2 group by y",
            # q3: view query returns numeric min/max
            "select * from v_pt order by y",
            # q4: direct unnest(a1.a) returns integer elements
            "select unnest(a1.a) as a from (select array_agg(x) as a from pt where y=0) a1",
            # q5: nested subquery pass-through preserves int type
            "select min(u), max(u) from ("
            "  select unnest(s2.a) as u from ("
            "    select a from (select array_agg(x) as a from pt where y=1) s1"
            "  ) s2"
            ") t",
            # q6: VALUES with typed int[] emits integers
            "select min(u), max(u) from ("
            "  select unnest(v.column1) as u from (values ('{10,2,100}'::int[])) v"
            ") t",
            # q7: text array stays text (lexicographic comparison)
            "select min(u), max(u) from ("
            "  select unnest(a1.t) as u from (select array_agg(x::text) as t from pt where y=0) a1"
            ") t",
            # q8: NULL array from subquery emits 0 rows
            "select unnest(a1.a) from (select NULL::int[] as a) a1",
        ]
        res = self._eval_queries(queries, dialect="pg")
        self.assertEqual(
            res["q3"],
            "OK:((0 2 100 4 2 100 4) (1 11 1011 3 11 1011 3))",
        )
        self.assertEqual(res["q4"], "OK:((10) (2) (100) (9))")
        self.assertEqual(res["q5"], "OK:((11 1011))")
        self.assertEqual(res["q6"], "OK:((2 100))")
        self.assertEqual(res["q7"], 'OK:(("10" "9"))')
        self.assertEqual(res["q8"], "OK:NIL")

    def test_sqlite_dialect_unaffected(self) -> None:
        queries = [
            "create table t (x integer, y integer)",
            "insert into t values (10, 0), (2, 0), (100, 1)",
            "select y, min(x), max(x) from t group by y order by y",
        ]
        res = self._eval_queries(queries, dialect="sqlite")
        self.assertEqual(res["q2"], "OK:((0 2 10) (1 100 100))")


if __name__ == "__main__":
    unittest.main()
