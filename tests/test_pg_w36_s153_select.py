"""Wave 36 Slice S153: PostgreSQL array_agg over derived/VALUES array columns.

Covers:
1. arrays.sql:679 — array_agg(ar) over VALUES ('{1,2}'::int[]), ('{3,4}'::int[]).
2. arrays.sql:681 — array_agg(distinct ar order by ar desc) over derived SELECT array[i / 2].
3. arrays.sql:683 — array_agg(ar) over derived SELECT array_agg(array[i, i+1, i-1]).
4. arrays.sql:692 — array_agg(ar) over mismatched-dim VALUES raises 2202E.
5. NULL array element in VALUES raises 22004.
6. Conflicting column types in VALUES do not trigger array-of-arrays mode.
7. Empty derived input returns SQL NULL.
8. SQLite dialect is unaffected.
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


class TestPgW36S153Select(unittest.TestCase):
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

    def test_array_agg_derived_and_values_pg(self) -> None:
        queries = [
            # arrays.sql:679
            "select array_agg(ar) from (values ('{1,2}'::int[]), ('{3,4}'::int[])) v(ar)",
            # arrays.sql:681
            "select array_agg(distinct ar order by ar desc) "
            "from (select array[i / 2] from generate_series(1,10) a(i)) b(ar)",
            # arrays.sql:683
            "select array_agg(ar) "
            "from (select array_agg(array[i, i+1, i-1]) from generate_series(1,2) a(i)) b(ar)",
            # arrays.sql:692
            "select array_agg(ar) from (values ('{1,2}'::int[]), ('{3}'::int[])) v(ar)",
            # NULL array element raises 22004
            "select array_agg(ar) from (values ('{1,2}'::int[]), (NULL::int[])) v(ar)",
            # Conflicting VALUES column types do not trigger array-of-arrays mode
            "select array_agg(ar) from (values (1::int), ('{1,2}'::int[])) v(ar)",
            # Empty derived input returns SQL NULL
            "select array_agg(ar) from (values ('{1,2}'::int[])) v(ar) where false",
        ]
        res = self._eval_queries(queries, dialect="pg")
        self.assertEqual(res["q0"], 'OK:(("{{1,2},{3,4}}"))')
        self.assertEqual(res["q1"], 'OK:(("{{5},{4},{3},{2},{1},{0}}"))')
        self.assertEqual(res["q2"], 'OK:(("{{{1,2,0},{2,3,1}}}"))')
        self.assertEqual(res["q3"], "ERR:2202E")
        self.assertEqual(res["q4"], "ERR:22004")
        self.assertEqual(res["q5"], 'OK:(("{1,\\"{1,2}\\"}"))')
        self.assertEqual(res["q6"], "OK:((:SQL-NULL))")

    def test_array_agg_sqlite_unchanged(self) -> None:
        query = "SELECT group_concat(column1) FROM (VALUES ('{1,2}'), ('{3,4}'))"
        res = self._eval_queries([query], dialect="sqlite")
        self.assertEqual(res["q0"], 'OK:(("{1,2},{3,4}"))')


if __name__ == "__main__":
    unittest.main()
