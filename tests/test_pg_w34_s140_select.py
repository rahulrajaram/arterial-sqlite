"""Wave 34 Slice S140: SELECT PR #36 CTE fixes and row_to_json json/jsonb preservation.

Covers:
1. PR #36 Medium: recursive CTE anchor arms checked for self-references in PG mode (42P19),
   even when a base table with the same name exists or does not exist.
2. PR #36 Low: %cte-stmt-refs walks stmt-select-limit, stmt-select-offset,
   stmt-select-distinct-on, and stmt-select-windows.
3. json.sql:190: %pg-compile-row-to-json-proj preserves json and jsonb column types
   instead of falling through to %pg-json-sql->jnode as strings.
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


class TestPgW34S140Select(unittest.TestCase):
    def test_recursive_cte_anchor_self_ref_pg(self) -> None:
        setup = [
            "CREATE TABLE x (n int);",
            "INSERT INTO x VALUES (1), (2);",
        ]
        queries = [
            # Self-reference in anchor arm with base table `x` present -> 42P19
            "WITH RECURSIVE x(n) AS (SELECT n FROM x UNION ALL SELECT n+1 FROM x WHERE n < 3) SELECT * FROM x",
            # Self-reference in anchor arm with no base table `z` -> 42P19 (not 42P01)
            "WITH RECURSIVE z(n) AS (SELECT n FROM z UNION ALL SELECT n+1 FROM z WHERE n < 3) SELECT * FROM z",
            # Self-reference in second anchor arm of 3-arm UNION -> 42P19
            "WITH RECURSIVE w(n) AS (SELECT 1 UNION ALL SELECT n FROM w WHERE n < 2 UNION ALL SELECT n+1 FROM w WHERE n < 3) SELECT * FROM w",
            # Valid recursive CTE still works
            "WITH RECURSIVE ok(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM ok WHERE n < 3) SELECT n FROM ok ORDER BY n",
        ]
        setup_forms = "\n".join(f'  (asql.exec:execute-sql db "{_lisp_escape(q)}")' for q in setup)
        query_forms = "\n".join(
            f"""  (handler-case
      (let ((res (asql.exec:execute-sql db "{_lisp_escape(q)}")))
        (format t "KV~Cq~D~COK:~D~%" #\\Tab {i} #\\Tab
                (if (asql.exec::exec-result-p res)
                    (length (asql.exec::exec-result-rows res))
                    0)))
    (asql.util:asql-error (e)
      (format t "KV~Cq~D~CERR:~A~%" #\\Tab {i} #\\Tab (asql.util:asql-error-code e))))"""
            for i, q in enumerate(queries)
        )
        body = f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* :postgres))
{setup_forms}
{query_forms})"""
        res = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(res["q0"], "ERR:42P19")
        self.assertEqual(res["q1"], "ERR:42P19")
        self.assertEqual(res["q2"], "ERR:42P19")
        self.assertEqual(res["q3"], "OK:3")

    def test_recursive_cte_anchor_self_ref_sqlite_preserved(self) -> None:
        setup = [
            "CREATE TABLE x (n int);",
            "INSERT INTO x VALUES (1);",
        ]
        query = "WITH RECURSIVE x(n) AS (SELECT n FROM x UNION ALL SELECT n+1 FROM x WHERE n < 3) SELECT n FROM x ORDER BY n"
        setup_forms = "\n".join(f'  (asql.exec:execute-sql db "{_lisp_escape(q)}")' for q in setup)
        body = f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* :sqlite))
{setup_forms}
  (handler-case
      (let ((res (asql.exec:execute-sql db "{_lisp_escape(query)}")))
        (format t "KV~Csq~COK:~D~%" #\\Tab #\\Tab
                (length (asql.exec::exec-result-rows res))))
    (asql.util:asql-error (e)
      (format t "KV~Csq~CERR:~A~%" #\\Tab #\\Tab (asql.util:asql-error-code e)))))"""
        res = _parse_kv_lines(_run_lisp(body, dialect="sqlite"))
        self.assertEqual(res["sq"], "OK:3")

    def test_cte_stmt_refs_extended_clauses(self) -> None:
        cases = [
            ("limit", "SELECT 1 LIMIT (SELECT count(*) FROM target_cte)"),
            ("offset", "SELECT 1 OFFSET (SELECT count(*) FROM target_cte)"),
            ("distinct_on", "SELECT DISTINCT ON ((SELECT count(*) FROM target_cte)) 1"),
            ("window_partition", "SELECT sum(1) OVER w FROM (VALUES (1)) t(a) WINDOW w AS (PARTITION BY (SELECT count(*) FROM target_cte))"),
            ("window_order", "SELECT sum(1) OVER w FROM (VALUES (1)) t(a) WINDOW w AS (ORDER BY (SELECT count(*) FROM target_cte))"),
            ("window_frame_start", "SELECT sum(1) OVER w FROM (VALUES (1)) t(a) WINDOW w AS (ORDER BY a ROWS BETWEEN (SELECT 1 FROM target_cte) PRECEDING AND CURRENT ROW)"),
            ("absent", "SELECT 1 LIMIT 5 OFFSET 2"),
        ]
        forms = "\n".join(
            f"""  (let* ((st (asql.sql:parse-sql "{_lisp_escape(sql)}"))
         (refs (asql.exec::%cte-stmt-refs st '("target_cte"))))
    (format t "KV~C{name}~C~A~%" #\\Tab #\\Tab (if (member "target_cte" refs :test #'string-equal) "HIT" "MISS")))"""
            for name, sql in cases
        )
        body = f"""(let ((asql.util:*sql-dialect* :postgres))
{forms})"""
        res = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(res["limit"], "HIT")
        self.assertEqual(res["offset"], "HIT")
        self.assertEqual(res["distinct_on"], "HIT")
        self.assertEqual(res["window_partition"], "HIT")
        self.assertEqual(res["window_order"], "HIT")
        self.assertEqual(res["window_frame_start"], "HIT")
        self.assertEqual(res["absent"], "MISS")

    def test_row_to_json_preserves_json_and_jsonb(self) -> None:
        setup = [
            "CREATE TABLE jtbl (id int, j json, jb jsonb, txt text);",
            """INSERT INTO jtbl VALUES (1, '{"a":1,"b": [2,3]}', '{"b": 2, "a": 1}', '{"not":"json"}');""",
            "INSERT INTO jtbl VALUES (2, NULL, NULL, 'plain');",
        ]
        queries = [
            # json.sql:190
            """SELECT row_to_json(q) FROM (SELECT '{"a":1,"b": [2,3,4,"d","e","f"],"c":{"p":1,"q":2}}'::json AS "jsonfield") q""",
            # Base table json + jsonb + text + int
            "SELECT row_to_json(jtbl) FROM jtbl WHERE id = 1",
            # NULL json/jsonb
            "SELECT row_to_json(jtbl) FROM jtbl WHERE id = 2",
            # jsonb cast in subquery
            """SELECT row_to_json(q) FROM (SELECT '{"z": 1, "a": 2}'::jsonb AS jb) q""",
        ]
        setup_forms = "\n".join(f'  (asql.exec:execute-sql db "{_lisp_escape(q)}")' for q in setup)
        query_forms = "\n".join(
            f"""  (let* ((res (asql.exec:execute-sql db "{_lisp_escape(q)}"))
         (row (first (asql.exec::exec-result-rows res))))
    (format t "KV~Cq~D~C~A~%" #\\Tab {i} #\\Tab (first row)))"""
            for i, q in enumerate(queries)
        )
        body = f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* :postgres))
{setup_forms}
{query_forms})"""
        res = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(
            res["q0"],
            '{"jsonfield":{"a":1,"b": [2,3,4,"d","e","f"],"c":{"p":1,"q":2}}}',
        )
        self.assertEqual(
            res["q1"],
            '{"id":1,"j":{"a":1,"b": [2,3]},"jb":{"a": 1, "b": 2},"txt":"{\\"not\\":\\"json\\"}"}',
        )
        self.assertEqual(
            res["q2"],
            '{"id":2,"j":null,"jb":null,"txt":"plain"}',
        )
        self.assertEqual(
            res["q3"],
            '{"jb":{"a": 2, "z": 1}}',
        )


if __name__ == "__main__":
    unittest.main()
