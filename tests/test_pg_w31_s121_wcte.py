"""Wave 31 Slice S121: PG DML-WITH and recursive CTE validation follow-ups.

Covers:
- with.sql:953: WITH RECURSIVE containing nested WITH + DML self-ref -> 42P19
- with.sql:1684: WITH RECURSIVE direct INSERT self-ref -> 42P19
- with.sql:1691: referenced DML CTE without RETURNING -> 0A000
- with.sql:1275-1286 & 1564-1572: forward-reference topological ordering for DML CTEs
- with.sql:898: CTE column list mismatch -> 42P10 (PG), 42601 (SQLite preserved)
- with.sql:902,905,909,912,916,932,1153: malformed recursive forms -> 42P19
- with.sql:947: recursive ORDER BY with self-ref -> 0A000; without self-ref -> OK
"""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402
from pg_regress_diff import EphemeralPostgres  # noqa: E402


def _find_arterial() -> str:
    bin_path = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial")
    if not bin_path:
        raise unittest.SkipTest("ARTERIAL_BIN not set and arterial not on PATH")
    return bin_path


def _find_pg_bin() -> str | None:
    cand = os.environ.get("PG_BIN")
    if cand and os.path.isfile(os.path.join(cand, "initdb")):
        return cand
    found = shutil.which("initdb")
    return os.path.dirname(os.path.realpath(found)) if found else None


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


def _eval_arterial_errors(setup_sql: list[str], queries: list[str], dialect: str = "pg") -> dict[str, str]:
    dlisp = ":postgres" if dialect == "pg" else ":sqlite"
    setup_forms = "\n".join(f'  (asql.exec:execute-sql db "{_lisp_escape(q)}")' for q in setup_sql)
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
      (asql.util:*sql-dialect* {dlisp}))
{setup_forms}
{query_forms})"""
    return _parse_kv_lines(_run_lisp(body, dialect=dialect))


class TestPgW31S121Wcte(unittest.TestCase):
    def test_error_sqlstates_pg(self) -> None:
        setup = [
            "CREATE TABLE graph (f int, t int);",
            "INSERT INTO graph VALUES (1, 2), (2, 3);",
            "CREATE TABLE y (a int);",
            "INSERT INTO y VALUES (1);",
        ]
        cases = [
            ("42P19", "WITH RECURSIVE x(n) AS (WITH sub_cte AS (SELECT * FROM x) DELETE FROM graph RETURNING f) SELECT * FROM x"),
            ("42P19", "WITH RECURSIVE t AS (INSERT INTO y SELECT * FROM t) VALUES (FALSE)"),
            ("0A000", "WITH t AS (INSERT INTO y VALUES (0)) SELECT * FROM t"),
            ("42P10", "WITH x(n, b) AS (SELECT 1) SELECT * FROM x"),
            ("42P19", "WITH RECURSIVE x(n) AS (SELECT 1 INTERSECT SELECT n+1 FROM x) SELECT * FROM x"),
            ("42P19", "WITH RECURSIVE x(n) AS (SELECT 1 INTERSECT ALL SELECT n+1 FROM x) SELECT * FROM x"),
            ("42P19", "WITH RECURSIVE x(n) AS (SELECT 1 EXCEPT SELECT n+1 FROM x) SELECT * FROM x"),
            ("42P19", "WITH RECURSIVE x(n) AS (SELECT 1 EXCEPT ALL SELECT n+1 FROM x) SELECT * FROM x"),
            ("42P19", "WITH RECURSIVE x(n) AS (SELECT n FROM x) SELECT * FROM x"),
            ("42P19", "WITH RECURSIVE x(n) AS (WITH x1 AS (SELECT 1 FROM x) SELECT 0 UNION SELECT * FROM x1) SELECT * FROM x"),
            ("42P19", "WITH RECURSIVE outermost(x) AS (WITH innermost AS (SELECT 2 FROM outermost) SELECT * FROM innermost UNION SELECT * FROM outermost) SELECT * FROM outermost"),
            ("0A000", "WITH RECURSIVE x(n) AS (SELECT 0 UNION SELECT 1 ORDER BY (SELECT n FROM x)) SELECT * FROM x"),
            ("OK:2", "WITH RECURSIVE x(n) AS (SELECT 0 UNION SELECT 1 ORDER BY 1) SELECT * FROM x"),
        ]
        kv = _eval_arterial_errors(setup, [q for _, q in cases], dialect="pg")
        for i, (expected, sql) in enumerate(cases):
            got = kv.get(f"q{i}")
            want = expected if expected.startswith("OK:") else f"ERR:{expected}"
            self.assertEqual(got, want, f"Query failed: {sql}")

    def test_dml_cte_forward_reference_parity_with_pg(self) -> None:
        setup = [
            "CREATE TABLE y (a int);",
            "INSERT INTO y SELECT generate_series(11, 21);",
            "CREATE TABLE yy (a int);",
        ]
        q_fwd = (
            "WITH RECURSIVE t AS ("
            "  INSERT INTO y SELECT a+5 FROM t2 WHERE a > 5 RETURNING *"
            "), t2 AS ("
            "  UPDATE y SET a = a - 11 RETURNING *"
            ") SELECT a FROM t UNION ALL SELECT a FROM t2"
        )
        q_y = "SELECT a FROM y ORDER BY a"
        q_pair = (
            "WITH RECURSIVE t1 AS ("
            "  INSERT INTO yy SELECT * FROM t2 RETURNING *"
            "), t2 AS ("
            "  INSERT INTO y SELECT a+100 FROM y WHERE a < 3 RETURNING *"
            ") SELECT a FROM t1 UNION ALL SELECT a FROM t2"
        )
        q_yy = "SELECT a FROM yy ORDER BY a"
        queries = [q_fwd, q_y, q_pair, q_yy]

        # Run in Arterial
        forms = "\n".join(f'  (asql.exec:execute-sql db "{_lisp_escape(q)}")' for q in setup)
        qforms = "\n".join(
            f"""  (let* ((res (asql.exec:execute-sql db "{_lisp_escape(q)}"))
         (rows (asql.exec::exec-result-rows res)))
    (format t "KV~Cq~D~C~{{~A~^,~}}~%" #\\Tab {i} #\\Tab
            (sort (mapcar (lambda (r) (format nil "~A" (car r))) rows) #'string<)))"""
            for i, q in enumerate(queries)
        )
        art_kv = _parse_kv_lines(
            _run_lisp(
                f'(let ((db (asql.exec:open-db)) (asql.util:*sql-dialect* :postgres))\n{forms}\n{qforms})',
                dialect="pg",
            )
        )

        # Run in live PG 17.12
        pg_bin = _find_pg_bin()
        if not pg_bin:
            raise unittest.SkipTest("PostgreSQL binaries not available")
        with EphemeralPostgres(pg_bin, pg_lib=os.environ.get("PG_LIB"), base_tmp="/fast/tmp") as pg:
            cli = pg_oracle.PgWireClient(
                pg_oracle.PG_DEFAULT_HOST,
                pg.port,
                user=pg_oracle.PG_DEFAULT_USER,
                database=pg_oracle.PG_DEFAULT_DB,
            )
            try:
                for s in setup:
                    res = cli.simple_query(s)
                    self.assertIsNone(res.get("sqlstate"), f"PG setup failed on {s}: {res.get('error_message')}")
                for i, q in enumerate(queries):
                    res = cli.simple_query(q)
                    self.assertIsNone(res.get("sqlstate"), f"PG failed on {q}: {res.get('error_message')}")
                    pg_vals = ",".join(sorted(str(r[0]) for r in res["rows"]))
                    self.assertEqual(art_kv.get(f"q{i}"), pg_vals, f"Mismatch on query {i}: {q}")
            finally:
                cli.close()

    def test_sqlite_cte_arity_error_preserved(self) -> None:
        kv = _eval_arterial_errors([], ["WITH x(n, b) AS (SELECT 1) SELECT * FROM x"], dialect="sqlite")
        self.assertEqual(kv.get("q0"), "ERR:42601")


if __name__ == "__main__":
    unittest.main()
