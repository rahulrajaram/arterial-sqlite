"""Wave 30 Slice S114: PG SELECT-list / scalar unnest(arr) SRF expansion,
empty/NULL unnest handling, lockstep with generate_series, and error checks.

Compares arterial-sql directly against live PostgreSQL 17.12 via pg_oracle.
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


def _run_lisp(body: str) -> str:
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
        env["ASQL_DIALECT"] = "pg"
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


def _eval_queries_pg(
    setup_sql: list[str], queries: list[str]
) -> list[tuple[list[str], list[list[str | None]]]]:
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
            for stmt in setup_sql:
                res = cli.simple_query(stmt)
                if res.get("error_message"):
                    raise AssertionError(
                        f"PG setup failed: {stmt!r} -> {res.get('sqlstate')} {res.get('error_message')}"
                    )
            out = []
            for q in queries:
                res = cli.simple_query(q)
                if res.get("error_message"):
                    raise AssertionError(
                        f"PG query failed: {q!r} -> {res.get('sqlstate')} {res.get('error_message')}"
                    )
                out.append((list(res["columns"]), [list(r) for r in res["rows"]]))
            return out
        finally:
            cli.close()


def _eval_queries_art(
    setup_sql: list[str], queries: list[str]
) -> list[tuple[list[str], list[list[str | None]]]]:
    def _esc(s: str) -> str:
        return s.replace("\\", "\\\\").replace('"', '\\"')

    setup_forms = "\n".join(f'  (asql.exec:execute-sql db "{_esc(s)}")' for s in setup_sql)
    query_forms = "\n".join(
        f'''  (handler-case
      (let ((r (asql.exec:execute-sql db "{_esc(q)}")))
        (let ((cols (asql.exec::exec-result-columns r))
              (rows (asql.exec::exec-result-rows r)))
          (format t "Q~C{i}~C~{{~A~^,~}}~%" #\\Tab #\\Tab cols)
          (dolist (row rows)
            (format t "R~C{i}~C~{{~A~^|~}}~%" #\\Tab #\\Tab
                    (mapcar (lambda (v)
                              (cond ((asql.exec::sql-null-p v) "<NULL>")
                                    ((stringp v) v)
                                    ((eq v t) "t")
                                    ((null v) "f")
                                    (t (asql.exec::sql-to-text v))))
                            row)))))
    (error (e)
      (format t "ERR~C{i}~C~A~%" #\\Tab #\\Tab (princ-to-string e))))'''
        for i, q in enumerate(queries)
    )
    body = f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* :postgres))
{setup_forms}
{query_forms}
)"""
    out = _run_lisp(body)
    cols_map: dict[int, list[str]] = {}
    rows_map: dict[int, list[list[str | None]]] = {i: [] for i in range(len(queries))}
    for line in out.splitlines():
        if line.startswith("ERR\t"):
            _, idx, msg = line.split("\t", 2)
            raise AssertionError(f"arterial query {queries[int(idx)]!r} failed: {msg}")
        elif line.startswith("Q\t"):
            parts = line.split("\t", 2)
            idx = int(parts[1])
            cols_map[idx] = parts[2].split(",") if len(parts) > 2 and parts[2] else []
        elif line.startswith("R\t"):
            parts = line.split("\t", 2)
            idx = int(parts[1])
            raw = parts[2].split("|") if len(parts) > 2 else [""]
            rows_map[idx].append([None if x == "<NULL>" else x for x in raw])
    return [(cols_map.get(i, []), rows_map[i]) for i in range(len(queries))]


def _eval_error_code_art(sql: str) -> str:
    esc = sql.replace("\\", "\\\\").replace('"', '\\"')
    body = f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* :postgres))
  (handler-case
      (progn
        (asql.exec:execute-sql db "{esc}")
        (format t "KV~Ccode~COK~%" #\\Tab #\\Tab))
    (asql.util:asql-error (e)
      (format t "KV~Ccode~C~A~%" #\\Tab #\\Tab (asql.util:asql-error-code e)))
    (error (e)
      (format t "KV~Ccode~COTHER:~A~%" #\\Tab #\\Tab (princ-to-string e)))))"""
    return _parse_kv_lines(_run_lisp(body))["code"]


class TestPgW30S114SelectUnnest(unittest.TestCase):
    def test_select_unnest_matches_pg17(self) -> None:
        setup = [
            "CREATE TABLE t_un (id INT, tags TEXT[])",
            "INSERT INTO t_un VALUES (1, ARRAY['a','b']), (2, ARRAY[]::text[]), (3, NULL), (4, ARRAY['c', NULL])",
        ]
        queries = [
            "SELECT unnest(ARRAY[1,2,3])",
            "SELECT unnest(ARRAY[1,2,3,4.5]::float8[])",
            "SELECT unnest(ARRAY[1,2,3,4.5]::numeric[])",
            "SELECT unnest(ARRAY[1,2,3,NULL,4,NULL,NULL,5,6])",
            "SELECT unnest(ARRAY[1,2,3,NULL,4,NULL,NULL,5,6]::text[])",
            "SELECT abs(unnest(ARRAY[1,2,NULL,-3]))",
            "SELECT unnest('{}'::int[])",
            "SELECT unnest(NULL::int[])",
            "SELECT * FROM unnest('{}'::int[])",
            "SELECT * FROM unnest(NULL::int[])",
            "SELECT unnest(ARRAY[1,2,3]) AS a, unnest(ARRAY[10,20]) AS b",
            "SELECT unnest(ARRAY[1,2,3]) AS a, generate_series(1,2) AS g",
            "SELECT id, unnest(tags) AS tag FROM t_un ORDER BY id, tag NULLS LAST",
            "SELECT unnest(ARRAY[1,2,3,4]) AS u LIMIT 2 OFFSET 1",
        ]
        pg_res = _eval_queries_pg(setup, queries)
        art_res = _eval_queries_art(setup, queries)
        for q, (pg_cols, pg_rows), (art_cols, art_rows) in zip(queries, pg_res, art_res):
            with self.subTest(query=q):
                self.assertEqual(art_cols, pg_cols, f"column mismatch for {q}")
                self.assertEqual(art_rows, pg_rows, f"row mismatch for {q}")

    def test_select_unnest_errors(self) -> None:
        self.assertEqual(_eval_error_code_art("SELECT unnest()"), "42883")
        self.assertEqual(_eval_error_code_art("SELECT unnest(ARRAY[1], ARRAY[2])"), "42883")
        self.assertEqual(
            _eval_error_code_art("SELECT unnest(ARRAY[generate_series(1,2)])"),
            "0A000",
        )


if __name__ == "__main__":
    unittest.main()
