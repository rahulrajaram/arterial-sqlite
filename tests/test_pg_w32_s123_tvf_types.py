"""Wave 32 Slice S123: PG SELECT TVF composite type resolution & JSON SRFs.

Covers:
- %tvf-resolve-table-cols falling back to S115 CREATE TYPE composite catalog
  for json_populate_record(NULL::ctype, ...), jsonb_populate_record,
  json_populate_recordset, jsonb_populate_recordset (including pg_temp shadow
  and schema-qualified names, plus 42704 for unknown types).
- ROW(...)::ctype base row evaluation for json(b)_populate_record*(...).
- NULL::record with AS (col type, ...) allowed (fixes 42601), without AS -> 0A000.
- PG JSON/JSONB SRFs in SELECT list: json(b)_object_keys,
  json(b)_array_elements(_text), json(b)_each(_text).
- SQLite parity preserved (PG-only behavior gated on postgres-dialect-p).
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


def _lisp_escape(s: str) -> str:
    return s.replace("\\", "\\\\").replace('"', '\\"')


def _run_lisp(body: str, dialect: str = "pg") -> str:
    arterial = _find_arterial()
    load_lisp = str(REPO_ROOT / "load.lisp")
    script = f'(load "{_lisp_escape(load_lisp)}")\n{body}\n'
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


def _eval_arterial(setup_sql: list[str], queries: list[str], dialect: str = "pg") -> dict[str, str]:
    dlisp = ":postgres" if dialect == "pg" else ":sqlite"
    setup_forms = "\n".join(f'  (asql.exec:execute-sql db "{_lisp_escape(q)}")' for q in setup_sql)
    query_forms = "\n".join(
        f"""  (handler-case
      (let* ((res (asql.exec:execute-sql db "{_lisp_escape(q)}"))
             (rows (if (asql.exec::exec-result-p res)
                       (asql.exec::exec-result-rows res)
                       nil)))
        (format t "KV~Cq~D~COK:~{{~A~^|~}}~%" #\\Tab {i} #\\Tab
                (mapcar (lambda (r)
                          (format nil "~{{~A~^,~}}"
                                  (mapcar (lambda (v)
                                            (if (asql.exec::sql-null-p v) "NULL" (asql.exec::sql-to-text v)))
                                          r)))
                        rows)))
    (asql.util:asql-error (e)
      (format t "KV~Cq~D~CERR:~A~%" #\\Tab {i} #\\Tab (asql.util:asql-error-code e))))"""
        for i, q in enumerate(queries)
    )
    body = f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* {dlisp}))
{setup_forms}
{query_forms})"""
    return _parse_kv_lines(_run_lisp(body, dialect=dialect))


class TestPgW32S123TvfTypes(unittest.TestCase):
    def test_composite_type_tvf_and_record_casts_pg(self) -> None:
        setup = [
            "CREATE TYPE jpop AS (a text, b int, c timestamp);",
            "CREATE TYPE jpop2 AS (a int, b json, c int, d int);",
            "CREATE TYPE pg_temp.jshadow AS (x int, y text);",
            "CREATE TYPE public.jshadow AS (x text, y int);",
        ]
        queries = [
            "SELECT * FROM json_populate_record(NULL::jpop, '{\"a\":\"blurfl\",\"x\":43.2}') q",
            "SELECT * FROM jsonb_populate_record(NULL::jpop, '{\"a\":\"blurfl\",\"b\":7}') q",
            "SELECT * FROM json_populate_record(ROW('x',3,'2012-12-31 15:30:56')::jpop, '{\"a\":\"blurfl\",\"x\":43.2}') q",
            "SELECT * FROM jsonb_populate_record(ROW('x',3,'2012-12-31 15:30:56')::jpop, '{}') q",
            "SELECT * FROM json_populate_recordset(NULL::jpop2, '[{\"a\":2,\"c\":3,\"b\":{\"z\":4},\"d\":6}]') q",
            "SELECT * FROM jsonb_populate_recordset(NULL::jpop, '[{\"a\":\"blurfl\"},{\"b\":3}]') q",
            "SELECT * FROM json_populate_record(NULL::jshadow, '{\"x\":1,\"y\":\"hi\"}') q",
            "SELECT * FROM json_populate_record(NULL::public.jshadow, '{\"x\":\"hi\",\"y\":2}') q",
            "SELECT * FROM json_populate_record(NULL::no_such_type, '{}') q",
            "SELECT * FROM json_populate_record(NULL::record, '{\"x\": 776}') AS (x int, y int)",
            "SELECT * FROM jsonb_populate_recordset(NULL::record, '[{\"x\": 1},{\"x\": 2, \"y\": 9}]') AS (x int, y int)",
            "SELECT json_populate_record(NULL::record, '{\"x\": 0}')",
        ]
        kv = _eval_arterial(setup, queries, dialect="pg")
        self.assertEqual(kv.get("q0"), "OK:blurfl,NULL,NULL")
        self.assertEqual(kv.get("q1"), "OK:blurfl,7,NULL")
        self.assertEqual(kv.get("q2"), "OK:blurfl,3,2012-12-31 15:30:56")
        self.assertEqual(kv.get("q3"), "OK:x,3,2012-12-31 15:30:56")
        self.assertEqual(kv.get("q4"), "OK:2,{\"z\":4},3,6")
        self.assertEqual(kv.get("q5"), "OK:blurfl,NULL,NULL|NULL,3,NULL")
        self.assertEqual(kv.get("q6"), "OK:1,hi")
        self.assertEqual(kv.get("q7"), "OK:hi,2")
        self.assertEqual(kv.get("q8"), "ERR:42704")
        self.assertEqual(kv.get("q9"), "OK:776,NULL")
        self.assertEqual(kv.get("q10"), "OK:1,NULL|2,9")
        # Scalar json_populate_record is not implemented yet -> 42883
        self.assertIn(kv.get("q11"), ("ERR:42883", "ERR:0A000"))

    def test_select_list_json_srfs_parity_with_pg(self) -> None:
        setup = [
            "CREATE TABLE docs (id int, doc json, docb jsonb);",
            "INSERT INTO docs VALUES (1, '{\"a\":1,\"b\":2}', '{\"x\":10,\"y\":20}');",
        ]
        queries = [
            "SELECT json_object_keys(doc) FROM docs",
            "SELECT jsonb_object_keys(docb) FROM docs",
            "SELECT json_array_elements('[1,true,null,\"s\"]')",
            "SELECT json_array_elements_text('[1,true,null,\"s\"]')",
            "SELECT jsonb_array_elements('[1,true,null,\"s\"]')",
            "SELECT jsonb_array_elements_text('[1,true,null,\"s\"]')",
            "SELECT json_each('{\"f1\":[1,2],\"f2\":null}')",
            "SELECT json_each_text('{\"f1\":\"hi\",\"f2\":null}')",
            "SELECT jsonb_each('{\"f1\":[1,2],\"f2\":null}')",
            "SELECT jsonb_each_text('{\"f1\":\"hi\",\"f2\":null}')",
        ]
        art_kv = _eval_arterial(setup, queries, dialect="pg")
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
                    pg_rows = "|".join(
                        ",".join("NULL" if v is None else str(v) for v in r)
                        for r in res["rows"]
                    )
                    self.assertEqual(art_kv.get(f"q{i}"), f"OK:{pg_rows}", f"Mismatch on {q}")
            finally:
                cli.close()

    def test_sqlite_dialect_unchanged(self) -> None:
        kv = _eval_arterial(
            [],
            [
                "SELECT * FROM json_populate_record(NULL::no_such_type, '{}')",
                "SELECT json_object_keys('{\"a\":1}')",
            ],
            dialect="sqlite",
        )
        self.assertEqual(kv.get("q0"), "ERR:42601")
        self.assertEqual(kv.get("q1"), "ERR:42883")


if __name__ == "__main__":
    unittest.main()
