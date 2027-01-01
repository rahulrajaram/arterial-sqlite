#!/usr/bin/env python3
"""Wave 22 (S66): PostgreSQL 17.12 JSON parity & SQLite JSON1 preservation tests.

Runs side-by-side differential checks against live PostgreSQL 17.12 over pgwire
for json_object(), -> / ->>, and json_array_length(), and verifies SQLite JSON1
semantics are preserved when ASQL_DIALECT=sqlite.
"""
from __future__ import annotations

import os
import shutil
import signal
import subprocess
import tempfile
import unittest

from tests.pg_oracle import (
    PG_DEFAULT_DB,
    PG_DEFAULT_HOST,
    PG_DEFAULT_USER,
    PG_SERVER_STOP_TIMEOUT_S,
    PgWireClient,
    _pick_free_port,
    _start_arterial_server,
)
from tests.test_pg_fk_default import _run_eval

REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
ARTERIAL_BIN = os.environ.get("ARTERIAL", os.environ.get("ARTERIAL_BIN", "arterial"))
PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)
PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)


def _start_pg_server(pgdata: str) -> tuple[subprocess.Popen[bytes] | None, int, dict[str, str]]:
    env = os.environ.copy()
    if PG_LIB:
        old = env.get("LD_LIBRARY_PATH", "")
        env["LD_LIBRARY_PATH"] = f"{PG_LIB}:{old}" if old else PG_LIB
    initdb = os.path.join(PG_BIN, "initdb")
    pg_ctl = os.path.join(PG_BIN, "pg_ctl")
    subprocess.run(
        [initdb, "-D", pgdata, "-U", PG_DEFAULT_USER, "--auth=trust", "-A", "trust"],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    port = _pick_free_port()
    subprocess.run(
        [
            pg_ctl,
            "-D",
            pgdata,
            "-o",
            f"-p {port} -k {pgdata} -h {PG_DEFAULT_HOST}",
            "-l",
            os.path.join(pgdata, "pg.log"),
            "-w",
            "start",
        ],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    return None, port, env


class TestPgJsonS66(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
        if not os.path.isdir(base_tmp):
            base_tmp = tempfile.gettempdir()
        cls.workdir = tempfile.mkdtemp(prefix="asql_s66_json_", dir=base_tmp)
        cls.pgdata = os.path.join(cls.workdir, "pgdata")
        cls.artdb = os.path.join(cls.workdir, "art.db")

        _, cls.pg_port, cls.pg_env = _start_pg_server(cls.pgdata)
        cls.art_proc, cls.art_port = _start_arterial_server(
            REPO_ROOT, ARTERIAL_BIN, cls.artdb
        )
        cls.pg_client = PgWireClient(
            PG_DEFAULT_HOST, cls.pg_port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
        )
        cls.art_client = PgWireClient(
            PG_DEFAULT_HOST, cls.art_port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
        )

    @classmethod
    def tearDownClass(cls) -> None:
        for attr in ("pg_client", "art_client"):
            c = getattr(cls, attr, None)
            if c is not None:
                try:
                    c.close()
                except Exception:
                    pass
        if getattr(cls, "art_proc", None) is not None and cls.art_proc.poll() is None:
            cls.art_proc.send_signal(signal.SIGTERM)
            try:
                cls.art_proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
            except subprocess.TimeoutExpired:
                cls.art_proc.kill()
                cls.art_proc.wait(timeout=5)
        if getattr(cls, "pgdata", None) and os.path.isdir(cls.pgdata):
            subprocess.run(
                [os.path.join(PG_BIN, "pg_ctl"), "-D", cls.pgdata, "-m", "immediate", "-w", "stop"],
                env=getattr(cls, "pg_env", os.environ),
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                check=False,
            )
        if getattr(cls, "workdir", None):
            shutil.rmtree(cls.workdir, ignore_errors=True)

    def assert_pg_parity(self, sql: str) -> None:
        pg_res = self.pg_client.simple_query(sql)
        art_res = self.art_client.simple_query(sql)
        self.assertEqual(
            art_res["sqlstate"],
            pg_res["sqlstate"],
            f"SQLSTATE mismatch for {sql!r}: PG={pg_res} ART={art_res}",
        )
        if pg_res["sqlstate"] is None:
            self.assertEqual(
                art_res["rows"],
                pg_res["rows"],
                f"Row mismatch for {sql!r}: PG={pg_res} ART={art_res}",
            )

    def test_pg_json_object_valid_cases(self) -> None:
        queries = [
            "SELECT json_object()",
            "SELECT json_object('{}')",
            "SELECT json_object('{{},{}}')",
            "SELECT json_object('{{{}}}')",
            "SELECT json_object('{}', '{}')",
            "SELECT json_object(NULL)",
            "SELECT json_object('{a,1}', NULL)",
            "SELECT json_object(NULL, '{a,1}')",
            "SELECT json_object('{a,1,b,2,3,NULL,\"d e f\",\"a b c\"}')",
            "SELECT json_object('{{a,1},{b,2},{3,NULL},{\"d e f\",\"a b c\"}}')",
            "SELECT json_object('{a,b,c,\"d e f\"}','{1,2,3,\"a b c\"}')",
            "SELECT json_object('{a,b,\"\",\"d e f\"}','{1,2,3,\"a b c\"}')",
            "SELECT json_object('[1:2]={a,b}', '[3:4]={1,2}')",
            "SELECT json_object('[1:1][1:2]={{a,1}}')",
            "SELECT json_object('[2]={a,1}')",
            "SELECT json_object('{a,1,a,2}')",
            "SELECT json_object('{\"NULL\",1}')",
            "SELECT json_object('{\\NULL, 1}')",
            "SELECT json_object('{a, \"\"}')",
            "SELECT json_object('{\"a\\nb\", 1}')",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_pg_json_object_error_cases(self) -> None:
        queries = [
            "SELECT json_object('{a,b,c}')",
            "SELECT json_object('{{a},{b}}')",
            "SELECT json_object('{{a,b,c},{b,c,d}}')",
            "SELECT json_object('{{{a,b},{c,d}},{{b,c},{d,e}}}')",
            "SELECT json_object('{{a,1},{b,2}}', '{{a,1},{b,2}}')",
            "SELECT json_object('{a,b,c,\"d e f\",g}','{1,2,3,\"a b c\"}')",
            "SELECT json_object('{a,b,c,\"d e f\"}','{1,2,3,\"a b c\",g}')",
            "SELECT json_object('{}', '{1}')",
            "SELECT json_object('{1}', '{}')",
            "SELECT json_object('{a,b,NULL,\"d e f\"}','{1,2,3,\"a b c\"}')",
            "SELECT json_object('{null,1}')",
            "SELECT json_object('a', 'b')",
            "SELECT json_object('{{a,b},{c}}')",
            "SELECT json_object('{{a,b},{}}')",
            "SELECT json_object('{a,,b,c}')",
            "SELECT json_object('[1:1]={}')",
            "SELECT json_object('[1:0]={}')",
            "SELECT json_object('a', 'b', 'c', 'd')",
            "SELECT json_object(1, 2)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_pg_json_arrow_parity(self) -> None:
        # Compare using explicit ::json on PG side and plain text on ART side where
        # ::json cast is not yet wired, plus direct untyped/table cases.
        pairs = [
            ("SELECT '{\"a\":1,\"a\":2,\"a\":3}'::json -> 'a'",
             "SELECT '{\"a\":1,\"a\":2,\"a\":3}' -> 'a'"),
            ("SELECT '{\"a\":1,\"a\":2,\"a\":3}'::json ->> 'a'",
             "SELECT '{\"a\":1,\"a\":2,\"a\":3}' ->> 'a'"),
            ("SELECT '{\"$foo\":1,\"$.a\":2}'::json -> '$foo'",
             "SELECT '{\"$foo\":1,\"$.a\":2}' -> '$foo'"),
            ("SELECT '{\"$foo\":1,\"$.a\":2}'::json ->> '$.a'",
             "SELECT '{\"$foo\":1,\"$.a\":2}' ->> '$.a'"),
            ("SELECT '{\"a\":true,\"b\":false}'::json -> 'a'",
             "SELECT '{\"a\":true,\"b\":false}' -> 'a'"),
            ("SELECT '{\"a\":true,\"b\":false}'::json ->> 'a'",
             "SELECT '{\"a\":true,\"b\":false}' ->> 'a'"),
            ("SELECT '{\"a\":true,\"b\":false}'::json ->> 'b'",
             "SELECT '{\"a\":true,\"b\":false}' ->> 'b'"),
            ("SELECT '{\"a\":123.00,\"b\":1e5,\"c\":1e999}'::json ->> 'a'",
             "SELECT '{\"a\":123.00,\"b\":1e5,\"c\":1e999}' ->> 'a'"),
            ("SELECT '{\"a\":123.00,\"b\":1e5,\"c\":1e999}'::json ->> 'b'",
             "SELECT '{\"a\":123.00,\"b\":1e5,\"c\":1e999}' ->> 'b'"),
            ("SELECT '{\"a\":123.00,\"b\":1e5,\"c\":1e999}'::json ->> 'c'",
             "SELECT '{\"a\":123.00,\"b\":1e5,\"c\":1e999}' ->> 'c'"),
            ("SELECT '{\"a\":null}'::json -> 'a'",
             "SELECT '{\"a\":null}' -> 'a'"),
            ("SELECT '{\"a\":null}'::json ->> 'a'",
             "SELECT '{\"a\":null}' ->> 'a'"),
            ("SELECT '{\"0\":\"zero\"}'::json -> 0",
             "SELECT '{\"0\":\"zero\"}' -> 0"),
            ("SELECT '{\"0\":\"zero\"}'::json -> '0'",
             "SELECT '{\"0\":\"zero\"}' -> '0'"),
            ("SELECT '[10,20,30]'::json -> '0'",
             "SELECT '[10,20,30]' -> '0'"),
            ("SELECT '[10,20,30]'::json -> -1",
             "SELECT '[10,20,30]' -> -1"),
            ("SELECT '[10,20,30]'::json -> -4",
             "SELECT '[10,20,30]' -> -4"),
            ("SELECT '{\"a\":\"\\uD83D\\uDE00\"}'::json ->> 'a'",
             "SELECT '{\"a\":\"\\uD83D\\uDE00\"}' ->> 'a'"),
            # Error parity
            ("SELECT 'bad'::json -> 'a'",
             "SELECT 'bad' -> 'a'"),
            ("SELECT '{\"a\":\"\\u0000\"}'::json -> 'a'",
             "SELECT '{\"a\":\"\\u0000\"}' -> 'a'"),
            ("SELECT '{\"a\":1,\"b\":\"\\u0000\"}'::json -> 'a'",
             "SELECT '{\"a\":1,\"b\":\"\\u0000\"}' -> 'a'"),
            ("SELECT '{\"a\":\"\\uD800\"}'::json -> 'a'",
             "SELECT '{\"a\":\"\\uD800\"}' -> 'a'"),
            ("SELECT '{\"a\":\"\\uDC00\"}'::json ->> 'a'",
             "SELECT '{\"a\":\"\\uDC00\"}' ->> 'a'"),
            ("SELECT '[1,2]'::json -> 1.5",
             "SELECT '[1,2]' -> 1.5"),
        ]
        for pg_sql, art_sql in pairs:
            with self.subTest(art_sql=art_sql):
                pg_res = self.pg_client.simple_query(pg_sql)
                art_res = self.art_client.simple_query(art_sql)
                self.assertEqual(
                    art_res["sqlstate"],
                    pg_res["sqlstate"],
                    f"SQLSTATE mismatch for {art_sql!r}: PG={pg_res} ART={art_res}",
                )
                if pg_res["sqlstate"] is None:
                    self.assertEqual(
                        art_res["rows"],
                        pg_res["rows"],
                        f"Row mismatch for {art_sql!r}: PG={pg_res} ART={art_res}",
                    )

    def test_pg_json_array_length_parity(self) -> None:
        queries = [
            "SELECT json_array_length('[1,2,3]')",
            "SELECT json_array_length('[]')",
            "SELECT json_array_length('[1e999]')",
            "SELECT json_array_length('[\"\\u0000\"]')",
            "SELECT json_array_length('[\"\\uD800\"]')",
            "SELECT json_array_length(NULL)",
            "SELECT json_array_length('{\"a\":1}')",
            "SELECT json_array_length('4')",
            "SELECT json_array_length('bad')",
            "SELECT json_array_length('[1,2]', '$')",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_sqlite_json1_preserved(self) -> None:
        checks = [
            ("SELECT json_object('a', 1, 'b', NULL, 'c', 'hi');",
             '{"a":1,"b":null,"c":"hi"}'),
            ("SELECT json_object();", "{}"),
            ("SELECT '{\"a\":1,\"a\":2}' -> 'a';", "1"),
            ("SELECT '{\"a\":true}' ->> 'a';", "1"),
            ("SELECT '{\"a\":[10,20]}' -> '$.a[1]';", "20"),
            ("SELECT json_extract('{\"a\":123.00}', '$.a');", "123.0"),
            ("SELECT json_array_length('{\"a\":1}');", "0"),
            ("SELECT json_array_length('[1,2,3]', '$');", "3"),
            ("SELECT json_set('{\"a\":1}', '$.b', 2);", '{"a":1,"b":2}'),
            ("SELECT json_valid('{\"a\":1}');", "1"),
        ]
        for sql, expected in checks:
            with self.subTest(sql=sql):
                res = _run_eval(REPO_ROOT, sql, "sqlite")
                self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
                self.assertEqual(res.stdout.strip(), expected)

        # SQLite malformed JSON keeps working without 22P02 requirement and raises error
        bad = _run_eval(REPO_ROOT, "SELECT json_valid('bad');", "sqlite")
        self.assertEqual(bad.returncode, 0, bad.stdout + bad.stderr)
        self.assertEqual(bad.stdout.strip(), "0")


if __name__ == "__main__":
    unittest.main()
