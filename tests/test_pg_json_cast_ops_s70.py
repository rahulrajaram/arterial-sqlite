#!/usr/bin/env python3
"""Wave 22 (S70): PG 17.12 JSON/JSONB CAST & operators differential tests."""

from __future__ import annotations

from contextlib import contextmanager
import os
import pathlib
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""
PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)
PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402
from test_pg_s65_notes import _start_server, _stop_server  # noqa: E402


def _start_pg_server(pgdata: str) -> tuple[int, dict[str, str]]:
    env = os.environ.copy()
    if PG_LIB:
        old = env.get("LD_LIBRARY_PATH", "")
        env["LD_LIBRARY_PATH"] = f"{PG_LIB}:{old}" if old else PG_LIB
    subprocess.run(
        [
            os.path.join(PG_BIN, "initdb"),
            "-D",
            pgdata,
            "-U",
            pg_oracle.PG_DEFAULT_USER,
            "--auth=trust",
            "-A",
            "trust",
        ],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    port = pg_oracle._pick_free_port()
    subprocess.run(
        [
            os.path.join(PG_BIN, "pg_ctl"),
            "-D",
            pgdata,
            "-o",
            f"-p {port} -k {pgdata} -h {pg_oracle.PG_DEFAULT_HOST}",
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
    return port, env


def _extended_query(
    client: pg_oracle.PgWireClient,
    sql: str,
    params: list[str | None],
    param_oids: list[int] | None = None,
) -> dict[str, object]:
    name = b""
    oids = param_oids or [0] * len(params)
    parse_payload = (
        name
        + sql.encode("utf-8")
        + b"\x00"
        + struct.pack("!H", len(oids))
        + b"".join(struct.pack("!I", oid) for oid in oids)
    )
    bind_parts = [
        name,
        name,
        struct.pack("!H", 0),
        struct.pack("!H", len(params)),
    ]
    for p in params:
        if p is None:
            bind_parts.append(struct.pack("!i", -1))
        else:
            raw = p.encode("utf-8")
            bind_parts.append(struct.pack("!i", len(raw)) + raw)
    bind_parts.append(struct.pack("!H", 0))
    bind_payload = b"".join(bind_parts)

    client._send_msg(b"P", parse_payload)
    client._send_msg(b"B", bind_payload)
    client._send_msg(b"D", b"P" + name)
    client._send_msg(b"E", name + struct.pack("!I", 0))
    client._send_msg(b"S", b"")

    columns: list[str] | None = None
    rows: list[list[str | None]] = []
    sqlstate: str | None = None
    err_msg: str | None = None
    while True:
        tag, payload = client._recv_msg()
        if tag == b"T":
            columns = pg_oracle._parse_row_description(payload)
        elif tag == b"D":
            rows.append(pg_oracle._parse_data_row(payload))
        elif tag == b"E":
            fields = pg_oracle._parse_error_fields(payload)
            sqlstate = fields.get("C")
            err_msg = fields.get("M")
        elif tag == b"Z":
            break
    return {
        "columns": columns,
        "rows": rows,
        "sqlstate": sqlstate,
        "error_message": err_msg,
    }


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL)
    and pathlib.Path(DEFAULT_ARTERIAL).is_file()
    and pathlib.Path(os.path.join(PG_BIN, "initdb")).is_file(),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgJsonCastAndOpsS70(unittest.TestCase):
    art_pg_proc: subprocess.Popen[bytes] | None = None
    art_pg_port: int = 0
    art_sq_proc: subprocess.Popen[bytes] | None = None
    art_sq_port: int = 0
    pg17_port: int = 0
    pg17_env: dict[str, str] = {}
    pg17_dir: str = ""
    tmpdir: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        cls.tmpdir = tempfile.mkdtemp(prefix="asql-s70-")
        cls.pg17_dir = os.path.join(cls.tmpdir, "pg17")
        try:
            cls.art_pg_proc, cls.art_pg_port = _start_server(
                os.path.join(cls.tmpdir, "art_pg.db"), "pg"
            )
            cls.art_sq_proc, cls.art_sq_port = _start_server(
                os.path.join(cls.tmpdir, "art_sq.db"), "sqlite"
            )
            cls.pg17_port, cls.pg17_env = _start_pg_server(cls.pg17_dir)
        except BaseException:
            cls.tearDownClass()
            raise

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.pg17_port:
            subprocess.run(
                [os.path.join(PG_BIN, "pg_ctl"), "-D", cls.pg17_dir, "-m", "immediate", "stop"],
                env=cls.pg17_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
            cls.pg17_port = 0
        for proc in (cls.art_pg_proc, cls.art_sq_proc):
            if proc is not None:
                _stop_server(proc)
        cls.art_pg_proc = None
        cls.art_sq_proc = None
        if cls.tmpdir:
            shutil.rmtree(cls.tmpdir, ignore_errors=True)
            cls.tmpdir = ""

    @contextmanager
    def _clients(self):
        art = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        pg = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.pg17_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield art, pg
        finally:
            art.close()
            pg.close()

    @contextmanager
    def _sq(self):
        c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_sq_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield c
        finally:
            c.close()

    def _assert_matches_pg(self, queries: list[str]) -> None:
        with self._clients() as (art, pg):
            for sql in queries:
                with self.subTest(sql=sql):
                    r_pg = pg.simple_query(sql)
                    r_art = art.simple_query(sql)
                    self.assertEqual(
                        r_art["sqlstate"],
                        r_pg["sqlstate"],
                        f"SQLSTATE mismatch for {sql!r}: art={r_art} vs pg={r_pg}",
                    )
                    if r_pg["sqlstate"] is None:
                        self.assertEqual(
                            r_art["columns"],
                            r_pg["columns"],
                            f"Column mismatch for {sql!r}",
                        )
                        self.assertEqual(
                            r_art["rows"],
                            r_pg["rows"],
                            f"Rows mismatch for {sql!r}",
                        )

    def test_json_and_jsonb_casts_match_pg17(self) -> None:
        nested_100 = "[" * 100 + "]" * 100
        self._assert_matches_pg([
            "SELECT '\"\"'::json",
            "SELECT $$''$$::json",
            "SELECT '\"abc'::json",
            "SELECT '\"\\v\"'::json",
            "SELECT '1'::json, '0'::json, '01'::json",
            "SELECT '9223372036854775808'::json, '1e100'::json, '1e1000'::json",
            f"SELECT '{nested_100}'::json",
            "SELECT repeat('[', 1000)::json",
            "SELECT '{\"b\": 1, \"a\": 2, \"b\": 3}'::json",
            "SELECT ' true '::json, 'true false'::json, ''::json, '   '::json",
            "SELECT '\"\\u0000\"'::json, '\"\\uD800\"'::json",
            "SELECT json '{\"x\": 1}'",
            "SELECT CAST('{\"x\": 1}' AS json)",
            "SELECT '{\"b\": 1, \"a\": 2, \"b\": 3}'::jsonb",
            "SELECT '{\"aa\":1,\"\\u00e9\":2,\"a\":3}'::jsonb",
            "SELECT '{\"\\uD83D\\uDE00\":1}'::jsonb",
            "SELECT '1.2300e2'::jsonb, '1e2'::jsonb, '0.00'::jsonb, '-0'::jsonb, '0e100'::jsonb",
            "SELECT '1e1000000'::jsonb",
            "SELECT '\"\\u0000\"'::jsonb",
            "SELECT '\"\\uD800\"'::jsonb",
            "SELECT '{\"a\": \"\\u0000\"}'::jsonb",
            "SELECT jsonb '{\"x\": 1}'",
            "SELECT CAST('{\"x\": 1}' AS jsonb)",
            "SELECT '{\"a\":1}'::json::jsonb, '{\"a\":1}'::jsonb::json",
            "SELECT '{\"a\":1}'::json::text, '{\"a\":1}'::jsonb::text",
            "SELECT '{\"a\":1}'::varchar::jsonb, '{\"a\":1}'::text::json",
            "SELECT NULL::json, NULL::jsonb, NULL::text::json, NULL::json::jsonb",
            "SELECT 123::json, 123::jsonb, true::json, true::jsonb, 1.5::json, NULL::int::json",
            "SELECT '1'::json::int, 'true'::json::bool",
            "SELECT '12345.05'::jsonb::int2, '12345.5'::jsonb::int4, '-12345.5'::jsonb::int8",
            "SELECT '12345.0000000000000000000000000000000000000000000005'::jsonb::numeric",
            "SELECT '12345.0000000000000000000000000000000000000000000005'::jsonb::int2",
            "SELECT 'true'::jsonb::bool, '[]'::jsonb::bool, '\"hello\"'::jsonb::int4, '{}'::jsonb::numeric",
        ])

    def test_jsonb_contains_and_exists_operators_match_pg17(self) -> None:
        self._assert_matches_pg([
            "SELECT '{\"a\":\"b\", \"b\":1, \"c\":null}'::jsonb @> '{\"a\":\"b\", \"c\":null}'",
            "SELECT '{\"a\":\"b\", \"b\":1, \"c\":null}'::jsonb @> '{\"g\":null}'",
            "SELECT '[1,2]'::jsonb @> '[1,2,2]'::jsonb",
            "SELECT '[[1,2]]'::jsonb @> '[[1,2,2]]'::jsonb",
            "SELECT '[5]'::jsonb @> '5'",
            "SELECT '[[5]]'::jsonb @> '5'::jsonb",
            "SELECT '[{\"a\":1}]'::jsonb @> '{\"a\":1}'::jsonb",
            "SELECT '{\"a\":1}'::jsonb @> '{\"a\":1.0}'::jsonb",
            "SELECT '{\"a\":\"b\"}'::jsonb <@ '{\"a\":\"b\", \"b\":1}'",
            "SELECT '{\"a\":1}'::jsonb @> NULL, NULL::jsonb @> '{\"a\":1}'::jsonb",
            "SELECT '{\"a\":1}'::jsonb @> '{\"a\":1}'::json",
            "SELECT '{\"a\":1}' @> '{\"a\":1}'",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ? 'a'",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ? 'c'",
            "SELECT '[\"1\", 2, \"foo\"]'::jsonb ? '1'",
            "SELECT '[\"1\", 2, \"foo\"]'::jsonb ? '2'",
            "SELECT '\"hello\"'::jsonb ? 'hello'",
            "SELECT '123'::jsonb ? '123'",
            "SELECT '{\"a\":1}' ? 'a'",
            "SELECT '{\"a\":1}'::jsonb ? NULL, NULL::jsonb ? 'a'",
            "SELECT '{\"a\":1}'::jsonb ? 1",
            "SELECT '{\"a\":1}'::json ? 'a'",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?| ARRAY['c','a']",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?| ARRAY['c','d']",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?| ARRAY['a', NULL]",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?| ARRAY[NULL]::text[]",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?| '{}'::text[]",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?| NULL::text[]",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?& ARRAY['a','b']",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?& ARRAY['a', NULL]",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?& ARRAY['c', NULL]",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?& '{}'::text[]",
            "SELECT jsonb '{\"a\":null, \"b\":\"qq\"}' ?& NULL::text[]",
            "SELECT '{\"1\":1}'::jsonb ?| ARRAY[1]",
        ])

    def test_json_path_extract_and_delete_operators_match_pg17(self) -> None:
        self._assert_matches_pg([
            "SELECT '{\"f2\":{\"f3\":1},\"f4\":{\"f5\":99,\"f6\":\"stringy\"}}'::json #> array['f4','f6']",
            "SELECT '{\"f2\":{\"f3\":1},\"f4\":{\"f5\":99,\"f6\":\"stringy\"}}'::json #>> array['f4','f6']",
            "SELECT '{\"a\": [1, 2]}'::json #> '{a}', '{\"a\": [1, 2]}'::json #>> '{a}'",
            "SELECT '{\"a\": [1, 2]}'::jsonb #> '{a}', '{\"a\": [1, 2]}'::jsonb #>> '{a}'",
            "SELECT '{\"a\": \"hi\"}'::json #> '{}', '{\"a\": \"hi\"}'::json #>> '{}'",
            "SELECT '\"foo\"'::jsonb #>> '{}', 'null'::jsonb #>> '{}', 'null'::json #>> '{}'",
            "SELECT '{\"a\": [10, 20]}'::json #> '{a, -1}', '{\"a\": [10, 20]}'::jsonb #> '{a, -1}'",
            "SELECT '{\"a\": 1}'::jsonb #> ARRAY['a', NULL], '{\"a\": 1}'::jsonb #> '{{a}}'",
            "SELECT '{\"a\": \"\\u0000\"}'::json #> '{a}'",
            "SELECT '{\"a\": \"\\u0000\"}'::json #>> '{a}'",
            "SELECT '{\"a\": \"\\uD800\"}'::json #>> '{a}'",
            "SELECT '{\"a\": 1}' #> '{a}', '{\"a\": 1}' #>> '{a}'",
            "SELECT '{\"n\":null,\"a\":1,\"b\":[1,2],\"c\":{\"1\":2}}'::jsonb #- '{n}'",
            "SELECT '{\"n\":null,\"a\":1,\"b\":[1,2],\"c\":{\"1\":2}}'::jsonb #- '{b,-1}'",
            "SELECT '{\"n\":null,\"a\":1,\"b\":[1,2],\"c\":{\"1\":2}}'::jsonb #- '{b,-1e}'",
            "SELECT '{\"a\":1}'::jsonb #- ARRAY['a', NULL]",
            "SELECT '{\"a\":1}'::jsonb #- '{{a}}'",
            "SELECT '\"a\"'::jsonb #- '{a}'",
            "SELECT '{\"a\":1}'::json #- '{a}'",
            "SELECT '{\"a\":1}' #- '{a}'",
            "SELECT '{\"aa\":1,\"b\":2}'::jsonb || '{\"b\":\"g\",\"fg\":false}'",
            "SELECT '[\"a\",\"b\"]'::jsonb || '[\"c\"]'",
            "SELECT '{\"a\":1}'::jsonb || ''::text",
            "SELECT '{\"a\":1}'::jsonb || '{\"b\":2}'::json",
            "SELECT '{\"a\":1,\"b\":2}'::jsonb - 'a', '[\"a\",\"b\",\"a\"]'::jsonb - 'a'",
            "SELECT '[\"a\",\"b\",\"c\"]'::jsonb - -1, '{\"a\":1,\"b\":2,\"c\":3}'::jsonb - '{c,b}'::text[]",
            "SELECT '\"a\"'::jsonb - 'a', '{}'::jsonb - 1",
        ])

    def test_precedence_and_table_column_type_checks(self) -> None:
        with self._clients() as (art, pg):
            setup = [
                "CREATE TEMP TABLE jdoc (id int, doc_j json, doc_jb jsonb, txt varchar(20))",
                "INSERT INTO jdoc VALUES (1, '{\"a\": [1, 2]}', '{\"b\": 2, \"a\": 1}', '{\"ok\": true}')",
            ]
            for s in setup:
                self.assertIsNone(pg.simple_query(s)["sqlstate"])
                self.assertIsNone(art.simple_query(s)["sqlstate"])
        self._assert_matches_pg([
            "SELECT '{\"a\":1}'::jsonb @> '{\"a\":1}'::jsonb = true",
            "SELECT true = '{\"a\":1}'::jsonb @> '{\"a\":1}'::jsonb",
            "SELECT '{\"a\":1}'::jsonb ? 'a' AND true",
            "SELECT NOT '{\"a\":1}'::jsonb ? 'b'",
            "SELECT '{\"a\":{\"b\":1}}'::jsonb -> 'a' ? 'b'",
            "SELECT '{\"a\":{\"b\":1}}'::jsonb #> '{a}' -> 'b'",
            "SELECT '{\"a\":1}'::jsonb || '{\"b\":2}'::jsonb @> '{\"b\":2}'",
            "SELECT ('{\"ab\":1}'::jsonb ? 'a') = false",
            "SELECT ('{\"ab\":1}'::jsonb ? ('a' || 'b')) = true",
            "SELECT '{\"a\":1}'::jsonb #- '{a}' = '{}'::jsonb",
            "SELECT '{\"a\":1}'::jsonb OPERATOR(pg_catalog.@>) '{\"a\":1}'::jsonb",
        ])
        with self._clients() as (art, pg):
            for q in [
                "SELECT doc_j #> '{a}', doc_jb @> '{\"a\":1}', txt::jsonb FROM jdoc",
                "SELECT id::json, id::jsonb FROM jdoc",
                "SELECT doc_j @> '{\"a\":1}' FROM jdoc",
            ]:
                r_pg = pg.simple_query(q)
                r_art = art.simple_query(q)
                self.assertEqual(r_art["sqlstate"], r_pg["sqlstate"], q)
                if r_pg["sqlstate"] is None:
                    self.assertEqual(r_art["rows"], r_pg["rows"], q)

    def test_pg_prepared_params_and_bare_qmark_rejection(self) -> None:
        with self._clients() as (art, pg):
            cases = [
                ("SELECT $1::jsonb @> $2::jsonb", ['{"a":1,"b":2}', '{"a":1}']),
                ("SELECT $1::jsonb ? $2", ['{"a":1}', "a"]),
                ("SELECT $1::jsonb ? $2", ['{"a":1}', None]),
                ("SELECT $1::jsonb ?| $2::text[]", ['{"a":1}', "{b,a}"]),
                ("SELECT $1::jsonb #> $2::text[]", ['{"a":{"b":9}}', "{a,b}"]),
                ("SELECT $1::jsonb #- $2::text[]", ['{"a":1,"b":2}', "{a}"]),
                ("SELECT $1::json", ['{"x": 1}']),
            ]
            for sql, params in cases:
                with self.subTest(sql=sql, params=params):
                    r_pg = _extended_query(pg, sql, params)
                    r_art = _extended_query(art, sql, params)
                    self.assertEqual(r_art["sqlstate"], r_pg["sqlstate"], r_art)
                    self.assertEqual(r_art["rows"], r_pg["rows"], r_art)
            # Bare ? placeholder must be rejected as 42601 in PG mode
            r_bare_pg = pg.simple_query("SELECT ?")
            r_bare_art = art.simple_query("SELECT ?")
            self.assertEqual(r_bare_pg["sqlstate"], "42601")
            self.assertEqual(r_bare_art["sqlstate"], "42601")

    def test_sqlite_mode_preserved(self) -> None:
        with self._sq() as sq:
            # SQLite JSON1 functions and ->/->> remain unchanged
            r_json = sq.simple_query("""SELECT json('{"b": 1, "a": 2}'), '{"a":[10,20]}' -> '$.a[1]'""")
            self.assertIsNone(r_json["sqlstate"])
            self.assertEqual(r_json["rows"], [['{"b":1,"a":2}', "20"]])
            # Positional ? in SQLite mode still lexes as :param and raises 0A000
            r_q = sq.simple_query("SELECT 1 WHERE 1 = ?")
            self.assertEqual(r_q["sqlstate"], "0A000")
            # CAST(... AS json) in SQLite mode remains unsupported (0A000)
            r_cast = sq.simple_query("""SELECT CAST('{"a":1}' AS json)""")
            self.assertEqual(r_cast["sqlstate"], "0A000")
            # PG-only JSON operators remain syntax errors in SQLite mode
            for sql in [
                """SELECT '{"a":1}' @> '{"a":1}'""",
                """SELECT '{"a":1}' #> '{a}'""",
                """SELECT '{"a":1}' ?| '{a}'""",
            ]:
                r_op = sq.simple_query(sql)
                self.assertEqual(r_op["sqlstate"], "42601", sql)


if __name__ == "__main__":
    unittest.main()
