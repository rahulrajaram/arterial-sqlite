#!/usr/bin/env python3
"""Wave 23 (S76): PostgreSQL 17.12 remaining JSON/JSONB & strings builtins parity tests.

Runs side-by-side differential checks against live PostgreSQL 17.12 over pgwire for:
- json_build_object, json_build_array, json_strip_nulls, json_extract_path,
  json_extract_path_text, json_typeof, to_json, array_to_json
- to_jsonb, jsonb_delete_path empty-array parity
- sha224, sha256, sha384, sha512, pg_input_is_valid
- regexp_like, regexp_count, regexp_instr, regexp_substr, regexp_replace,
  regexp_split_to_array
Plus SQLite JSON1 preservation checks under ASQL_DIALECT=sqlite.
"""
from __future__ import annotations

import os
import shutil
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


class TestPgW23S76Builtins(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
        if not os.path.isdir(base_tmp):
            base_tmp = tempfile.gettempdir()
        cls._tmpdir = tempfile.mkdtemp(prefix="asql-s76-", dir=base_tmp)
        cls._pgdata = os.path.join(cls._tmpdir, "pgdata")
        cls._dbpath = os.path.join(cls._tmpdir, "art.db")

        _, cls._pg_port, cls._pg_env = _start_pg_server(cls._pgdata)
        cls._art_proc, cls._art_port = _start_arterial_server(
            REPO_ROOT, ARTERIAL_BIN, cls._dbpath
        )
        cls._pg = PgWireClient(PG_DEFAULT_HOST, cls._pg_port, PG_DEFAULT_USER, PG_DEFAULT_DB)
        cls._art = PgWireClient(PG_DEFAULT_HOST, cls._art_port, PG_DEFAULT_USER, PG_DEFAULT_DB)

    @classmethod
    def tearDownClass(cls) -> None:
        for client_attr in ("_pg", "_art"):
            client = getattr(cls, client_attr, None)
            if client is not None:
                try:
                    client.close()
                except Exception:
                    pass
        if getattr(cls, "_art_proc", None) is not None:
            proc = cls._art_proc
            if proc.poll() is None:
                proc.terminate()
                try:
                    proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
                except subprocess.TimeoutExpired:
                    proc.kill()
                    proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
            if proc.stdout:
                proc.stdout.close()
            if proc.stderr:
                proc.stderr.close()
        if getattr(cls, "_pgdata", None) and os.path.isdir(cls._pgdata):
            subprocess.run(
                [os.path.join(PG_BIN, "pg_ctl"), "-D", cls._pgdata, "-m", "immediate", "stop"],
                env=getattr(cls, "_pg_env", os.environ.copy()),
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if getattr(cls, "_tmpdir", None):
            shutil.rmtree(cls._tmpdir, ignore_errors=True)

    def assert_pg_parity(self, sql: str) -> None:
        pg_res = self._pg.simple_query(sql)
        art_res = self._art.simple_query(sql)
        self.assertEqual(
            art_res["sqlstate"],
            pg_res["sqlstate"],
            f"SQLSTATE mismatch for {sql!r}: pg={pg_res} art={art_res}",
        )
        if pg_res["sqlstate"] is None:
            self.assertEqual(
                art_res["rows"],
                pg_res["rows"],
                f"Row mismatch for {sql!r}: pg={pg_res['rows']} art={art_res['rows']}",
            )
            self.assertEqual(
                art_res["columns"],
                pg_res["columns"],
                f"Column mismatch for {sql!r}: pg={pg_res['columns']} art={art_res['columns']}",
            )

    def test_pg_json_builtins_parity(self) -> None:
        queries = [
            # json_build_object & json_build_array
            "SELECT json_build_object()",
            "SELECT json_build_object(1, 2)",
            "SELECT json_build_object('a', 1, 'b', 1.2, 'd', null, 'a', 2)",
            "SELECT json_build_object(NULL, 'a')",
            "SELECT json_build_object('a', 'b', 'c')",
            "SELECT json_build_array()",
            "SELECT json_build_array('a', 1, 'b', 1.2, null)",
            # json_strip_nulls
            "SELECT json_strip_nulls(null)",
            "SELECT json_strip_nulls('1')",
            "SELECT json_strip_nulls('\"a string\"')",
            "SELECT json_strip_nulls('null')",
            "SELECT json_strip_nulls('[1,2,null,3,4]')",
            'SELECT json_strip_nulls(\'{"a":1,"b":null,"c":[2,null,3],"d":{"e":4,"f":null}}\')',
            'SELECT json_strip_nulls(\'{"a": {"b": null, "c": null}, "d": {} }\')',
            'SELECT json_strip_nulls(\'{"a": 1.50, "b": null}\')',
            'SELECT json_strip_nulls(\'{"a": 1, "a": null}\')',
            "SELECT json_strip_nulls('{bad')",
            # json_extract_path & json_extract_path_text
            "SELECT json_extract_path('{\"f2\":{\"f3\":1},\"f4\":{\"f5\":99,\"f6\":\"stringy\"}}','f4','f6')",
            "SELECT json_extract_path('{\"f2\": {\"f3\": 1}}','f2')",
            "SELECT json_extract_path('{\"a\": 1, \"a\": 2}','a')",
            "SELECT json_extract_path('{\"f2\":[\"f3\",1]}','f2',0::text)",
            "SELECT json_extract_path('[10, 20]', '-1')",
            "SELECT json_extract_path('[10, 20]', 'foo')",
            "SELECT json_extract_path('{\"f4\":{\"f5\":null}}','f4','f5') IS NULL",
            "SELECT json_extract_path_text('{\"f4\":{\"f5\":null}}','f4','f5') IS NULL",
            "SELECT json_extract_path_text('{\"a\": 1.50}', 'a')",
            "SELECT json_extract_path(NULL, 'a')",
            "SELECT json_extract_path('{\"a\":1}', NULL)",
            "SELECT json_extract_path('{\"a\":1}')",
            # json_typeof
            "SELECT json_typeof('123.4'), json_typeof('-1'), json_typeof('\"foo\"'), json_typeof('true'), json_typeof('false'), json_typeof('null'), json_typeof('[1,2]'), json_typeof('{}'), json_typeof(NULL::json)",
            "SELECT json_typeof('{bad')",
            # to_json & array_to_json
            "SELECT to_json(123), to_json(1.5::float8), to_json('hi'::text), to_json(null::int)",
            "SELECT to_json('NaN'::float8), to_json('Infinity'::float8), to_json('-Infinity'::float8)",
            "SELECT to_json('\\xdeadbeef'::bytea)",
            "SELECT array_to_json(array(select 1 as a))",
            "SELECT array_to_json('{}'::int[])",
            "SELECT array_to_json(NULL::int[])",
            "SELECT array_to_json(ARRAY[1, 2], true)",
            "SELECT array_to_json(ARRAY[1, 2], NULL)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_pg_jsonb_to_jsonb_and_empty_delete_parity(self) -> None:
        queries = [
            "SELECT to_jsonb(123), to_jsonb(1.5::float8), to_jsonb('hi'::text), to_jsonb(null::int)",
            "SELECT to_jsonb('NaN'::float8), to_jsonb('Infinity'::float8), to_jsonb('-Infinity'::float8)",
            "SELECT to_jsonb('\\xdeadbeef'::bytea)",
            "SELECT jsonb_delete_path('[]'::jsonb, '{a}')",
            "SELECT jsonb_delete_path('[]'::jsonb, ARRAY[NULL]::text[])",
            "SELECT jsonb_delete_path('[1, 2]'::jsonb, '{a}')",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_pg_sha2_and_input_is_valid_parity(self) -> None:
        long_msg = "arterial-sql-sha2-" * 12  # > 128 bytes (multi-block for SHA-512)
        queries = [
            "SELECT sha224(''), sha224('The quick brown fox jumps over the lazy dog.')",
            "SELECT sha256(''), sha256('The quick brown fox jumps over the lazy dog.')",
            "SELECT sha384(''), sha384('The quick brown fox jumps over the lazy dog.')",
            "SELECT sha512(''), sha512('The quick brown fox jumps over the lazy dog.')",
            f"SELECT sha224('{long_msg}'), sha256('{long_msg}'), sha384('{long_msg}'), sha512('{long_msg}')",
            "SELECT sha256('\\xdeadbeef'::bytea), sha512('\\x000102ff'::bytea)",
            "SELECT sha224(NULL::bytea), sha256(NULL::bytea), sha384(NULL::bytea), sha512(NULL::bytea)",
            "SELECT pg_input_is_valid('{\"a\":true}', 'json'), pg_input_is_valid('{\"a\":true', 'json')",
            "SELECT pg_input_is_valid('{\"a\":true}', 'jsonb'), pg_input_is_valid('{\"a\":true', 'jsonb')",
            "SELECT pg_input_is_valid('\"\\u0000\"', 'json'), pg_input_is_valid('\"\\u0000\"', 'jsonb')",
            "SELECT pg_input_is_valid('123', 'int4'), pg_input_is_valid('9999999999999', 'int4'), pg_input_is_valid('abc', 'int4')",
            "SELECT pg_input_is_valid('32767', 'int2'), pg_input_is_valid('40000', 'int2')",
            "SELECT pg_input_is_valid('9223372036854775807', 'int8'), pg_input_is_valid('99999999999999999999', 'int8')",
            "SELECT pg_input_is_valid('1.5', 'float4'), pg_input_is_valid('1e40', 'float4')",
            "SELECT pg_input_is_valid('1.5', 'float8'), pg_input_is_valid('1e1000', 'float8')",
            "SELECT pg_input_is_valid('1e1000', 'numeric'), pg_input_is_valid('bad', 'numeric')",
            "SELECT pg_input_is_valid('true', 'bool'), pg_input_is_valid('nope', 'bool')",
            "SELECT pg_input_is_valid('hello', 'text'), pg_input_is_valid('2024-01-01', 'date'), pg_input_is_valid('bad', 'date')",
            "SELECT pg_input_is_valid(E'\\\\xDeAdBeE', 'bytea'), pg_input_is_valid(E'\\\\xDeAdBeEx', 'bytea')",
            "SELECT pg_input_is_valid(NULL, 'int4'), pg_input_is_valid('1', NULL)",
            "SELECT pg_input_is_valid('abc', 'unknown_type_xyz')",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_pg_regexp_builtins_parity(self) -> None:
        queries = [
            "SELECT regexp_like('Steven', '^Ste(v|ph)en$')",
            "SELECT regexp_like('a'||CHR(10)||'d', 'a.d', 'n'), regexp_like('a'||CHR(10)||'d', 'a.d', 's')",
            "SELECT regexp_like('abc', ' a . c ', 'x')",
            "SELECT regexp_like('abc', 'a.c', 'g')",
            "SELECT regexp_count('123123123123123', '(12)3'), regexp_count('123123123123', '123', 3), regexp_count('123123123123', '123', 33)",
            "SELECT regexp_count('ABCABCABCABC', 'Abc', 1, 'i')",
            "SELECT regexp_count('123123123123', '123', 0)",
            "SELECT regexp_instr('abcdefghi', 'd.f'), regexp_instr('abcdefghi', 'd.q')",
            "SELECT regexp_instr('abcabcabc', 'A.C', 1, 2, 0, 'i')",
            "SELECT regexp_instr('1234567890', '(123)(4(56)(78))', 1, 1, 0, 'i', 3), regexp_instr('1234567890', '(123)(4(56)(78))', 1, 1, 1, 'i', 3)",
            "SELECT regexp_instr('foo', 'foo(bar)?', 1, 1, 0, '', 1)",
            "SELECT regexp_instr('abcabcabc', 'a.c', 0, 1)",
            "SELECT regexp_substr('abcabcabc', 'A.C', 1, 2, 'i')",
            "SELECT regexp_substr('1234567890', '(123)(4(56)(78))', 1, 1, 'i', 3)",
            "SELECT regexp_substr('foo', 'foo(bar)?', 1, 1, '', 1) IS NULL",
            "SELECT regexp_substr('abcabcabc', 'a.c', 1, 1, 'g')",
            "SELECT regexp_replace('1112223333', E'(\\d{3})(\\d{3})(\\d{4})', E'(\\1) \\2-\\3')",
            "SELECT regexp_replace('foobarrbazz', E'(.)\\1', E'X\\&Y', 'g')",
            "SELECT regexp_replace('foobarrbazz', E'(.)\\1', E'X\\\\Y', 'g')",
            "SELECT regexp_replace('foobarrbazz', E'(.)\\1', E'X\\Y\\1Z\\')",
            "SELECT regexp_replace('AAA', '^|$', 'Z', 'g')",
            "SELECT regexp_replace('A PostgreSQL function', 'a|e|i|o|u', 'X', 1, 2, 'i')",
            "SELECT regexp_replace('A PostgreSQL function', 'a|e|i|o|u', 'X', 1, 0, 'i')",
            "SELECT regexp_replace('A PostgreSQL function', 'a|e|i|o|u', 'X', 1, 1, 'g')",
            "SELECT regexp_replace('A PostgreSQL function', 'a|e|i|o|u', 'X', '1')",
            "SELECT regexp_split_to_array('the quick brown fox', E'\\s+')",
            "SELECT regexp_split_to_array('123456', ''), regexp_split_to_array('123456', '(?:)'), regexp_split_to_array('1', '')",
            "SELECT regexp_split_to_array('123456', '1'), regexp_split_to_array('123456', '6'), regexp_split_to_array('123456', '.')",
            "SELECT regexp_split_to_array('thE QUick', 'e', 'g')",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_sqlite_json1_preserved(self) -> None:
        checks = [
            ("SELECT json(' { \"a\" : 1 } ');", '{"a":1}'),
            ("SELECT json_object('a', 1, 'b', 2);", '{"a":1,"b":2}'),
            ("SELECT json_array(1, 'two', null);", '[1,"two",null]'),
            ("SELECT json_type('{\"a\":1}', '$.a');", "integer"),
            ("SELECT json_extract('{\"a\":{\"b\":2}}', '$.a.b');", "2"),
            ("SELECT json_pretty('{\"a\":[1]}');", '{\n    "a": [\n        1\n    ]\n}'),
            ("SELECT json_valid('{\"a\":1}');", "1"),
        ]
        for sql, expected in checks:
            with self.subTest(sql=sql):
                res = _run_eval(REPO_ROOT, sql, "sqlite")
                self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
                self.assertEqual(res.stdout.strip(), expected)

        for pg_only_sql in (
            "SELECT json_typeof('1');",
            "SELECT sha256('a');",
            "SELECT pg_input_is_valid('1', 'int4');",
        ):
            with self.subTest(pg_only_sql=pg_only_sql):
                res = _run_eval(REPO_ROOT, pg_only_sql, "sqlite")
                self.assertNotEqual(res.returncode, 0)


if __name__ == "__main__":
    unittest.main()
