#!/usr/bin/env python3
"""Wave 22 (S69): PostgreSQL 17.12 JSONB builtins parity & SQLite JSONB preservation tests.

Runs side-by-side differential checks against live PostgreSQL 17.12 over pgwire
for jsonb_object, jsonb_set, jsonb_insert, jsonb_set_lax, jsonb_typeof,
jsonb_strip_nulls, jsonb_contains, jsonb_contained, jsonb_extract_path,
jsonb_extract_path_text, jsonb_build_object, jsonb_build_array, jsonb_exists,
jsonb_exists_any, jsonb_exists_all, jsonb_array_length, jsonb_pretty,
jsonb_delete, jsonb_delete_path, and jsonb_concat, plus SQLite JSONB sanity checks.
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


class TestPgJsonbS69(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
        if not os.path.isdir(base_tmp):
            base_tmp = tempfile.gettempdir()
        cls.workdir = tempfile.mkdtemp(prefix="asql_s69_jsonb_", dir=base_tmp)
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

    def test_pg_jsonb_object_parity(self) -> None:
        queries = [
            "SELECT jsonb_object('{}')",
            "SELECT jsonb_object('{{},{}}')",
            "SELECT jsonb_object('{{{}}}')",
            "SELECT jsonb_object('{}', '{}')",
            "SELECT jsonb_object(NULL)",
            "SELECT jsonb_object('{a,1}', NULL)",
            "SELECT jsonb_object(NULL, '{a,1}')",
            'SELECT jsonb_object(\'{a,1,b,2,3,NULL,"d e f","a b c"}\')',
            'SELECT jsonb_object(\'{{a,1},{b,2},{3,NULL},{"d e f","a b c"}}\')',
            'SELECT jsonb_object(\'{a,b,c,"d e f"}\',\'{1,2,3,"a b c"}\')',
            'SELECT jsonb_object(\'{a,b,"","d e f"}\',\'{1,2,3,"a b c"}\')',
            "SELECT jsonb_object('{a,1,a,2}')",
            # Error cases
            "SELECT jsonb_object()",
            "SELECT jsonb_object('{a,b,c}')",
            "SELECT jsonb_object('{{a},{b}}')",
            "SELECT jsonb_object('{{a,b,c},{b,c,d}}')",
            "SELECT jsonb_object('{{{a,b},{c,d}},{{b,c},{d,e}}}')",
            "SELECT jsonb_object('{{a,1},{b,2}}', '{{a,1},{b,2}}')",
            'SELECT jsonb_object(\'{a,b,c,"d e f",g}\',\'{1,2,3,"a b c"}\')',
            'SELECT jsonb_object(\'{a,b,c,"d e f"}\',\'{1,2,3,"a b c",g}\')',
            'SELECT jsonb_object(\'{a,b,NULL,"d e f"}\',\'{1,2,3,"a b c"}\')',
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_pg_jsonb_set_parity(self) -> None:
        queries = [
            'SELECT jsonb_set(\'{}\', \'{a}\', \'"b"\', false)',
            'SELECT jsonb_set(\'[]\', \'{1}\', \'"b"\', false)',
            'SELECT jsonb_set(\'[{"f1":1,"f2":null},2,null,3]\', \'{0}\', \'[2,3,4]\', false)',
            'SELECT jsonb_set(\'{"a":1,"b":[0,1,2],"c":{"d":4}}\', \'{b,-33}\', \'{"foo":123}\')',
            'SELECT jsonb_set(\'{"a":1,"b":[0,1,2],"c":{"d":4}}\', \'{b,33}\', \'{"foo":123}\')',
            'SELECT jsonb_set(\'{"a":1,"b":[4,5,[0,1,2],6,7],"c":{"d":4}}\', \'{b,2,33}\', \'{"foo":123}\')',
            'SELECT jsonb_set(\'{"a":1,"b":[0,1,2],"c":{"d":4}}\', \'{c,e}\', \'{"foo":123}\')',
            'SELECT jsonb_set(\'{"a":1,"b":[0,1,2],"c":{"d":4}}\', \'{x,-33}\', \'{"foo":123}\')',
            'SELECT jsonb_set(\'{"a":1,"b":[0,1,2],"c":{"d":4}}\', \'{x,y}\', \'{"foo":123}\')',
            'SELECT jsonb_set(\'{}\', \'{x}\', \'{"foo":123}\')',
            'SELECT jsonb_set(\'[]\', \'{0}\', \'{"foo":123}\')',
            'SELECT jsonb_set(\'[]\', \'{99}\', \'{"foo":123}\')',
            'SELECT jsonb_set(\'[]\', \'{-99}\', \'{"foo":123}\')',
            'SELECT jsonb_set(\'{"a":1}\', \'{b, NULL}\', \'2\')',
            'SELECT jsonb_set(\'{"a":1}\', \'{}\', \'2\')',
            'SELECT jsonb_set(\'{"a":1}\', \'{a}\', null)',
            # Error cases
            'SELECT jsonb_set(\'"a"\', \'{a}\', \'"b"\')',
            'SELECT jsonb_set(\'null\', \'{a}\', \'1\')',
            'SELECT jsonb_set(\'"scalar"\', \'{NULL}\', \'2\')',
            'SELECT jsonb_set(\'{"a":1}\', \'{a, NULL}\', \'2\')',
            'SELECT jsonb_set(\'{"a": [1, 2, 3]}\', \'{a, non_integer}\', \'"new_value"\')',
            'SELECT jsonb_set(\'{"a": {"b": [1, 2, 3]}}\', \'{a, b, non_integer}\', \'"new_value"\')',
            'SELECT jsonb_set(\'{"a": {"b": [1, 2, 3]}}\', \'{a, b, NULL}\', \'"new_value"\')',
            'SELECT jsonb_set(\'{"a":1}\', \'{{a}}\', \'2\')',
            'SELECT jsonb_set(\'{"a":1}\', \'{b}\', \'bad_json\')',
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_pg_jsonb_insert_and_set_lax_parity(self) -> None:
        queries = [
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, 1}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, 1}\', \'"new_value"\', true)',
            'SELECT jsonb_insert(\'{"a": {"b": {"c": [0, 1, "test1", "test2"]}}}\', \'{a, b, c, 2}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'{"a": {"b": {"c": [0, 1, "test1", "test2"]}}}\', \'{a, b, c, 2}\', \'"new_value"\', true)',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, 0}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, 0}\', \'"new_value"\', true)',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, 2}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, 2}\', \'"new_value"\', true)',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, -1}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, -1}\', \'"new_value"\', true)',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, -2}\', \'"new_value"\', true)',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, -3}\', \'"new_value"\', true)',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, -10}\', \'"new_value"\', true)',
            'SELECT jsonb_insert(\'[]\', \'{1}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'[]\', \'{1}\', \'"new_value"\', true)',
            'SELECT jsonb_insert(\'{"a": []}\', \'{a, 1}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, 10}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'{"a": [0,1,2]}\', \'{a, -10}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'{"a": {"b": "value"}}\', \'{a, c}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'{"a": {"b": "value"}}\', \'{a, c}\', \'"new_value"\', true)',
            'SELECT jsonb_insert(\'{"a": {"b": "value"}}\', \'{a, b}\', \'"new_value"\')',
            'SELECT jsonb_insert(\'{"a": {"b": "value"}}\', \'{a, b}\', \'"new_value"\', true)',
            'SELECT jsonb_set_lax(\'{"a":1,"b":2}\', \'{b}\', \'5\')',
            'SELECT jsonb_set_lax(\'{"a":1,"b":2}\', \'{d}\', \'6\', true)',
            'SELECT jsonb_set_lax(\'{"a":1,"b":2}\', \'{b}\', null)',
            'SELECT jsonb_set_lax(\'{"a":1,"b":2}\', \'{d}\', null, true)',
            'SELECT jsonb_set_lax(\'{"a":1,"b":2}\', \'{b}\', null, true, \'delete_key\')',
            'SELECT jsonb_set_lax(\'{"a":1,"b":2}\', \'{b}\', null, true, \'return_target\')',
            'SELECT jsonb_set_lax(\'{"a":1,"b":2}\', \'{b}\', null, true, \'use_json_null\')',
            'SELECT jsonb_set_lax(\'"a"\', \'{a}\', null, true, \'return_target\')',
            'SELECT jsonb_set_lax(\'{"a":1,"b":2}\', \'{b}\', null, true, null)',
            'SELECT jsonb_set_lax(\'{"a":1,"b":2}\', \'{b}\', null, true, \'no_such_treatment\')',
            'SELECT jsonb_set_lax(\'{"a":1,"b":2}\', \'{b}\', null, true, \'raise_exception\')',
            'SELECT jsonb_set_lax(\'{"a":1}\', \'{a}\', \'2\', true, \'bogus\')',
            'SELECT jsonb_set_lax(\'{"a":1}\', \'{a}\', \'2\', true, null)',
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_pg_jsonb_other_builtins_parity(self) -> None:
        queries = [
            # jsonb_typeof
            "SELECT jsonb_typeof('{}')",
            "SELECT jsonb_typeof('[]')",
            "SELECT jsonb_typeof('null')",
            "SELECT jsonb_typeof('1e2')",
            "SELECT jsonb_typeof('1.0')",
            "SELECT jsonb_typeof('true')",
            "SELECT jsonb_typeof('\"hello\"')",
            "SELECT jsonb_typeof(NULL)",
            "SELECT jsonb_typeof('{\"a\":1e1000000}')",
            "SELECT jsonb_typeof('1e100000')",
            # jsonb_strip_nulls
            "SELECT jsonb_strip_nulls(null)",
            "SELECT jsonb_strip_nulls('1')",
            "SELECT jsonb_strip_nulls('{\"a\":1,\"b\":null,\"c\":[2,null,3],\"d\":{\"e\":4,\"f\":null}}')",
            "SELECT jsonb_strip_nulls('{\"a\":1, \"b\":null, \"b\":2}')",
            "SELECT jsonb_strip_nulls('{\"a\":1, \"b\":2, \"b\":null}')",
            # jsonb_contains / jsonb_contained
            "SELECT jsonb_contains('{\"a\":\"b\", \"b\":1, \"c\":null}', '{\"a\":\"b\"}')",
            "SELECT jsonb_contains('{\"a\":\"b\", \"b\":1, \"c\":null}', '{\"a\":\"b\", \"c\":null}')",
            "SELECT jsonb_contains('{\"a\":\"b\", \"b\":1, \"c\":null}', '{\"g\":null}')",
            "SELECT jsonb_contains('[1,2,2]', '[1,2]')",
            "SELECT jsonb_contains('[1,2]', '[1,2,2]')",
            "SELECT jsonb_contains('[1,2,3]', '2')",
            "SELECT jsonb_contains('[[5]]', '5')",
            "SELECT jsonb_contains('[{\"a\":1}]', '{\"a\":1}')",
            "SELECT jsonb_contains('1.0', '1')",
            "SELECT jsonb_contains('1e2', '100')",
            "SELECT jsonb_contains('-0.0', '0')",
            "SELECT jsonb_contained('{\"a\":\"b\"}', '{\"a\":\"b\", \"b\":1, \"c\":null}')",
            "SELECT jsonb_contained('{\"g\":null}', '{\"a\":\"b\", \"b\":1, \"c\":null}')",
            # jsonb_extract_path / jsonb_extract_path_text
            "SELECT jsonb_extract_path('{\"f2\":{\"f3\":1},\"f4\":{\"f5\":99,\"f6\":\"stringy\"}}', 'f4', 'f6')",
            "SELECT jsonb_extract_path('{\"f2\":[\"f3\",1]}', 'f2', 0::text)",
            "SELECT jsonb_extract_path('{\"f2\":{\"f3\":1},\"f4\":{\"f5\":null}}', 'f4', 'f5') IS NULL",
            "SELECT jsonb_extract_path('{\"a\":[1,2,3]}', 'a', '-1')",
            "SELECT jsonb_extract_path('{\"a\":1}', 'b', NULL)",
            "SELECT jsonb_extract_path_text('{\"f2\":{\"f3\":1},\"f4\":{\"f5\":99,\"f6\":\"stringy\"}}', 'f4', 'f6')",
            "SELECT jsonb_extract_path_text('{\"f2\":{\"f3\":1},\"f4\":{\"f5\":null}}', 'f4', 'f5') IS NULL",
            "SELECT jsonb_extract_path_text('{\"a\":1.0e2, \"b\":true}', 'a')",
            # jsonb_exists / jsonb_exists_any / jsonb_exists_all
            "SELECT jsonb_exists('{\"a\":null, \"b\":\"qq\"}', 'a')",
            "SELECT jsonb_exists('{\"a\":null, \"b\":\"qq\"}', 'c')",
            "SELECT jsonb_exists('[\"a\",1]', '1')",
            "SELECT jsonb_exists('\"a\"', 'a')",
            "SELECT jsonb_exists_any('{\"a\":null, \"b\":\"qq\"}', ARRAY['c','a'])",
            "SELECT jsonb_exists_any('{\"a\":null, \"b\":\"qq\"}', '{}'::text[])",
            "SELECT jsonb_exists_all('{\"a\":null, \"b\":\"qq\"}', ARRAY['a','b'])",
            "SELECT jsonb_exists_all('{\"a\":null, \"b\":\"qq\"}', ARRAY['a', NULL])",
            "SELECT jsonb_exists_all('{\"a\":null, \"b\":\"qq\"}', '{}'::text[])",
            # jsonb_build_object / jsonb_build_array
            "SELECT jsonb_build_object()",
            "SELECT jsonb_build_object(1, 2)",
            "SELECT jsonb_build_object('a', NULL)",
            "SELECT jsonb_build_object('a', '{\"b\": 99}')",
            "SELECT jsonb_build_object('{a,b,c}'::text[])",
            "SELECT jsonb_build_object('a', 'b', 'c')",
            "SELECT jsonb_build_object(NULL, 'a')",
            "SELECT jsonb_build_array()",
            "SELECT jsonb_build_array('a', NULL, 1, 1.5)",
            # jsonb_array_length / jsonb_pretty / jsonb_delete / jsonb_delete_path / jsonb_concat
            "SELECT jsonb_array_length('[1,2,3]')",
            "SELECT jsonb_array_length('{\"a\":1}')",
            "SELECT jsonb_array_length('4')",
            "SELECT jsonb_pretty('{}')",
            "SELECT jsonb_pretty('[]')",
            "SELECT jsonb_pretty('[1, [], {}, [2]]')",
            "SELECT jsonb_pretty('{\"b\":1,\"aa\":2}')",
            "SELECT jsonb_delete('{\"a\":1, \"b\":2}', 'a')",
            "SELECT jsonb_delete('[\"a\",\"b\",\"a\"]', 'a')",
            "SELECT jsonb_delete('[\"a\",\"b\",\"c\"]', -1)",
            "SELECT jsonb_delete('{\"1\":2}', 1)",
            "SELECT jsonb_delete_path('{\"n\":null, \"a\":1, \"b\":[1,2]}', '{b,-1}')",
            "SELECT jsonb_delete_path('\"a\"', '{a}')",
            "SELECT jsonb_concat('{\"d\": \"test\", \"a\": [1, 2]}', '{\"g\": \"test2\", \"c\": {\"c1\":1, \"c2\":2}}')",
            "SELECT jsonb_concat('1', '[2,3]')",
            "SELECT jsonb_concat('1', '2')",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_sqlite_jsonb_preserved(self) -> None:
        checks = [
            ("SELECT json(jsonb('{\"a\":1,\"b\":2}'));", '{"a":1,"b":2}'),
            ("SELECT json(jsonb_object('a', 1, 'b', 'hi'));", '{"a":1,"b":"hi"}'),
            ("SELECT json(jsonb_array(1, 'x', NULL));", '[1,"x",null]'),
            ("SELECT json(jsonb_set('{\"a\":1}', '$.b', 2));", '{"a":1,"b":2}'),
            ("SELECT json(jsonb_insert('{\"a\":1}', '$.a', 2, '$.b', 3));", '{"a":1,"b":3}'),
            ("SELECT json(jsonb_replace('{\"a\":1}', '$.a', 2, '$.b', 3));", '{"a":2}'),
            ("SELECT json(jsonb_remove('{\"a\":1,\"b\":2}', '$.a'));", '{"b":2}'),
            ("SELECT json(jsonb_patch('{\"a\":1,\"b\":2}', '{\"b\":null,\"c\":3}'));", '{"a":1,"c":3}'),
            ("SELECT jsonb_extract('{\"a\":[10,20]}', '$.a[1]');", "20"),
            ("SELECT hex(jsonb('{\"a\":1}'));", "4C17611331"),
            ("SELECT json_valid(jsonb('{\"a\":1}'), 8);", "1"),
        ]
        for sql, expected in checks:
            with self.subTest(sql=sql):
                res = _run_eval(REPO_ROOT, sql, "sqlite")
                self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
                self.assertEqual(res.stdout.strip(), expected)

        # PG-only jsonb_* functions must remain unavailable in SQLite dialect
        res = _run_eval(REPO_ROOT, "SELECT jsonb_typeof('1');", "sqlite")
        self.assertNotEqual(res.returncode, 0)


if __name__ == "__main__":
    unittest.main()
