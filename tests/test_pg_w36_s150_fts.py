#!/usr/bin/env python3
"""Wave 36 (S150): PG tsvector FTS builtins parity."""
from __future__ import annotations

import os
import pathlib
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
    _start_arterial_server,
)
from tests.test_pg_w29_s107_ops import _start_pg_server

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL") or "arterial"
PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW36S150Fts(unittest.TestCase):
    workdir: str = ""
    pgdata: str = ""
    pg_port: int = 0
    pg_env: dict[str, str] = {}
    art_proc: subprocess.Popen[bytes] | None = None
    art_port: int = 0
    pg_client: PgWireClient
    art_client: PgWireClient

    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
        if not os.path.isdir(base_tmp):
            base_tmp = tempfile.gettempdir()
        cls.workdir = tempfile.mkdtemp(prefix="asql_w36_s150_", dir=base_tmp)
        cls.pgdata = os.path.join(cls.workdir, "pgdata")
        cls.artdb = os.path.join(cls.workdir, "art.db")

        cls.pg_port, cls.pg_env = _start_pg_server(cls.pgdata)
        cls.art_proc, cls.art_port = _start_arterial_server(
            str(REPO_ROOT), ARTERIAL_BIN, cls.artdb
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
            client = getattr(cls, attr, None)
            if client is not None:
                try:
                    client.close()
                except Exception:
                    pass
        if cls.art_proc is not None:
            cls.art_proc.terminate()
            try:
                cls.art_proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
            except subprocess.TimeoutExpired:
                cls.art_proc.send_signal(signal.SIGKILL)
                cls.art_proc.wait(timeout=5)
        if cls.pgdata and os.path.isdir(cls.pgdata):
            subprocess.run(
                [os.path.join(PG_BIN, "pg_ctl"), "-D", cls.pgdata, "-m", "immediate", "stop"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if cls.workdir:
            shutil.rmtree(cls.workdir, ignore_errors=True)

    def assert_pgwire_parity(self, sql: str) -> None:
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
                f"Row mismatch for {sql!r}: PG={pg_res['rows']} ART={art_res['rows']}",
            )

    def test_to_tsvector_json_and_jsonb(self) -> None:
        for cast in ("json", "jsonb"):
            for sql in (
                f"""select to_tsvector('{{"a": "aaa bbb ddd ccc", "b": ["eee fff ggg"], "c": {{"d": "hhh iii"}}}}'::{cast})""",
                f"""select to_tsvector('simple', '{{"a": "aaa bbb ddd ccc", "b": ["eee fff ggg"], "c": {{"d": "hhh iii"}}}}'::{cast})""",
                f"""select to_tsvector('english', '{{"a": "aaa in bbb ddd ccc", "b": ["the eee fff ggg"], "c": {{"d": "hhh. iii"}}}}'::{cast})""",
                f"""select to_tsvector('english', '{{"a": "aaa in bbb ddd ccc", "b": 123, "c": 456}}'::{cast})""",
                f"""select to_tsvector('""'::{cast})""",
                f"""select to_tsvector('{{}}'::{cast})""",
                f"""select to_tsvector('[]'::{cast})""",
                f"""select to_tsvector('null'::{cast})""",
            ):
                with self.subTest(sql=sql):
                    self.assert_pgwire_parity(sql)

    def test_json_and_jsonb_to_tsvector(self) -> None:
        doc = '{"a": "aaa in bbb", "b": 123, "c": 456, "d": true, "f": false, "g": null}'
        for fn, cast in (("json_to_tsvector", "json"), ("jsonb_to_tsvector", "jsonb")):
            for flag in ('"all"', '"key"', '"string"', '"numeric"', '"boolean"', '["string", "numeric"]', '[]'):
                sql = f"select {fn}('english', '{doc}'::{cast}, '{flag}')"
                with self.subTest(sql=sql):
                    self.assert_pgwire_parity(sql)
            for empty_doc in ('""', '{}', '[]', 'null'):
                sql = f"select {fn}('{empty_doc}'::{cast}, '\"all\"')"
                with self.subTest(sql=sql):
                    self.assert_pgwire_parity(sql)
            for bad_flag in ('""', '{}', 'null', '["all", null]', '"bogus"', '123', 'true', '[123]'):
                sql = f"select {fn}('english', '{doc}'::{cast}, '{bad_flag}')"
                with self.subTest(sql=sql):
                    self.assert_pgwire_parity(sql)
        # Non-stopword key gap check and stopword-only key/value check
        self.assert_pgwire_parity(
            """select json_to_tsvector('english', '{"x": "aaa in bbb", "b": 123}'::json, '"all"')"""
        )
        self.assert_pgwire_parity(
            """select json_to_tsvector('simple', '{"a": "aaa in bbb", "b": 123}'::json, '"all"')"""
        )
        self.assert_pgwire_parity(
            """select json_to_tsvector('english', '{"a": "in", "b": "bbb"}'::json, '"all"')"""
        )
        # Duplicate keys: json preserves, jsonb deduplicates (last wins)
        self.assert_pgwire_parity(
            """select json_to_tsvector('english', '{"a": "aaa", "a": "bbb"}'::json, '"all"')"""
        )
        self.assert_pgwire_parity(
            """select jsonb_to_tsvector('english', '{"a": "aaa", "a": "bbb"}'::jsonb, '"all"')"""
        )

    def test_plain_text_and_helpers(self) -> None:
        for sql in (
            "select to_tsvector('english', 'hello world')",
            "select to_tsvector('simple', 'The quick brown fox')",
            "select to_tsvector('a b c')",
            "select tsvector_to_array(to_tsvector('english', 'aaa bbb ccc'))",
            "select tsvector_to_array(to_tsvector('english', ''))",
            "select strip(to_tsvector('english', 'aaa bbb ccc'))",
            "select strip(to_tsvector('english', ''))",
            "select to_tsvector('nonexistent_cfg', 'aaa')",
            "select to_tsvector(NULL)",
            "select to_tsvector('english', NULL)",
            "select json_to_tsvector(NULL, '\"all\"')",
            "select jsonb_to_tsvector('english', '{\"a\": 1}'::jsonb, NULL)",
            "select tsvector_to_array(NULL)",
            "select strip(NULL)",
        ):
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)


if __name__ == "__main__":
    unittest.main()
