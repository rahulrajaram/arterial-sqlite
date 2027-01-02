#!/usr/bin/env python3
"""Wave 40 (S197): SELECT-list SRF expansion for json_populate_recordset and
jsonb_populate_recordset, plus anonymous-record column-def mismatch (42804)."""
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
class TestPgW40S197Select(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w40_s197_", dir=base_tmp)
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
        for stmt in (
            "CREATE TYPE s197_pair AS (x int, y int)",
            "CREATE DOMAIN s197_ordered_pair AS s197_pair CHECK ((VALUE).x <= (VALUE).y)",
        ):
            cls.pg_client.simple_query(stmt)
            cls.art_client.simple_query(stmt)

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

    def test_populate_recordset_select_srf_parity(self) -> None:
        for fn in ("json_populate_recordset", "jsonb_populate_recordset"):
            for sql in (
                f"SELECT {fn}(row(1,2), '[{{\"f1\": 0, \"f2\": 1}}]')",
                f"SELECT i, {fn}(row(i,50), '[{{\"f1\":\"42\"}},{{\"f2\":\"43\"}}]') FROM (VALUES (1),(2)) v(i)",
                f"SELECT {fn}(row(1,2), '[]')",
                f"SELECT {fn}(row(1,2), NULL)",
                f"SELECT {fn}(null::s197_ordered_pair, '[{{\"x\": 0, \"y\": 1}}]')",
                f"SELECT {fn}(row(1,2)::s197_ordered_pair, '[{{\"x\": 0}}, {{\"y\": 3}}]')",
                f"SELECT pg_catalog.{fn}(row(1,2), '[{{\"f1\": 10}}, {{\"f2\": 20}}]')",
                f"SELECT {fn}(row(1,2), '[{{\"f1\": 10}}, {{\"f2\": 20}}]'), generate_series(1, 3)",
            ):
                with self.subTest(sql=sql):
                    self.assert_pgwire_parity(sql)

    def test_populate_recordset_errors(self) -> None:
        for fn in ("json_populate_recordset", "jsonb_populate_recordset"):
            for sql in (
                f"SELECT {fn}(null::record, '[{{\"x\": 0, \"y\": 1}}]')",
                f"SELECT {fn}(null::record, '[]')",
                f"SELECT {fn}(row(1,2))",
                f"SELECT {fn}(row(1,2), '[]', 'a', 'b')",
                f"SELECT * FROM {fn}(row(0::int),'[{{\"a\":\"1\",\"b\":\"2\"}},{{\"a\":\"3\"}}]') q (a text, b text)",
                f"SELECT * FROM {fn}(row(0::int,0::int),'[{{\"a\":\"1\",\"b\":\"2\"}},{{\"a\":\"3\"}}]') q (a text, b text)",
                f"SELECT * FROM {fn}(row(0::int,0::int,0::int),'[{{\"a\":\"1\",\"b\":\"2\"}},{{\"a\":\"3\"}}]') q (a text, b text)",
                f"SELECT * FROM {fn}(row(1000000000::int,50::int),'[{{\"b\":\"2\"}},{{\"a\":\"3\"}}]') q (a text, b text)",
                f"SELECT * FROM {fn}(null::s197_pair,'[]') q (x int, y int)",
            ):
                with self.subTest(sql=sql):
                    self.assert_pgwire_parity(sql)
            res = self.art_client.simple_query(
                f"SELECT {fn}(row(generate_series(1,2), 5), '[]')"
            )
            self.assertEqual(res["sqlstate"], "0A000", f"Unexpected result for {fn}: {res}")

    def test_sqlite_dialect_parity(self) -> None:
        env = dict(os.environ)
        env["ASQL_DIALECT"] = "sqlite"
        env["ASQL_MODE"] = "eval"
        env["ASQL_DB"] = ":memory:"
        env["ASQL_SQL"] = "SELECT typeof(1), typeof(1.5), typeof('a'), typeof(NULL);"
        proc = subprocess.run(
            [ARTERIAL_BIN, str(REPO_ROOT / "load.lisp")],
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("integer", proc.stdout)
        self.assertIn("real", proc.stdout)
        self.assertIn("text", proc.stdout)
        self.assertIn("null", proc.stdout)


if __name__ == "__main__":
    unittest.main()
