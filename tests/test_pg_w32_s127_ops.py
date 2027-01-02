#!/usr/bin/env python3
"""Wave 32 (S127): PG array slice bare-subscript lower bound & ND array || concat."""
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
class TestPgW32S127Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w32_s127_", dir=base_tmp)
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
            (art_res.get("sqlstate"), art_res.get("rows")),
            (pg_res.get("sqlstate"), pg_res.get("rows")),
            f"SQL mismatch: {sql}\nPG : {pg_res}\nART: {art_res}",
        )

    def test_array_slice_bare_subscript_lower_bound_one(self) -> None:
        queries = [
            "select ('[0:2][0:2]={{1,2,3},{4,5,6},{7,8,9}}'::int[])[1:2][2]",
            "select ('[0:2][0:2]={{1,2,3},{4,5,6},{7,8,9}}'::int[])[1:2][1]",
            "select ('[0:2][0:2]={{1,2,3},{4,5,6},{7,8,9}}'::int[])[1:2][0]",
            "select ('[0:2][0:2]={{1,2,3},{4,5,6},{7,8,9}}'::int[])[2][1:2]",
            "select ('[0:2][0:2]={{1,2,3},{4,5,6},{7,8,9}}'::int[])[1:2][:2]",
            "select ('[2:4][2:4]={{1,2,3},{4,5,6},{7,8,9}}'::int[])[2:3][3]",
            "select ('[2:4][2:4]={{1,2,3},{4,5,6},{7,8,9}}'::int[])[2:3][1]",
            "select ('[0:2][0:2]={{1,2,3},{4,5,6},{7,8,9}}'::int[])[1:2][-1]",
            "select ('[0:2][0:2]={{1,2,3},{4,5,6},{7,8,9}}'::int[])[1:2][1:2]",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self.assert_pgwire_parity(q)

    def test_multidimensional_array_concat(self) -> None:
        queries = [
            "SELECT ARRAY[[['hello','world']]] || ARRAY[[['happy','birthday']]]",
            "SELECT ARRAY[[1,2],[3,4]] || ARRAY[5,6]",
            "SELECT ARRAY[5,6] || ARRAY[[1,2],[3,4]]",
            "SELECT ARRAY[[1,2],[3,4]] || NULL",
            "SELECT NULL || ARRAY[[1,2],[3,4]]",
            "SELECT ARRAY[[1,2],[3,4]] || '{}'::int[]",
            "SELECT ARRAY[1,2] || ARRAY[3,4]",
            "SELECT '[0:1]={1,2}'::int[] || ARRAY[3,4]",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self.assert_pgwire_parity(q)

    def test_array_agg_text_literal_guard(self) -> None:
        self.assert_pgwire_parity(
            "select array_agg(x) from (values ('{1,2}'::text), ('{3,4}'::text)) v(x)"
        )


if __name__ == "__main__":
    unittest.main()
