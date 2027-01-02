#!/usr/bin/env python3
"""Wave 37 (S162): PG pg_class self-row, oid::regclass cast, and
json_object_agg_unique / jsonb_object_agg_unique parity."""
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
class TestPgW37S162Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w37_s162_", dir=base_tmp)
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

    def test_pg_class_self_row_and_regclass(self) -> None:
        for sql in (
            "SELECT relkind, oid::regclass AS name FROM pg_class WHERE relname = 'pg_class'",
            "SELECT oid, relkind, oid::regclass AS name FROM pg_class WHERE relname = 'pg_class'",
            "SELECT json_build_object('a', json_build_object('b', false, 'c', 99), "
            "'d', json_build_object('e', array[9,8,7]::int[], "
            "'f', (SELECT row_to_json(r) FROM (SELECT relkind, oid::regclass AS name "
            "FROM pg_class WHERE relname = 'pg_class') r)))",
            "SELECT jsonb_build_object('a', jsonb_build_object('b', false, 'c', 99), "
            "'d', jsonb_build_object('e', array[9,8,7]::int[], "
            "'f', (SELECT row_to_json(r) FROM (SELECT relkind, oid::regclass AS name "
            "FROM pg_class WHERE relname = 'pg_class') r)))",
        ):
            self.assert_pgwire_parity(sql)

    def test_user_relation_regclass_roundtrip(self) -> None:
        for ddl in (
            "CREATE TABLE s162_tbl (id INT PRIMARY KEY)",
            "CREATE INDEX s162_idx ON s162_tbl (id)",
            "CREATE VIEW s162_vw AS SELECT id FROM s162_tbl",
        ):
            self.assert_pgwire_parity(ddl)
        self.assert_pgwire_parity(
            "SELECT relname, relkind, oid::regclass AS rc FROM pg_class "
            "WHERE relname IN ('s162_tbl', 's162_idx', 's162_vw') ORDER BY relname"
        )

    def test_json_object_agg_unique(self) -> None:
        for sql in (
            "SELECT json_object_agg_unique(k, v) FROM (VALUES ('a', 1), ('b', 2)) t(k, v)",
            "SELECT jsonb_object_agg_unique(k, v) FROM (VALUES ('a', 1), ('b', 2)) t(k, v)",
            "SELECT json_object_agg_unique(mod(i,100), i) FROM generate_series(0, 199) i",
            "SELECT jsonb_object_agg_unique(mod(i,100), i) FROM generate_series(0, 199) i",
        ):
            self.assert_pgwire_parity(sql)


if __name__ == "__main__":
    unittest.main()
