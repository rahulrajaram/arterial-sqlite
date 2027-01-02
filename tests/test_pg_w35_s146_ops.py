#!/usr/bin/env python3
"""Wave 35 (S146): PG interval usec/usecs/msec/msecs parsing parity."""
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
class TestPgW35S146Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w35_s146_", dir=base_tmp)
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

    def test_usec_and_msec_units(self) -> None:
        for expr in (
            "'1 usec'::interval",
            "'1 usecs'::interval",
            "'500 usecs'::interval",
            "'-42 usec'::interval",
            "'250usecs'::interval",
            "'10 usecs ago'::interval",
            "'1 msec'::interval",
            "'1 msecs'::interval",
            "'250 msecs'::interval",
            "'-15 msec'::interval",
            "'50msecs'::interval",
            "'5 msecs ago'::interval",
            "'1000 usecs'::interval = '1 msec'::interval",
            "'1000 msecs'::interval = '1 sec'::interval",
        ):
            with self.subTest(expr=expr):
                self.assert_pgwire_parity(f"SELECT {expr}")

    def test_invalid_abbreviations_rejected(self) -> None:
        for bad in ("1 microsec", "1 microsecs", "1 millisec", "1 millisecs"):
            with self.subTest(bad=bad):
                self.assert_pgwire_parity(f"SELECT '{bad}'::interval")

    def test_extreme_intervals_and_window_1888(self) -> None:
        self.assert_pgwire_parity(
            "SELECT '-2147483648 days -2147483648 months -9223372036854775807 usecs'::interval"
        )
        self.assert_pgwire_parity(
            "SELECT '2147483647 days 2147483647 months 9223372036854775806 usecs'::interval"
        )
        self.assert_pgwire_parity(
            """
            SELECT  x
                    ,avg(x) OVER(ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING ) as curr_next_avg
                    ,avg(x) OVER(ROWS BETWEEN 1 PRECEDING AND CURRENT ROW ) as prev_curr_avg
                    ,sum(x) OVER(ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING ) as curr_next_sum
                    ,sum(x) OVER(ROWS BETWEEN 1 PRECEDING AND CURRENT ROW ) as prev_curr_sum
            FROM (VALUES (NULL::interval),
                         ('infinity'::interval),
                         ('-2147483648 days -2147483648 months -9223372036854775807 usecs'::interval),
                         ('-infinity'::interval),
                         ('2147483647 days 2147483647 months 9223372036854775806 usecs'::interval),
                         ('infinity'::interval),
                         ('6 days'::interval),
                         ('7 days'::interval),
                         (NULL::interval),
                         ('-infinity'::interval)) v(x)
            """
        )


if __name__ == "__main__":
    unittest.main()
