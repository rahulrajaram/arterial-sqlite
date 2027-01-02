#!/usr/bin/env python3
"""Wave 36 (S158): Extra PG aggregates survey & string_agg(bytea, bytea) parity."""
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
class TestPgW36S158Aggs(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w36_s158_", dir=base_tmp)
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

    def run_both(self, sql: str) -> None:
        pg_res = self.pg_client.simple_query(sql)
        art_res = self.art_client.simple_query(sql)
        self.assertEqual(
            art_res["sqlstate"],
            pg_res["sqlstate"],
            f"SQLSTATE mismatch for {sql!r}: PG={pg_res} ART={art_res}",
        )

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
                f"row mismatch for {sql!r}: PG={pg_res['rows']} ART={art_res['rows']}",
            )

    def test_string_agg_bytea(self) -> None:
        self.run_both("CREATE TABLE s158_bytea (id int, v bytea)")
        self.assert_pgwire_parity("SELECT string_agg(v, '') FROM s158_bytea")
        self.run_both("INSERT INTO s158_bytea VALUES (1, decode('ff', 'hex'))")
        self.assert_pgwire_parity("SELECT string_agg(v, '') FROM s158_bytea")
        self.run_both("INSERT INTO s158_bytea VALUES (2, NULL)")
        self.assert_pgwire_parity("SELECT string_agg(v, '') FROM s158_bytea")
        self.run_both("INSERT INTO s158_bytea VALUES (3, decode('aa', 'hex'))")
        self.assert_pgwire_parity("SELECT string_agg(v, '') FROM s158_bytea")
        self.assert_pgwire_parity("SELECT string_agg(v, NULL) FROM s158_bytea")
        self.assert_pgwire_parity(
            "SELECT string_agg(v, decode('ee', 'hex')) FROM s158_bytea"
        )
        self.assert_pgwire_parity("SELECT string_agg(v, '\\xee') FROM s158_bytea")
        self.run_both("DROP TABLE s158_bytea")

    def test_string_agg_text(self) -> None:
        for sql in (
            "SELECT string_agg(a, ',') FROM (VALUES ('aaaa'),('bbbb'),('cccc')) g(a)",
            "SELECT string_agg(a, ',') FROM (VALUES ('aaaa'),(NULL),('bbbb'),('cccc')) g(a)",
            "SELECT string_agg(a, 'AB') FROM (VALUES (NULL),(NULL),('bbbb'),('cccc')) g(a)",
            "SELECT string_agg(a, ',') FROM (VALUES (NULL::text),(NULL::text)) g(a)",
            "SELECT string_agg(a, NULL) FROM (VALUES ('a'),('b')) g(a)",
        ):
            self.assert_pgwire_parity(sql)

    def test_bool_bit_and_any_value(self) -> None:
        for sql in (
            "SELECT bool_and(x), bool_or(x), every(x) FROM (VALUES (true),(true)) t(x)",
            "SELECT bool_and(x), bool_or(x), every(x) FROM (VALUES (true),(false)) t(x)",
            "SELECT bool_and(x), bool_or(x), every(x) FROM (VALUES (NULL::boolean)) t(x)",
            "SELECT bit_and(x), bit_or(x), bit_xor(x) FROM (VALUES (6),(3),(2)) t(x)",
            "SELECT bit_and(x), bit_or(x), bit_xor(x) FROM (VALUES (NULL::int)) t(x)",
            "SELECT any_value(x) FROM (VALUES (NULL::int),(2),(3)) t(x)",
            "SELECT any_value(x) FROM (VALUES (NULL::int),(NULL::int)) t(x)",
        ):
            self.assert_pgwire_parity(sql)

    def test_stats_and_binary_aggs(self) -> None:
        for sql in (
            "SELECT var_pop(x), var_samp(x), stddev_pop(x), stddev_samp(x) FROM (VALUES (5)) t(x)",
            "SELECT regr_count(y, x), regr_sxx(y, x), regr_syy(y, x), regr_sxy(y, x), regr_avgx(y, x), regr_avgy(y, x) FROM (VALUES (1,2),(2,4),(3,6)) t(y, x)",
            "SELECT regr_r2(y, x), regr_slope(y, x), regr_intercept(y, x), covar_pop(y, x), covar_samp(y, x), corr(y, x) FROM (VALUES (1,2),(2,4),(3,6)) t(y, x)",
            "SELECT corr(y, x), regr_r2(y, x), regr_slope(y, x), regr_intercept(y, x) FROM (VALUES (5,1),(5,2)) t(y, x)",
            "SELECT corr(y, x), regr_r2(y, x), regr_slope(y, x), regr_intercept(y, x) FROM (VALUES (1,5),(2,5)) t(y, x)",
        ):
            self.assert_pgwire_parity(sql)

    def test_ordered_set_requires_within_group(self) -> None:
        for sql in (
            "SELECT mode(1)",
            "SELECT percentile_cont(1, 0.5)",
            "SELECT percentile_disc(1, 0.5)",
        ):
            self.assert_pgwire_parity(sql)


if __name__ == "__main__":
    unittest.main()
