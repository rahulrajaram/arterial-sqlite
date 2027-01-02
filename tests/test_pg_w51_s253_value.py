#!/usr/bin/env python3
"""Wave 51 (S253): PostgreSQL 17.12 CAST(... AS oid) parity in sql-cast-pg."""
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


def _run_cli(sql: str, dialect: str = "pg") -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ASQL_DIALECT"] = dialect
    env["ASQL_MODE"] = "eval"
    env["ASQL_DB"] = ":memory:"
    env["ASQL_SQL"] = sql
    return subprocess.run(
        [ARTERIAL_BIN, str(REPO_ROOT / "load.lisp")],
        env=env,
        capture_output=True,
        text=True,
        timeout=60,
    )


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW51S253Value(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w51_s253_", dir=base_tmp)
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
                f"Rows mismatch for {sql!r}: PG={pg_res} ART={art_res}",
            )

    def test_oid_cast_integers_and_wrapping(self) -> None:
        queries = [
            "SELECT CAST(0 AS oid), CAST(1 AS oid), CAST(4294967295 AS oid)",
            "SELECT CAST(-1 AS oid)",
            "SELECT CAST(-2147483648 AS oid)",
            "SELECT CAST(-2147483649 AS oid)",
            "SELECT CAST(4294967296 AS oid)",
            "SELECT CAST(0::int2 AS oid), CAST((-32768)::int2 AS oid), CAST(32767::int2 AS oid)",
            "SELECT CAST(0::int4 AS oid), CAST((-2147483648)::int4 AS oid), CAST(2147483647::int4 AS oid)",
            "SELECT CAST(0::int8 AS oid), CAST(4294967295::int8 AS oid)",
            "SELECT CAST(4294967296::int8 AS oid)",
            "SELECT CAST(42 AS OID)",
            "SELECT CAST(42 AS  oid )",
            "SELECT NULL::oid",
            "SELECT CAST(NULL AS oid)",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self.assert_pgwire_parity(q)

    def test_oid_cast_strings(self) -> None:
        queries = [
            "SELECT CAST('0' AS oid)",
            "SELECT CAST('00' AS oid)",
            "SELECT CAST('-0' AS oid)",
            "SELECT CAST('+0' AS oid)",
            "SELECT CAST('077' AS oid)",
            "SELECT CAST('00042' AS oid)",
            "SELECT CAST('4294967295' AS oid)",
            "SELECT CAST(' 42 ' AS oid)",
            "SELECT CAST('  +123  ' AS oid)",
            "SELECT CAST('  -1  ' AS oid)",
            "SELECT CAST('-2147483648' AS oid)",
            "SELECT CAST('0x1f' AS oid)",
            "SELECT CAST('0X1F' AS oid)",
            "SELECT CAST('-0x10' AS oid)",
            "SELECT CAST('+0x10' AS oid)",
            "SELECT CAST('0b1010' AS oid)",
            "SELECT CAST('123'::text AS oid)",
            # Out of range -> 22003
            "SELECT CAST('4294967296' AS oid)",
            "SELECT CAST('-2147483649' AS oid)",
            "SELECT CAST('-4294967295' AS oid)",
            "SELECT CAST('-4294967296' AS oid)",
            "SELECT CAST('9223372036854775807' AS oid)",
            "SELECT CAST('99999999999999999999999999' AS oid)",
            # Invalid syntax -> 22P02
            "SELECT CAST('' AS oid)",
            "SELECT CAST('   ' AS oid)",
            "SELECT CAST('+' AS oid)",
            "SELECT CAST('-' AS oid)",
            "SELECT CAST('abc' AS oid)",
            "SELECT CAST('08' AS oid)",
            "SELECT CAST('0o10' AS oid)",
            "SELECT CAST('1_0' AS oid)",
            "SELECT CAST('1.5' AS oid)",
            "SELECT CAST('0.5' AS oid)",
            "SELECT CAST('12 34' AS oid)",
            "SELECT CAST('12abc' AS oid)",
            "SELECT CAST('0x' AS oid)",
            "SELECT CAST('0b' AS oid)",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self.assert_pgwire_parity(q)

    def test_oid_cast_disallowed_types_and_sqlite_untouched(self) -> None:
        for q in [
            "SELECT CAST(1.5::float8 AS oid)",
            "SELECT CAST(1.5::numeric AS oid)",
            "SELECT CAST('123'::bytea AS oid)",
        ]:
            with self.subTest(sql=q):
                self.assert_pgwire_parity(q)

        # SQLite mode must remain untouched (0A000 unsupported)
        res = _run_cli("SELECT CAST(1 AS OID);", dialect="sqlite")
        self.assertNotEqual(res.returncode, 0, res.stdout)
        self.assertIn("0A000", res.stderr + res.stdout)

    def test_float8_to_int_bankers_rounding_preserved(self) -> None:
        self.assert_pgwire_parity(
            "SELECT x, x::int8, x::int4, x::int2 "
            "FROM (VALUES (-2.5::float8), (-1.5::float8), (-0.5::float8), "
            "(0.0::float8), (0.5::float8), (1.5::float8), (2.5::float8)) t(x)"
        )


if __name__ == "__main__":
    unittest.main()
