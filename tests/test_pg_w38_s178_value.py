#!/usr/bin/env python3
"""Wave 38 (S178): PG 17.12 float-to-text parity & int8 non-decimal/underscore parsing."""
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
class TestPgW38S178Value(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w38_s178_", dir=base_tmp)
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

    def test_pg_float_to_text_thresholds(self) -> None:
        # PG 17.12 float8 shortest-representation uses scientific notation when
        # k < -4 or k >= 15 (and k >= 6 for float4). So (-0.0000000001)::float8::text
        # is '-1e-10' (arrays.sql:770 prints '-0.0000000001' because untyped decimal
        # literals in VALUES are numeric, not float8).
        for sql in (
            "SELECT (-0.0000000001)::float8::text",
            "SELECT (0.000000000001)::float8::text",
            "SELECT (0.0001)::float8::text",
            "SELECT (0.00001)::float8::text",
            "SELECT (-0.0001)::float8::text",
            "SELECT (-0.00001)::float8::text",
            "SELECT (1e14)::float8::text",
            "SELECT (1e15)::float8::text",
            "SELECT (1e-4)::float4",
            "SELECT (1e-5)::float4",
            "SELECT (1e5)::float4",
            "SELECT (1e6)::float4",
            "SELECT (-0.0::float8)::text",
            "SELECT (0.0::float8)::text",
            "SELECT (1.2345678901234e+200)::float8::text",
            "SELECT (1.2345678901234e-200)::float8::text",
            "SELECT 'NaN'::float8::text",
            "SELECT 'Infinity'::float8::text",
            "SELECT '-Infinity'::float8::text",
        ):
            self.assert_pgwire_parity(sql)

    def test_int8_non_decimal_literals(self) -> None:
        for sql in (
            "SELECT int8 '0b100101'",
            "SELECT int8 '0o273'",
            "SELECT int8 '0x42F'",
            "SELECT int8 '0B101'",
            "SELECT int8 '0O77'",
            "SELECT int8 '0Xff'",
            "SELECT int8 '0b'",
            "SELECT int8 '0o'",
            "SELECT int8 '0x'",
            "SELECT int8 '0b111111111111111111111111111111111111111111111111111111111111111'",
            "SELECT int8 '0b1000000000000000000000000000000000000000000000000000000000000000'",
            "SELECT int8 '0o777777777777777777777'",
            "SELECT int8 '0o1000000000000000000000'",
            "SELECT int8 '0x7FFFFFFFFFFFFFFF'",
            "SELECT int8 '0x8000000000000000'",
            "SELECT int8 '-0b1000000000000000000000000000000000000000000000000000000000000000'",
            "SELECT int8 '-0b1000000000000000000000000000000000000000000000000000000000000001'",
            "SELECT int8 '-0o1000000000000000000000'",
            "SELECT int8 '-0o1000000000000000000001'",
            "SELECT int8 '-0x8000000000000000'",
            "SELECT int8 '-0x8000000000000001'",
        ):
            self.assert_pgwire_parity(sql)

    def test_int8_underscore_separators(self) -> None:
        for sql in (
            "SELECT int8 '1_000_000'",
            "SELECT int8 '1_2_3'",
            "SELECT int8 '0x1EEE_FFFF'",
            "SELECT int8 '0o2_73'",
            "SELECT int8 '0b_10_0101'",
            "SELECT int8 '_100'",
            "SELECT int8 '100_'",
            "SELECT int8 '100__000'",
            "SELECT int8 '0b_'",
            "SELECT int8 '0b__10'",
            "SELECT int8 '0x_1F'",
            "SELECT int8 '0o_7'",
        ):
            self.assert_pgwire_parity(sql)


if __name__ == "__main__":
    unittest.main()
