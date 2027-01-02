#!/usr/bin/env python3
"""Wave 52 (S257): numeric->int half-away-from-zero rounding and regclass/oid resolution."""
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
class TestPgW52S257Operators(unittest.TestCase):
    workdir: str = ""
    pgdata: str = ""
    artdb: str = ""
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w52_s257_", dir=base_tmp)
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
                capture_output=True,
                timeout=PG_SERVER_STOP_TIMEOUT_S,
            )
        if cls.workdir and os.path.isdir(cls.workdir):
            shutil.rmtree(cls.workdir, ignore_errors=True)

    def _assert_pg_parity(self, sql: str) -> None:
        pg = self.pg_client.simple_query(sql)
        art = self.art_client.simple_query(sql)
        self.assertEqual(
            art["sqlstate"],
            pg["sqlstate"],
            f"SQLSTATE mismatch for {sql}: PG={pg} vs ART={art}",
        )
        if pg["sqlstate"] is None:
            self.assertEqual(
                art["rows"],
                pg["rows"],
                f"Rows mismatch for {sql}: PG={pg['rows']} vs ART={art['rows']}",
            )

    def test_numeric_vs_float8_cast_to_int_rounding(self) -> None:
        queries = [
            # Half-away-from-zero for numeric -> int8/int4/int2
            "SELECT (-2.5)::numeric::int8, (-1.5)::numeric::int8, (-0.5)::numeric::int8, "
            "(0.0)::numeric::int8, (0.5)::numeric::int8, (1.5)::numeric::int8, (2.5)::numeric::int8",
            "SELECT (-2.5)::numeric::int4, (-2.5)::numeric::int2, (2.5)::numeric::int4, (2.5)::numeric::int2",
            "SELECT ('-2.5')::numeric::int8, ('-0.5')::numeric::int8, ('0.5')::numeric::int8, ('2.5')::numeric::int8",
            "SELECT ('-2.5')::numeric(5,1)::int8, ('2.5')::decimal(5,1)::int8, ('1.4')::numeric(5,1)::int8",
            "SELECT NULL::numeric::int8",
            # Exact int64 boundaries (string literal path avoids double-float precision loss)
            "SELECT ('9223372036854775807.4')::numeric::int8",
            "SELECT ('9223372036854775807.5')::numeric::int8",
            "SELECT ('-9223372036854775808.4')::numeric::int8",
            "SELECT ('-9223372036854775808.5')::numeric::int8",
            # Non-finite and invalid numeric inputs
            "SELECT 'NaN'::numeric::int8",
            "SELECT 'Infinity'::numeric::int8",
            "SELECT '-Infinity'::numeric::int8",
            "SELECT 'abc'::numeric::int8",
            # Round-half-to-even (banker's rounding) preserved for float8 -> int8
            "SELECT (-2.5)::float8::int8, (-1.5)::float8::int8, (-0.5)::float8::int8, "
            "(0.0)::float8::int8, (0.5)::float8::int8, (1.5)::float8::int8, (2.5)::float8::int8",
            # Text -> int8 still rejects decimals with 22P02
            "SELECT ('-2.5')::text::int8",
            # COALESCE / unary negation preserving numeric semantics
            "SELECT COALESCE((-2.5)::numeric, 0)::int8, (-(-1.5)::numeric)::int8",
            # Mixed numeric and float8 in COALESCE follows float8 banker's rounding
            "SELECT COALESCE((-2.5)::numeric, (-2.5)::float8)::int8",
        ]
        for q in queries:
            self._assert_pg_parity(q)

    def test_numeric_table_column_cast_to_int8(self) -> None:
        setup = (
            "CREATE TABLE t_w52_num (id int, x numeric); "
            "INSERT INTO t_w52_num VALUES "
            "(1, -2.5), (2, -1.5), (3, -0.5), (4, 0.0), (5, 0.5), (6, 1.5), (7, 2.5)"
        )
        self._assert_pg_parity(setup)
        self._assert_pg_parity("SELECT id, x::int8 FROM t_w52_num ORDER BY id")
        self._assert_pg_parity("DROP TABLE t_w52_num")

    def test_regclass_and_regclass_to_oid(self) -> None:
        # pg_catalog relations match canonical PG 17.12 OIDs
        for q in (
            "SELECT 'pg_class'::regclass, 'pg_class'::regclass::oid",
            "SELECT 'pg_catalog.pg_class'::regclass, 'pg_catalog.pg_class'::regclass::oid",
            "SELECT 'PG_CLASS'::regclass::oid, '\"pg_class\"'::regclass::oid",
            "SELECT 'pg_type'::regclass::oid, 'pg_attribute'::regclass::oid, "
            "'pg_namespace'::regclass::oid, 'pg_constraint'::regclass::oid",
            "SELECT 1259::regclass, 1259::regclass::oid",
            "SELECT 1247::regclass, 2606::regclass",
            "SELECT '1259'::regclass, '1259'::regclass::oid",
            "SELECT '0'::regclass, '0'::regclass::oid",
            "SELECT 999999::regclass, 999999::regclass::oid",
            "SELECT NULL::regclass, NULL::regclass::oid",
            "SELECT 'does_not_exist'::regclass",
            "SELECT 'does_not_exist'::regclass::oid",
            "SELECT 'public.no_such_tbl'::regclass",
            "SELECT 'no_such_schema.pg_class'::regclass",
            "SELECT ''::regclass",
            "SELECT ''::regclass::oid",
        ):
            self._assert_pg_parity(q)

        # User table resolution matches pg_class.oid and foreign_key.sql:507 pattern
        self._assert_pg_parity("CREATE TABLE w52_fktable (id int)")
        pg_oid = self.pg_client.simple_query("SELECT 'w52_fktable'::regclass::oid")
        art_oid = self.art_client.simple_query("SELECT 'w52_fktable'::regclass::oid")
        self.assertIsNone(pg_oid["sqlstate"], pg_oid)
        self.assertIsNone(art_oid["sqlstate"], art_oid)
        self.assertTrue(int(art_oid["rows"][0][0]) >= 16384, art_oid)

        for q in (
            "SELECT 'w52_fktable'::regclass",
            "SELECT oid = 'w52_fktable'::regclass::oid FROM pg_class WHERE relname = 'w52_fktable'",
            "SELECT oid = 'public.w52_fktable'::regclass::oid FROM pg_class WHERE relname = 'w52_fktable'",
            "SELECT oid = 'W52_FKTABLE'::regclass::oid FROM pg_class WHERE relname = 'w52_fktable'",
            "SELECT pg_get_constraintdef(oid) FROM pg_constraint WHERE conrelid = 'w52_fktable'::regclass::oid ORDER BY oid",
        ):
            self._assert_pg_parity(q)

        self._assert_pg_parity("DROP TABLE w52_fktable")


if __name__ == "__main__":
    unittest.main()
