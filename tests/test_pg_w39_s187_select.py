#!/usr/bin/env python3
"""Wave 39 (S187): SELECT-level regexp_matches SRF expansion and
int2vector/oidvector type preservation on hoisted unnest(...)."""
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
class TestPgW39S187Select(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w39_s187_", dir=base_tmp)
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

    def test_regexp_matches_srf_expansion(self) -> None:
        for sql in (
            "SELECT regexp_matches('foobarbequebazilbarfbonk', $re$(b[^b]+)(b[^b]+)$re$, 'g')",
            "SELECT regexp_matches('foobarbequebaz', $re$(bar)(.+)(beque)$re$)",
            "SELECT regexp_matches('foo' || chr(10) || 'bar' || chr(10) || 'bequq' || chr(10) || 'baz', '^', 'mg')",
            "SELECT regexp_matches('foo' || chr(10) || 'bar' || chr(10) || 'bequq' || chr(10) || 'baz', '$', 'mg')",
            "SELECT regexp_matches('1' || chr(10) || '2' || chr(10) || '3' || chr(10) || '4' || chr(10), '^.?', 'mg')",
            "SELECT regexp_matches(chr(10) || '1' || chr(10) || '2' || chr(10) || '3' || chr(10) || '4' || chr(10), '.?$', 'mg')",
            "SELECT regexp_matches(chr(10) || '1' || chr(10) || '2' || chr(10) || '3' || chr(10) || '4', '.?$', 'mg')",
            "SELECT regexp_matches(NULL, 'a', 'g')",
            "SELECT regexp_matches('abc', NULL, 'g')",
            "SELECT regexp_matches('a1b2', '[0-9]', 'g'), generate_series(1, 3)",
            "SELECT regexp_matches('no match', 'xyz'), generate_series(1, 2)",
            "SELECT regexp_matches('a1b2', '[0-9]', 'g')::text",
            "SELECT pg_catalog.regexp_matches('a1b2', '[0-9]', 'g')",
        ):
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)

    def test_regexp_matches_srf_errors(self) -> None:
        for sql in (
            "SELECT regexp_matches('abc')",
            "SELECT regexp_matches('abc', 'a', 'g', 'x')",
            "SELECT regexp_matches('abc', 'a', 'gz')",
            "SELECT regexp_matches('abc', '(abc')",
        ):
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)
        res = self.art_client.simple_query(
            "SELECT regexp_matches(generate_series(1,2)::text, 'a')"
        )
        self.assertEqual(res["sqlstate"], "0A000", f"Unexpected result: {res}")

    def test_pg_typeof_hoisted_unnest_vectors(self) -> None:
        for sql in (
            "SELECT pg_typeof(unnest(array['11 22 33'::int2vector]))",
            "SELECT pg_typeof(unnest(array['11 22 33'::oidvector]))",
            "SELECT unnest(array['11 22 33'::int2vector]), pg_typeof(unnest(array['11 22 33'::int2vector]))",
            "SELECT unnest(array['11 22 33'::oidvector]), pg_typeof(unnest(array['11 22 33'::oidvector]))",
        ):
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)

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
