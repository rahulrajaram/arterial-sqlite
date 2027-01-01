#!/usr/bin/env python3
"""Wave 24 (S79): PR #27 builtins fixes & live PostgreSQL 17.12 parity tests.

Verifies side-by-side against live PostgreSQL 17.12 over pgwire:
1. PG numeric limits in jsonb & pg_input_is_valid (dweight <= 131071, dscale <= 16383, exp < 2^30).
2. json_array_length accepts escaped NUL/surrogates in JSON text (matching PG 17.12)
   and rejects non-text/json integer inputs with 42883.
3. jsonb_exists / jsonb_exists_any / jsonb_exists_all on scalar roots (true for matching
   top-level string, false for non-string scalars, matching PG 17.12).
4. encode(..., 'escape') octal-escapes only 0x00, 0x5c, and >= 0x80 (matching PG 17.12).
5. get_bit / set_bit on bytea use LSB-first bit numbering per byte (matching PG 17.12).
Plus SQLite preservation checks under ASQL_DIALECT=sqlite.
"""
from __future__ import annotations

import os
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
    _pick_free_port,
    _start_arterial_server,
)
from tests.test_pg_fk_default import _run_eval

REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
ARTERIAL_BIN = os.environ.get("ARTERIAL", os.environ.get("ARTERIAL_BIN", "arterial"))
PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)
PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)


def _start_pg_server(pgdata: str) -> tuple[subprocess.Popen[bytes] | None, int, dict[str, str]]:
    env = os.environ.copy()
    if PG_LIB:
        old = env.get("LD_LIBRARY_PATH", "")
        env["LD_LIBRARY_PATH"] = f"{PG_LIB}:{old}" if old else PG_LIB
    initdb = os.path.join(PG_BIN, "initdb")
    pg_ctl = os.path.join(PG_BIN, "pg_ctl")
    subprocess.run(
        [initdb, "-D", pgdata, "-U", PG_DEFAULT_USER, "--auth=trust", "-A", "trust"],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    port = _pick_free_port()
    subprocess.run(
        [
            pg_ctl,
            "-D",
            pgdata,
            "-o",
            f"-p {port} -k {pgdata} -h {PG_DEFAULT_HOST}",
            "-l",
            os.path.join(pgdata, "pg.log"),
            "-w",
            "start",
        ],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    return None, port, env


class TestPgW24S79Pr27Builtins(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
        if not os.path.isdir(base_tmp):
            base_tmp = tempfile.gettempdir()
        cls.workdir = tempfile.mkdtemp(prefix="asql_s79_pr27_", dir=base_tmp)
        cls.pgdata = os.path.join(cls.workdir, "pgdata")
        cls.artdb = os.path.join(cls.workdir, "art.db")

        _, cls.pg_port, cls.pg_env = _start_pg_server(cls.pgdata)
        cls.art_proc, cls.art_port = _start_arterial_server(
            REPO_ROOT, ARTERIAL_BIN, cls.artdb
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
        if getattr(cls, "art_proc", None) is not None and cls.art_proc.poll() is None:
            cls.art_proc.send_signal(signal.SIGTERM)
            try:
                cls.art_proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
            except subprocess.TimeoutExpired:
                cls.art_proc.kill()
                cls.art_proc.wait(timeout=5)
        if getattr(cls, "pgdata", None) and os.path.isdir(cls.pgdata):
            subprocess.run(
                [os.path.join(PG_BIN, "pg_ctl"), "-D", cls.pgdata, "-m", "immediate", "-w", "stop"],
                env=getattr(cls, "pg_env", os.environ),
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                check=False,
            )
        if getattr(cls, "workdir", None):
            shutil.rmtree(cls.workdir, ignore_errors=True)

    def assert_pg_parity(self, sql: str) -> None:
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
                f"Row mismatch for {sql!r}: PG={pg_res} ART={art_res}",
            )

    def test_pg_jsonb_numeric_limits_parity(self) -> None:
        queries = [
            "SELECT jsonb_typeof('1e131071')",
            "SELECT jsonb_typeof('1e131072')",
            "SELECT jsonb_typeof('10e131071')",
            "SELECT jsonb_typeof('0.1e131072')",
            "SELECT jsonb_typeof('1e-16383')",
            "SELECT jsonb_typeof('1e-16384')",
            "SELECT jsonb_typeof('1.0e-16383')",
            "SELECT jsonb_typeof('0e200000')",
            "SELECT jsonb_typeof('0e1073741823')",
            "SELECT jsonb_typeof('0e1073741824')",
            "SELECT jsonb_typeof('0e-16384')",
            f"SELECT jsonb_typeof('0.{'0' * 16382}1')",
            f"SELECT jsonb_typeof('0.{'0' * 16383}1')",
            f"SELECT jsonb_typeof('0.{'0' * 16384}')",
            "SELECT jsonb_strip_nulls('{\"a\":1e131072}')",
            "SELECT jsonb_contains('1e131071', '1000e131068')",
            "SELECT pg_input_is_valid('1e131071', 'jsonb')",
            "SELECT pg_input_is_valid('1e131072', 'jsonb')",
            "SELECT pg_input_is_valid('1e-16383', 'jsonb')",
            "SELECT pg_input_is_valid('1e-16384', 'jsonb')",
            "SELECT pg_input_is_valid('1e131071', 'numeric')",
            "SELECT pg_input_is_valid('1e131072', 'numeric')",
            "SELECT pg_input_is_valid('1e-16383', 'numeric')",
            "SELECT pg_input_is_valid('1e-16384', 'numeric')",
            "SELECT pg_input_is_valid('0e1073741823', 'numeric')",
            "SELECT pg_input_is_valid('0e1073741824', 'numeric')",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_pg_pr27_live_pg17_verified_behaviors(self) -> None:
        queries = [
            # json_array_length: PG accepts \u0000 and lone surrogates in json text, rejects int arg
            "SELECT json_array_length('[\"\\u0000\"]')",
            "SELECT json_array_length('[\"\\ud800\"]')",
            "SELECT json_array_length('[\"\\udc00\"]')",
            "SELECT json_array_length(123)",
            # jsonb_exists / _any / _all on scalar roots
            "SELECT jsonb_exists('\"a\"', 'a')",
            "SELECT jsonb_exists_any('\"a\"', ARRAY['a'])",
            "SELECT jsonb_exists_all('\"a\"', ARRAY['a'])",
            "SELECT jsonb_exists('\"a\"', 'b')",
            "SELECT jsonb_exists('123', '123')",
            "SELECT jsonb_exists('true', 'true')",
            "SELECT jsonb_exists('null', 'null')",
            # encode(..., 'escape') only escapes 0x00, 0x5c, >= 0x80
            "SELECT encode(E'\\\\000\\\\001\\\\037 \\\\134\\\\176\\\\177\\\\200\\\\377'::bytea, 'escape')",
            # get_bit / set_bit on bytea use LSB-first numbering within each byte
            "SELECT get_bit('\\x80'::bytea, 0), get_bit('\\x80'::bytea, 7), get_bit('\\x01'::bytea, 0)",
            "SELECT set_bit('\\x00'::bytea, 0, 1), set_bit('\\x00'::bytea, 7, 1)",
            "SELECT get_bit('\\x8001'::bytea, 0), get_bit('\\x8001'::bytea, 7), get_bit('\\x8001'::bytea, 8), get_bit('\\x8001'::bytea, 15)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_sqlite_preserved(self) -> None:
        checks = [
            ("SELECT json_array_length('[1,2,3]');", "3"),
            ("SELECT json_array_length(jsonb('[1,2]'));", "2"),
            ("SELECT jsonb_extract('{\"a\":1e2}', '$.a');", "100.0"),
            ("SELECT jsonb_extract('{\"a\":1e-16384}', '$.a');", "0.0"),
        ]
        for sql, expected in checks:
            with self.subTest(sql=sql):
                res = _run_eval(REPO_ROOT, sql, "sqlite")
                self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
                self.assertEqual(res.stdout.strip(), expected)


if __name__ == "__main__":
    unittest.main()
