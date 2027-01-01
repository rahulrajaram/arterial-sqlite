#!/usr/bin/env python3
"""Wave 26 (S91): INTERVAL cast, PR #28/#29 operator/builtin parity, and SQLite trim(v, NULL) tests."""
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
    _pick_free_port,
    _start_arterial_server,
)
from tests.test_pg_fk_default import _run_eval

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL") or "arterial"
PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)
PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)


def _start_pg_server(pgdata: str) -> tuple[int, dict[str, str]]:
    env = os.environ.copy()
    if PG_LIB:
        old = env.get("LD_LIBRARY_PATH", "")
        env["LD_LIBRARY_PATH"] = f"{PG_LIB}:{old}" if old else PG_LIB
    subprocess.run(
        [
            os.path.join(PG_BIN, "initdb"),
            "-D",
            pgdata,
            "-U",
            PG_DEFAULT_USER,
            "--auth=trust",
            "-A",
            "trust",
            "--encoding=UTF8",
            "--locale=C",
        ],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    port = _pick_free_port()
    subprocess.run(
        [
            os.path.join(PG_BIN, "pg_ctl"),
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
    return port, env


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW26S91Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w26_s91_", dir=base_tmp)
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

    def assert_pg_parity(self, sql: str) -> dict[str, object]:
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
        return art_res

    def test_interval_cast_and_formatting_parity(self) -> None:
        queries = [
            "SELECT '1 year 2 mons 3 days 04:05:06'::interval",
            "SELECT '1 day'::interval",
            "SELECT '2 hours 30 mins'::interval",
            "SELECT '-1:30'::interval",
            "SELECT '1.5 seconds'::interval",
            "SELECT '0 second'::interval",
            "SELECT '-1 year -2 mons +3 days -04:05:06.789'::interval",
            "SELECT '-1 year 2 days 3 hours'::interval",
            "SELECT '1 year 2 mons -3 days 4 hours'::interval",
            "SELECT '1.5 years'::interval",
            "SELECT '1.5 months'::interval",
            "SELECT '1.5 weeks'::interval",
            "SELECT '1.5 days'::interval",
            "SELECT '1.5 hours'::interval",
            "SELECT '1000 ms'::interval",
            "SELECT '1000000 us'::interval",
            "SELECT '1.2345678 seconds'::interval",
            "SELECT '1 year 2 months 3 days 4 hours 5 minutes 6 seconds ago'::interval",
            "SELECT '@ 1 day ago'::interval",
            "SELECT '1-2'::interval",
            "SELECT '-1-2'::interval",
            "SELECT '1 2:03:04'::interval",
            "SELECT '-1 2:03:04'::interval",
            "SELECT '1-2 3 4:05:06.789'::interval",
            "SELECT 'P1Y2M3DT4H5M6S'::interval",
            "SELECT 'P-1Y2M3DT-4H5M6.5S'::interval",
            "SELECT 'PT1H30M'::interval",
            "SELECT 'P0001-02-03T04:05:06'::interval",
            "SELECT 'infinity'::interval",
            "SELECT '-infinity'::interval",
            "SELECT '+infinity'::interval",
            "SELECT '1'::interval",
            "SELECT '1 day 2'::interval",
            "SELECT '1d 2h 3m 4s'::interval",
            "SELECT '100:00:00'::interval",
            "SELECT NULL::interval",
            "SELECT '1 year'::interval::text",
            "SELECT CAST('2 days' AS interval)",
            "SELECT 'bogus'::interval",
            "SELECT ''::interval",
            "SELECT 'ago'::interval",
            "SELECT '@'::interval",
            "SELECT '1 day ago 2 hours'::interval",
            "SELECT '1.5:00'::interval",
            "SELECT '1 2 3'::interval",
            "SELECT 1::interval",
            "SELECT true::interval",
            "SELECT 1.5::interval",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_pr29_arrays_vectors_jsonb_pretty_parity(self) -> None:
        queries = [
            "SELECT jsonb_pretty('{\"a\":1}'::jsonb) || 'x'",
            "SELECT trim_array(ARRAY[1,2,3], 1)",
            "SELECT trim_array(ARRAY[[1,2],[3,4]], 1)",
            "SELECT trim_array('[0:2]={1,2,3}'::int[], 1)",
            "SELECT trim_array('[5:7]={1,2,3}'::int[], 1)",
            "SELECT array_position('[0:2]={10,20,30}'::int[], 20, 1)",
            "SELECT array_position('[0:2]={10,20,30}'::int[], 20, 2)",
            "SELECT array_position('[5:7]={10,20,30}'::int[], 20, 6)",
            "SELECT array_position('[5:7]={10,20,30}'::int[], 20, 7)",
            "SELECT array_remove('[0:2]={1,2,3}'::int[], 2)",
            "SELECT array_remove('[0:2]={1,2,3}'::int[], 9)",
            "SELECT array_remove('[-2:0]={1,2,3}'::int[], 2)",
            "SELECT array_remove('[5:7]={1,2,3}'::int[], 1)",
            "SELECT array_remove('[0:0]={1}'::int[], 1)",
            "SELECT ARRAY[]::int2vector",
            "SELECT ARRAY[]::oidvector",
            "SELECT '-1'::oidvector",
            "SELECT '-2147483648'::oidvector",
            "SELECT '4294967295'::oidvector",
            "SELECT '-2147483649'::oidvector",
            "SELECT '4294967296'::oidvector",
            "SELECT ARRAY[-2147483649]::oidvector",
            "SELECT ARRAY[4294967296]::oidvector",
            "SELECT string_to_array('1a', NULL, '1')",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

        # string_to_array('1a', NULL, 1) must coerce 3rd arg via sql-to-text without Lisp XX000 error
        art_res = self.art_client.simple_query("SELECT string_to_array('1a', NULL, 1)")
        self.assertIsNone(art_res["sqlstate"])
        self.assertEqual(art_res["rows"], [["{NULL,a}"]])

    def test_pr28_input_valid_regex_bounds_and_case_int8(self) -> None:
        queries = [
            "SELECT pg_input_is_valid('abc', 'varchar(3)')",
            "SELECT pg_input_is_valid('abcd', 'varchar(3)')",
            "SELECT pg_input_is_valid('abc  ', 'varchar(3)')",
            "SELECT pg_input_is_valid('abcd', 'char(3)')",
            "SELECT pg_input_is_valid('abc ', 'char(3)')",
            "SELECT pg_input_is_valid('123.45', 'numeric(5,2)')",
            "SELECT pg_input_is_valid('1234.5', 'numeric(5,2)')",
            "SELECT pg_input_is_valid('123.456', 'numeric(5,2)')",
            "SELECT pg_input_is_valid('999.999', 'numeric(5,2)')",
            "SELECT pg_input_is_valid('1200', 'numeric(2,-2)')",
            "SELECT pg_input_is_valid('12000', 'numeric(2,-2)')",
            "SELECT pg_input_is_valid('0.001', 'numeric(3,5)')",
            "SELECT pg_input_is_valid('0.01', 'numeric(3,5)')",
            "SELECT pg_input_is_valid('NaN', 'numeric(5,2)')",
            "SELECT pg_input_is_valid('Infinity', 'numeric(5,2)')",
            "SELECT pg_input_is_valid('0', 'varchar(0)')",
            "SELECT pg_input_is_valid('0', 'numeric(0)')",
            "SELECT pg_input_is_valid('0', 'numeric(1001)')",
            "SELECT pg_input_is_valid('12:30:00+02', 'timetz')",
            "SELECT pg_input_is_valid('24:00:00+00', 'timetz')",
            "SELECT pg_input_is_valid('24:00:01+00', 'timetz')",
            "SELECT pg_input_is_valid('12:30:00+15:59', 'timetz')",
            "SELECT pg_input_is_valid('12:30:00+16:00', 'timetz')",
            "SELECT pg_input_is_valid('12:30:00 PST', 'timetz')",
            "SELECT pg_input_is_valid('1 day', 'interval')",
            "SELECT pg_input_is_valid('bogus', 'interval')",
            "SELECT pg_input_is_valid('{1,2,3}', 'integer[]')",
            "SELECT pg_input_is_valid('{1,zed}', 'integer[]')",
            "SELECT regexp_like(chr(8), '\\b')",
            "SELECT regexp_like('b', '\\b')",
            "SELECT regexp_like(chr(8), '[\\b]')",
            "SELECT regexp_like('b', '[\\b]')",
            "SELECT regexp_like(chr(7), '\\a')",
            "SELECT regexp_like(chr(27), '\\e')",
            "SELECT regexp_like('foo bar', '\\mbar\\M')",
            "SELECT regexp_like('foobar', '\\mbar\\M')",
            "SELECT regexp_like('foo bar', '\\ybar\\y')",
            "SELECT regexp_like('foobar', 'foo\\Ybar')",
            "SELECT regexp_count('foo bar baz', '\\m[a-z]+\\M')",
            "SELECT regexp_substr('foo_bar baz', '\\m[a-z]+\\M')",
            "SELECT regexp_replace('foo_bar baz', '\\mbar\\M', 'qux', 'g')",
            "SELECT regexp_replace('foo_bar baz', '\\mbaz\\M', 'qux', 'g')",
            "SELECT 1 = ANY('[0]={1}')",
            "SELECT 1 = ANY('[-2]={1}')",
            "SELECT 1 = ANY('[1:3]={1}')",
            "SELECT '[0]={1}' || ARRAY[2]",
            "SELECT to_hex(CASE WHEN 1=1 THEN -1::bigint ELSE 0 END)",
            "SELECT to_hex(CASE 1 WHEN 1 THEN -1::bigint ELSE 0 END)",
            "SELECT to_bin(CASE WHEN 1=1 THEN -1::bigint ELSE 0 END)",
            "SELECT CASE WHEN COALESCE(NULL::bool, 'f'::bool) THEN 1 ELSE 0 END",
            "SELECT CASE WHEN (CASE WHEN 1=1 THEN 'f'::bool END) THEN 1 ELSE 0 END",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_sqlite_trim_null_and_interval_unsupported(self) -> None:
        res = _run_eval(
            str(REPO_ROOT),
            "SELECT coalesce(trim('  abc  ', NULL), 'IS_NULL'), "
            "coalesce(ltrim('  abc  ', NULL), 'IS_NULL'), "
            "coalesce(rtrim('  abc  ', NULL), 'IS_NULL');",
            "sqlite",
        )
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(res.stdout.strip(), "IS_NULL\tIS_NULL\tIS_NULL")


if __name__ == "__main__":
    unittest.main()
