#!/usr/bin/env python3
"""Wave 25 (S86): PG array subscripting/casts/min-max, JSON/JSONB, and CASE parity tests."""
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
class TestPgW25S86Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w25_s86_", dir=base_tmp)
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

    def test_array_subscripting_bounds_and_errors(self) -> None:
        queries = [
            "SELECT ('{}'::int[])[1][2][3][4][5][6][7]",
            "SELECT ('{}'::int[])[1][2][3][4][5][6]",
            "SELECT (now())[1]",
            "SELECT (now())[1][2][3][4][5][6][7]",
            "SELECT ('abc'::text)[1]",
            "SELECT ('{\"a\":1}'::json)[1]",
            "SELECT ('{{1,2},{3,4}}'::int[])[1]",
            "SELECT ('{1,2}'::int[])[1][1]",
            "SELECT ('[0:2][0:2]={{1,2,3},{4,5,6},{7,8,9}}'::int[])[0][2]",
            "SELECT ('[-2:3]={10,20,30,40,50,60}'::int[])[-2] + 5",
            "SELECT ('{{{1},{2},{3}},{{4},{5},{6}}}'::int[])[1][NULL][1]",
            "SELECT ('{\"a,b\",NULL}'::text[])[1], ('{\"a,b\",NULL}'::text[])[2]",
            "SELECT ('{1,2}'::int[])['a']",
            "SELECT ('{1,2}'::int[])[1.5]",
            "SELECT ('11 22 33'::int2vector)[1]",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_array_casts_and_minmax_ordering(self) -> None:
        queries = [
            "SELECT '{\"foobar\"}'::_name, ARRAY['a', 'b']::_name",
            "SELECT '{0 second  ,0 second}'::interval[]",
            "SELECT '{ 0 second, @ 1 hour @ 42 minutes @ 20 seconds }'::interval[]",
            "SELECT '{1 year 2 mons 3 days 04:05:06 ago}'::interval[]",
            "SELECT '{bad interval}'::interval[]",
            "SELECT array['yesterday', 'today', 'tomorrow']::timestamptz[]",
            "SELECT array['yesterday', 'today', 'tomorrow']::date[]",
            "SELECT '{{1,2},{3,4}}'::int[] < '{{1,2},{3,5}}'::int[]",
            "SELECT '{}'::int[] < '{1}'::int[]",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

        self.assert_pg_parity("CREATE TEMP TABLE s86_arragg (f1 int[], f2 text[][])")
        self.assert_pg_parity(
            "INSERT INTO s86_arragg VALUES "
            "('{1,2,3,4}', '{{grey,red},{blue,blue}}'), "
            "('{1,2,3}', '{{grey,red},{grey,blue}}'), "
            "('{}', '{{pink,white}}')"
        )
        self.assert_pg_parity(
            "SELECT min(f1), max(f1), min(f2), max(f2) FROM s86_arragg"
        )

    def test_json_jsonb_depth_delete_build_and_subscript(self) -> None:
        self.pg_client.simple_query("SET max_stack_depth = '100kB'")
        self.art_client.simple_query("SET max_stack_depth = '100kB'")
        try:
            for sql in [
                "SELECT repeat('[', 10000)::json",
                "SELECT repeat('{\"a\":', 10000)::json",
                "SELECT repeat('[', 10000)::jsonb",
                "SELECT repeat('{\"a\":', 10000)::jsonb",
            ]:
                with self.subTest(sql=sql):
                    self.assert_pg_parity(sql)
        finally:
            self.pg_client.simple_query("RESET max_stack_depth")
            self.art_client.simple_query("RESET max_stack_depth")

        queries = [
            "SELECT repeat('[', 1000)::json",
            "SELECT '[]'::jsonb #- '{a}'",
            "SELECT '[1]'::jsonb #- '{a}'",
            "SELECT '{\"a\":[]}'::jsonb #- '{a,b}'",
            "SELECT json_build_array('a',1,'b',1.2,'c',true,'d',null,'e',json '{\"x\": 3, \"y\": [1,2,3]}')",
            "SELECT json_build_object('a',1,'b',1.2,'c',true,'d',null,'e',json '{\"x\": 3, \"y\": [1,2,3]}')",
            "SELECT json_build_object('a', 1, 'b', 1.2, 'd', null, 'a', 2)",
            "SELECT json_build_object('{a,b,c}'::text[], '{d,e,f}'::text[])",
            "SELECT json_build_object(json '{\"a\":1,\"b\":2}', 3)",
            "SELECT json_build_object(NULL, 1)",
            "SELECT to_json(timestamp '2014-05-28 12:22:35.614298')",
            "SELECT to_jsonb(timestamp '2014-05-28 12:22:35.614298')",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

        self.assert_pg_parity(
            "CREATE TEMP TABLE s86_jb_sub (id text, test_json jsonb)"
        )
        self.assert_pg_parity(
            "INSERT INTO s86_jb_sub VALUES ('foo', '{\"foo\": \"bar\"}'), ('k', '{\"k\": [1, 2]}')"
        )
        self.assert_pg_parity("SELECT id, test_json[id] FROM s86_jb_sub ORDER BY id")

    def test_case_reachable_const_folding_parity(self) -> None:
        self.assert_pg_parity("CREATE TEMP TABLE s86_case (i int)")
        self.assert_pg_parity("INSERT INTO s86_case VALUES (1), (2)")
        queries = [
            "SELECT CASE WHEN 1=0 THEN 1/0 WHEN 1=1 THEN 1 ELSE 2/0 END",
            "SELECT CASE 1 WHEN 0 THEN 1/0 WHEN 1 THEN 1 ELSE 2/0 END",
            "SELECT CASE WHEN i > 100 THEN 1/0 ELSE 0 END FROM s86_case",
            "SELECT CASE WHEN i > 0 THEN 10 / i ELSE 0 END FROM s86_case ORDER BY i",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_sqlite_mode_and_decimal_sum_preserved(self) -> None:
        res = _run_eval(
            str(REPO_ROOT),
            "CREATE TABLE t(x REAL); INSERT INTO t VALUES (0.1), (0.2), (0.3); "
            "SELECT CASE WHEN x > 100 THEN 1/0 ELSE 0 END, array_element('{1,2}', 1) FROM t LIMIT 1; "
            "SELECT sum(x) FROM t;",
            "sqlite",
        )
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        lines = res.stdout.strip().splitlines()
        self.assertEqual(lines[0], "0\t\\N")
        self.assertAlmostEqual(float(lines[1]), 0.6, places=15)


if __name__ == "__main__":
    unittest.main()
