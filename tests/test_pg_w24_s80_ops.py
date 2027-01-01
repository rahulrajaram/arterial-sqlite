#!/usr/bin/env python3
"""Wave 24 (S80): PR #27 operator parity, aggregate ORDER BY, and PG array/vector parity tests."""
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
class TestPgW24S80Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w24_s80_", dir=base_tmp)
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

    def test_json_concat_and_empty_brace_array_parity(self) -> None:
        queries = [
            # PG 17 allows jsonb || text and json || text via anynonarray || text
            "SELECT '{\"a\":1}'::jsonb || ''::text",
            "SELECT '{\"a\":1}'::jsonb || 'foo'::text",
            "SELECT 'foo'::text || '{\"a\":1}'::jsonb",
            "SELECT '{\"a\":1}'::json || 'foo'::text",
            "SELECT '{\"a\":1}'::json || 'abc'",
            "SELECT 'abc' || '{\"a\":1}'::json",
            # Disallowed || combinations must raise 42883
            "SELECT '{\"a\":1}'::jsonb || 1",
            "SELECT '{\"a\":1}'::jsonb || true",
            "SELECT '{\"a\":1}'::jsonb || '{\"b\":2}'::json",
            "SELECT '{\"a\":1}'::json || '{\"b\":2}'::json",
            "SELECT '{\"a\":1}'::json || 1",
            "SELECT 1 || '{\"a\":1}'::json",
            "SELECT '{\"a\":1}'::jsonb || ARRAY[1]",
            "SELECT '{\"a\":1}'::json || ARRAY['a']",
            # Empty brace array paths in #> / #- / ?| / ?& match PG 17 (0-D empty)
            "SELECT '{\"a\":1}'::jsonb #> '{}'",
            "SELECT '{\"a\":1}'::jsonb #> '{{}}'",
            "SELECT '{\"a\":1}'::jsonb #- '{}'",
            "SELECT '{\"a\":1}'::jsonb #- '{{}}'",
            "SELECT '{\"a\":1}'::jsonb #- '{{{}}}'",
            "SELECT '{\"a\":1}'::jsonb ?| '{{}}'",
            "SELECT '{\"a\":1}'::jsonb ?& '{{}}'",
            "SELECT '{\"a\":1}'::jsonb #> '{{},{{}}}'",
            "SELECT '{\"a\":1}'::jsonb #- '{{},{a}}'",
            "SELECT '{\"a\":1}'::jsonb #> '{{a}}'",
            "SELECT '{\"a\":1}'::jsonb #- '{{a}}'",
            # Subquery element/array inference & array_to_json(ARRAY[jsonb...])
            "SELECT array_to_json(ARRAY [jsonb '{\"a\":1}', jsonb '{\"b\":[2, 3]}'])",
            "SELECT array_to_json(ARRAY [jsonb '{\"a\":1}', NULL], true)",
            "SELECT array_to_json(ARRAY[(SELECT jsonb '{\"k\":9}')])",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_aggregate_order_by_avg_sum(self) -> None:
        self.assert_pg_parity(
            "CREATE TEMP TABLE s80_pk (x int, y int, z int, w int, f int)"
        )
        self.assert_pg_parity(
            "INSERT INTO s80_pk VALUES (1,0,0,2,3),(1,1,1,2,5),(2,0,0,2,5),(2,1,1,2,5)"
        )
        # Verify avg/sum with ORDER BY return numeric results (not NIL) and match PG values
        for sql, expected in [
            (
                "SELECT avg(c1.f ORDER BY c1.x, c1.y) FROM s80_pk c1 "
                "JOIN s80_pk c2 ON c1.x = c2.x GROUP BY c1.w, c1.z ORDER BY c1.z",
                [[4.0], [5.0]],
            ),
            (
                "SELECT sum(x ORDER BY y DESC), avg(x ORDER BY y) FROM s80_pk",
                [[6, 1.5]],
            ),
        ]:
            with self.subTest(sql=sql):
                pg_res = self.pg_client.simple_query(sql)
                art_res = self.art_client.simple_query(sql)
                self.assertIsNone(pg_res["sqlstate"])
                self.assertIsNone(art_res["sqlstate"])
                self.assertEqual(len(art_res["rows"]), len(expected))
                for r_art, r_pg, r_exp in zip(art_res["rows"], pg_res["rows"], expected):
                    for va, vp, ve in zip(r_art, r_pg, r_exp):
                        self.assertAlmostEqual(float(va), float(vp), places=12)
                        self.assertAlmostEqual(float(va), float(ve), places=12)

    def test_vector_casts_and_array_functions_parity(self) -> None:
        queries = [
            "SELECT array[]::oidvector",
            "SELECT array[]::int2vector",
            "SELECT array[11,22]::oidvector",
            "SELECT array[11,22]::int2vector",
            "SELECT '11 22 33'::int2vector",
            "SELECT '11 -1'::oidvector",
            "SELECT ''::int2vector",
            "SELECT '{11,22}'::int2vector",
            "SELECT '11 abc'::int2vector",
            "SELECT '{{11}}'::int[]::int2vector",
            "SELECT '{{11}}'::smallint[]::int2vector",
            "SELECT array_length(array[1,2,3], 1)",
            "SELECT array_length(array[1,2,3], 2)",
            "SELECT array_length('{}'::int[], 1)",
            "SELECT array_length('{{1,2,3},{4,5,6}}'::int[], 1)",
            "SELECT array_length('{{1,2,3},{4,5,6}}'::int[], 2)",
            "SELECT array_lower('[-2:3]={1,2,3,4,5,6}'::int[], 1)",
            "SELECT array_upper('[-2:3]={1,2,3,4,5,6}'::int[], 1)",
            "SELECT array_ndims('{}'::int[]), array_ndims('{{1,2},{3,4}}'::int[])",
            "SELECT array_dims('{}'::int[]), array_dims('[-2:3]={1,2,3,4,5,6}'::int[])",
            "SELECT cardinality(NULL::int[]), cardinality('{}'::int[])",
            "SELECT cardinality(array[1,2,3]), cardinality('{{1,2},{3,4},{5,6}}'::int[])",
            "SELECT array_to_string('{{1,2},{3,NULL}}'::int[], ',', '*')",
            "SELECT array_to_string('{}'::int[], ',')",
            "SELECT array_append(array[42], 6), array_prepend(6, array[42])",
            "SELECT array_append(NULL::int[], 1), array_append('[2:3]={1,2}'::int[], 3)",
            "SELECT array_prepend(1, '[2:3]={2,3}'::int[])",
            "SELECT array_cat(ARRAY[1,2], ARRAY[3,4])",
            "SELECT array_cat('{{1,2}}'::int[], '{3,4}'::int[])",
            "SELECT string_to_array('1|2|3', '|'), string_to_array('1|2|3|', '|')",
            "SELECT string_to_array('1|2|3', ''), string_to_array('', '|')",
            "SELECT string_to_array('1|2|3', NULL), string_to_array('1,2,,4', ',', '')",
            "SELECT array_fill(7, array[3,3], array[2,2]), array_fill(42, '{}')",
            "SELECT array_fill(1, null, array[2,2]), array_fill(1, array[2,2], '{}')",
            "SELECT array_fill(1, array[1,2,null])",
            "SELECT trim_array('{{1,2,3},{4,5,6}}'::int[], 1), trim_array(ARRAY[1,2,3], 3)",
            "SELECT trim_array(ARRAY[1,2,3], -1), trim_array(ARRAY[]::int[], 1)",
            "SELECT array_position(ARRAY[1,2,3,2,1], 2, 3), array_position(ARRAY['a',NULL,'b'], NULL)",
            "SELECT array_position(ARRAY[1,2,3], 2, NULL), array_position('{{1,2},{3,4}}'::int[], 3)",
            "SELECT array_positions(ARRAY[1,2,3,NULL,2], 2), array_positions(ARRAY[1,2,NULL], NULL)",
            "SELECT array_positions('{{1,2},{3,4}}'::int[], 3)",
            "SELECT array_remove(ARRAY[1,2,2,3], 2), array_remove(ARRAY[1.0, 2.1, 3.3], 1)",
            "SELECT array_remove('{{1,2,2},{1,4,3}}'::int[], 2)",
            "SELECT array_replace('[2:4]={1,2,3}'::int[], 2, 9), array_replace(ARRAY[1,NULL,3], NULL, 5)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_sqlite_mode_preserved(self) -> None:
        res = _run_eval(
            str(REPO_ROOT),
            "CREATE TABLE t(x INT, y INT); INSERT INTO t VALUES (4, 1), (6, 2); "
            "SELECT '{\"a\":1}' || 1, sum(x), avg(x), total(x), "
            "sum(x) FILTER (WHERE y > 0), avg(x) FILTER (WHERE y > 0) FROM t;",
            "sqlite",
        )
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(res.stdout.strip(), '{"a":1}1\t10\t5.0\t10.0\t10\t5.0')

        res_cast = _run_eval(
            str(REPO_ROOT),
            "SELECT CAST('11 22' AS int2vector);",
            "sqlite",
        )
        self.assertNotEqual(res_cast.returncode, 0)
        self.assertIn("0A000", res_cast.stderr + res_cast.stdout)


if __name__ == "__main__":
    unittest.main()
