#!/usr/bin/env python3
"""Wave 23 (S74): PG operators parity & hot-path decimal perf tests.

Verifies against live PostgreSQL 17.12 over pgwire (plus SQLite mode checks):
1. %pg-number-decimal-parts-fast exact decimal parity & SUM(float) parity.
2. jsonb_build_object / jsonb_build_array typed forwarding, 22023 non-scalar
   keys, and jsonb_contains/contained/exists* in boolean/CASE/FILTER/cast contexts.
3. Multi-dimensional PG array casts (0D..6D, bounds, rectangularity, 22P02/2202E/54000).
4. substr/SUBSTRING PG 22011, negative start, bytea octets, and TRIM(... FROM bytea).
5. Window misuse SQLSTATE 42P20 in PG mode (and 42803 preserved in SQLite mode).
6. to_hex/to_bin/to_oct bigint vs int4 mask propagation.
"""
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
class TestPgW23S74Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w23_s74_", dir=base_tmp)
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
            c = getattr(cls, attr, None)
            if c is not None:
                try:
                    c.close()
                except Exception:
                    pass
        if cls.art_proc is not None and cls.art_proc.poll() is None:
            cls.art_proc.send_signal(signal.SIGTERM)
            try:
                cls.art_proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
            except subprocess.TimeoutExpired:
                cls.art_proc.kill()
                cls.art_proc.wait(timeout=5)
        if cls.pgdata and os.path.isdir(cls.pgdata):
            subprocess.run(
                [os.path.join(PG_BIN, "pg_ctl"), "-D", cls.pgdata, "-m", "immediate", "-w", "stop"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                check=False,
            )
        if cls.workdir:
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

    def test_decimal_parts_fast_exact_parity(self) -> None:
        lisp_check = """(load "load.lisp")
(let ((mismatches 0)
      (vals (append
             (list 0 -1 1 -1234 9007199254740992 -9007199254740992
                   0.0d0 -0.0d0 1.0d0 -1.0d0 0.5d0 -0.5d0
                   0.1d0 0.2d0 0.3d0 19.95d0 -19.95d0
                   0.9999999999999999d0 1.0000000000000002d0
                   least-positive-double-float least-negative-double-float
                   most-positive-double-float most-negative-double-float
                   1.0f0 -1.5f0)
             (loop for i from 1 to 500 collect (/ (float (- i 250) 1.0d0) 100.0d0))
             (loop for p from -300 to 300 by 15 collect (float (expt 10.0d0 p) 1.0d0)))))
  (dolist (x vals)
    (multiple-value-bind (m1 s1) (asql.exec::pg-number-decimal-parts x)
      (multiple-value-bind (m2 s2) (asql.exec::%pg-number-decimal-parts-fast x)
        (unless (and m1 m2
                     (zerop (nth-value 0 (asql.exec::pg-decimal-add-parts m1 s1 (- m2) s2))))
          (incf mismatches)))))
  (format t "MISMATCHES=~D~%" mismatches))
"""
        env = os.environ.copy()
        res = subprocess.run(
            [ARTERIAL_BIN, "run", "-"],
            input=lisp_check,
            text=True,
            capture_output=True,
            cwd=str(REPO_ROOT),
            env=env,
            timeout=30,
        )
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertIn("MISMATCHES=0", res.stdout)

        # Also verify SQL SUM exact decimal parity against PG 17.12
        self.assert_pg_parity("CREATE TABLE s74_ledger (tid int, delta NUMERIC(12, 2))")
        self.assert_pg_parity(
            "INSERT INTO s74_ledger VALUES (1, 0.10), (1, 0.20), (1, -0.30), (1, 19.95), (1, -19.95), (2, 12.34), (2, 56.78)"
        )
        self.assert_pg_parity("SELECT tid, SUM(delta) FROM s74_ledger GROUP BY tid ORDER BY tid")
        self.assert_pg_parity(
            "SELECT SUM(v) = 0 FROM (VALUES (0.1), (0.2), (-0.3)) AS t(v)"
        )
        self.assert_pg_parity("DROP TABLE s74_ledger")

    def test_jsonb_build_typed_args_and_boolean_contexts(self) -> None:
        queries = [
            "SELECT jsonb_build_array('a',1,'b',1.2,'c',true,'d',null,'e',json '{\"x\": 3, \"y\": [1,2,3]}')",
            "SELECT jsonb_build_object('a',1,'b',1.2,'c',true,'d',null,'e',json '{\"x\": 3, \"y\": [1,2,3]}')",
            "SELECT jsonb_build_object('a', jsonb_build_object('b',false,'c',99), 'd', jsonb_build_object('e',array[9,8,7]::int[]))",
            "SELECT jsonb_build_array('{{1,2},{3,4}}'::int[], ARRAY[true, false], '{}'::text[])",
            "SELECT jsonb_build_object(true, 1, false, 'no')",
            # Non-scalar keys must raise 22023
            "SELECT jsonb_build_object('{a,b,c}'::text[], '{d,e,f}'::text[])",
            "SELECT jsonb_build_object(json '{\"a\":1,\"b\":2}', 3)",
            "SELECT jsonb_build_object('{1,2,3}'::int[], 3)",
            "SELECT jsonb_build_object(NULL::int[], 1)",
            "SELECT jsonb_build_object(NULL::json, 1)",
            "SELECT jsonb_build_object((1, 2), 3)",
            # jsonb_contains / contained / exists* in boolean contexts
            "SELECT jsonb_contains('{\"a\":1}', '{\"a\":1}') = true",
            "SELECT jsonb_contains('{\"a\":1}', '{\"b\":1}') = false",
            "SELECT NOT jsonb_contains('{\"a\":1}', '{\"b\":1}')",
            "SELECT jsonb_contained('{\"a\":1}', '{\"a\":1,\"b\":2}') AND true",
            "SELECT CASE WHEN jsonb_exists('{\"a\":1}', 'a') THEN 'yes' ELSE 'no' END",
            "SELECT CASE WHEN jsonb_exists_any('{\"a\":1}', ARRAY['x','y']) THEN 'yes' ELSE 'no' END",
            "SELECT jsonb_exists_all('{\"a\":1,\"b\":2}', ARRAY['a','b'])::text",
            "SELECT jsonb_build_object('has_a', jsonb_exists('{\"a\":1}', 'a'), 'miss', jsonb_contains('{\"a\":1}', '{\"b\":1}'))",
            "SELECT COUNT(*) FILTER (WHERE jsonb_contains(j, '{\"a\":1}')) FROM (VALUES ('{\"a\":1}'::jsonb), ('{\"b\":2}'::jsonb)) AS t(j)",
            "SELECT bool_and(jsonb_exists(j, 'a')) FROM (VALUES ('{\"a\":1}'::jsonb), ('{\"a\":2}'::jsonb)) AS t(j)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_multi_d_array_casts(self) -> None:
        queries = [
            "SELECT '{{1,2,3},{4,5,6}}'::int[]",
            "SELECT '{{1,2,3},{4,5,6},{7,8,9}}'::int[]",
            "SELECT '[0:2][0:2]={{1,2,3},{4,5,6},{7,8,9}}'::int[]",
            "SELECT '[1:3][1:3]={{1,2,3},{4,5,6},{7,8,9}}'::int[]",
            "SELECT '[1:2][0:1]={{1,2},{3,4}}'::int[]",
            "SELECT '[2][2]={{1,2},{3,4}}'::int[]",
            "SELECT '[2]={1,7}'::int[]",
            "SELECT '{{},{}}'::text[]",
            "SELECT '{{},{}}'::int[]",
            "SELECT '{{{1,2,3,4},{2,3,4,5}},{{3,4,5,6},{4,5,6,7}}}'::text[]",
            "SELECT '{{{1,2},{3,4}},{{5,6},{7,8}}}'::int[]",
            "SELECT ('{{1,2,3},{4,5,6},{7,8,9}}'::int[])::text[]",
            "SELECT CAST('{{{{{{a,bb,ccc}}}}}}' AS text[])",
            "SELECT '{{true,false},{null,true}}'::bool[]",
            "SELECT '{{1.5,2.5},{3.5,4.5}}'::float8[]",
            # Error cases: rectangularity, depth, malformed syntax, bounds
            "SELECT '{{1},{2,3}}'::int[]",
            "SELECT '{{1},{}}'::text[]",
            "SELECT '{{},{1}}'::text[]",
            "SELECT '{{1},{{2}}}'::text[]",
            "SELECT '{{{1}},{2}}'::text[]",
            "SELECT '{{},{{}}}'::text[]",
            "SELECT '{{{}},{}}'::text[]",
            "SELECT '{{1,{2}},{2,3}}'::text[]",
            "SELECT '[0:1][0:1]={{},{}}'::text[]",
            "SELECT '[2]={1}'::int[]",
            "SELECT '[1:]={1}'::int[]",
            "SELECT '[:1]={1}'::int[]",
            "SELECT '[1:0]={}'::int[]",
            "SELECT '[1:-1]={}'::int[]",
            "SELECT '[2147483646:2147483647]={1,2}'::int[]",
            "SELECT '[21474836488:21474836489]={1,2}'::int[]",
            "SELECT '[-2147483649:-2147483648]={1,2}'::int[]",
            "SELECT '{{{{{{{1}}}}}}}'::int[]",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_substr_and_trim_bytea_parity(self) -> None:
        self.assert_pg_parity("SET bytea_output TO escape")
        queries = [
            "SELECT substr('1234567890', -1, 5)",
            "SELECT substr('1234567890', 0, 5)",
            "SELECT substr('1234567890', 5, -1)",
            "SELECT SUBSTRING('string' FROM -10 FOR 2147483646)",
            "SELECT SUBSTRING('string' FROM -10 FOR -2147483646)",
            "SELECT substr('1234567890'::bytea, -1, 5)",
            "SELECT substr('1234567890'::bytea, 5, -1)",
            "SELECT SUBSTRING('string'::bytea FROM -10 FOR 2147483646)",
            "SELECT SUBSTRING('string'::bytea FROM -10 FOR -2147483646)",
            "SELECT trim(E'\\\\000'::bytea FROM E'\\\\000Tom\\\\000'::bytea)",
            "SELECT trim(LEADING E'\\\\000'::bytea FROM E'\\\\000Tom\\\\000'::bytea)",
            "SELECT trim(TRAILING E'\\\\000'::bytea FROM E'\\\\000Tom\\\\000'::bytea)",
            "SELECT btrim(E'\\\\000trim\\\\000'::bytea, ''::bytea)",
            "SELECT trim(NULL::text FROM 'abc')",
            "SELECT trim('a'::bytea)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

        # SQLite substr/trim semantics preserved
        res = _run_eval(
            str(REPO_ROOT),
            "SELECT substr('abcdef', -2, 2), trim('  hi  ');",
            "sqlite",
        )
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(res.stdout.strip(), "ef\thi")

    def test_window_misuse_42p20_and_to_base_bigint(self) -> None:
        self.assert_pg_parity("CREATE TEMP TABLE s74_emp (dep text, sal int)")
        self.assert_pg_parity("INSERT INTO s74_emp VALUES ('a', 100), ('b', 200)")
        queries = [
            "SELECT rank() OVER (ORDER BY 1), count(*) FROM s74_emp GROUP BY 1",
            "SELECT * FROM s74_emp WHERE row_number() OVER (ORDER BY sal) < 10",
            "DELETE FROM s74_emp WHERE (rank() OVER (ORDER BY sal)) > 10",
            "DELETE FROM s74_emp RETURNING rank() OVER (ORDER BY sal)",
            "SELECT to_bin(-1234), to_bin(-1234::bigint)",
            "SELECT to_oct(-1234), to_oct(-1234::bigint)",
            "SELECT to_hex(-1234), to_hex(-1234::bigint)",
            "SELECT to_hex(256*256*256 - 1), to_hex(256::bigint*256::bigint*256::bigint*256::bigint - 1)",
            "SELECT to_hex(COALESCE(NULL, -1234::bigint)), to_bin(0::bigint - 1234)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

        # SQLite window misuse keeps 42803
        res = _run_eval(
            str(REPO_ROOT),
            "SELECT 1 WHERE row_number() OVER (ORDER BY 1) = 1;",
            "sqlite",
        )
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("42803", res.stderr + res.stdout)


if __name__ == "__main__":
    unittest.main()
