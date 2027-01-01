#!/usr/bin/env python3
"""Wave 29 (S107): interval::text normalization, scalar ROW(...) constructor,
sinh/cosh PG17.12 parity, and jsonpath WHERE parity."""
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
class TestPgW29S107Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w29_s107_", dir=base_tmp)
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

    def test_01_interval_text_cast_and_order_parity(self) -> None:
        ddl = "CREATE TABLE s107_win_ts (id INT PRIMARY KEY, iv INTERVAL)"
        ins = (
            "INSERT INTO s107_win_ts VALUES "
            "(1, '1 hour'), "
            "(2, '2 hours'), "
            "(3, 'infinity'), "
            "(4, '-infinity'), "
            "(5, '30 mins'), "
            "(6, '1 day')"
        )
        for client in (self.pg_client, self.art_client):
            self.assertIsNone(client.simple_query(ddl)["sqlstate"])
            self.assertIsNone(client.simple_query(ins)["sqlstate"])

        queries = [
            # Exact S11 s11_05_interval_infinity_range_order query
            "SELECT id, iv::text AS iv_txt, "
            "COUNT(*) OVER (ORDER BY iv RANGE BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS cum_iv "
            "FROM s107_win_ts ORDER BY iv, id",
            "SELECT id, CAST(iv AS VARCHAR) FROM s107_win_ts ORDER BY id",
            "SELECT id, COALESCE(iv, '1 hour'::interval)::text FROM s107_win_ts ORDER BY id",
            "SELECT id, (CASE WHEN id > 2 THEN iv ELSE '45 mins'::interval END)::text FROM s107_win_ts ORDER BY id",
            "SELECT ('-1 year'::interval)::text, ('-1 mon'::interval)::text, ('-1 day'::interval)::text",
            "SELECT ('1 year -2 days 3 hours'::interval)::text, ('0'::interval)::text, (NULL::interval)::text",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)

    def test_02_scalar_row_constructor_and_quoting_parity(self) -> None:
        queries = [
            "SELECT row(), row(1), row(1, 'a', true), row(NULL), row(NULL, NULL), row('', NULL), row(NULL, ''), row(NULL, 'NULL', 'null')",
            "SELECT row('', ' ', 'a b', 'a,b', 'a\"b', E'a\\\\b', 'a(b', 'a)b', '{}', '[]', 'a''b')",
            "SELECT row(E'a\\tb', E'a\\nb', E'a\\rb')",
            "SELECT row(row(1, 'a,b'), 2), row('{\"a\":1}'::jsonb, '{1,2}'::int[])",
            "SELECT row('30 mins'::interval, 1.5::float4, 0.0::float8, -0.0::float8)",
            "SELECT row(E'\\\\x0102'::bytea)",
            "SELECT row(1, 'a', true)::text, row(1, 2)::record, (1, 'a', true)",
            "SELECT ARRAY[row(1, 'a'), row(2, 'b,c')]",
            "SELECT row(1, 2) = row(1, 2), row(1, 2) < row(1, 10), row(1, NULL) = row(1, NULL), row(1, NULL) IS DISTINCT FROM row(1, NULL)",
            "SELECT row(1, 2) BETWEEN row(1, 1) AND row(1, 3), row(1, 2) IN (row(1, 1), row(1, 2))",
            "SELECT row() IS NULL, row() IS NOT NULL, row(NULL) IS NULL, row(NULL) IS NOT NULL",
            "SELECT row(NULL, NULL) IS NULL, row(NULL, 1) IS NULL, row(NULL, 1) IS NOT NULL, row(1, 2) IS NOT NULL",
            "SELECT row(NULL, row(NULL, NULL)) IS NULL, row(NULL, row(1, NULL)) IS NULL",
            "SELECT to_json(row(1, 'a', true)), to_jsonb(row(1, 'a', true)), row_to_json(row(1, 'a', true))",
            "SELECT row_to_json(row(1, 'a', true), true), json_build_array(row(1, 'a')), jsonb_build_array(row(1, 'a'))",
            # Error cases
            "SELECT row(1, 2)::jsonb",
            "SELECT row(1, 2)::json",
            "SELECT jsonb_build_object(row(1), 2)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)

    def test_03_sqlite_row_value_preserved(self) -> None:
        res_pair = _run_eval(REPO_ROOT, "SELECT (1, 2);", "sqlite")
        self.assertNotEqual(res_pair.returncode, 0)
        self.assertIn("row value misused", res_pair.stdout + res_pair.stderr)

        res_fn = _run_eval(REPO_ROOT, "SELECT row(1, 2);", "sqlite")
        self.assertNotEqual(res_fn.returncode, 0)
        self.assertIn("no such function: row", res_fn.stdout + res_fn.stderr)

    def test_04_hyperbolic_overflow_pg_parity(self) -> None:
        queries = [
            "SELECT sinh(711::float8), sinh((-711)::float8), cosh(711::float8), cosh((-711)::float8)",
            "SELECT sinh(1e308::float8), sinh((-1e308)::float8), cosh(1e308::float8), cosh((-1e308)::float8)",
            "SELECT sinh('infinity'::float8), sinh('-infinity'::float8), sinh('nan'::float8)",
            "SELECT cosh('infinity'::float8), cosh('-infinity'::float8), cosh('nan'::float8)",
            "SELECT exp(711::float8)",
            "SELECT sinh('1e400'::float8)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)

    def test_05_jsonpath_where_pg_parity(self) -> None:
        ddl = "CREATE TABLE s107_jp (id INT PRIMARY KEY, payload JSONB)"
        ins = (
            "INSERT INTO s107_jp VALUES "
            "(1, '{\"score\":15}'), "
            "(2, '{\"score\":40}'), "
            "(3, '{\"score\":5}')"
        )
        for client in (self.pg_client, self.art_client):
            self.assertIsNone(client.simple_query(ddl)["sqlstate"])
            self.assertIsNone(client.simple_query(ins)["sqlstate"])

        for sql in (
            "SELECT COUNT(*) FROM s107_jp WHERE payload @? '$.score ? (@ > 10)'",
            "SELECT COUNT(*) FROM s107_jp WHERE payload @@ '$.score > 10'",
            "SELECT id FROM s107_jp WHERE payload @? '$.score ? (@ > 10)' ORDER BY id",
            "SELECT id FROM s107_jp WHERE NOT (payload @@ '$.score > 10') ORDER BY id",
        ):
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)


if __name__ == "__main__":
    unittest.main()
