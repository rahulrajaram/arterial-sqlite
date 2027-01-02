#!/usr/bin/env python3
"""Wave 50 (S248): unnest(int2vector/oidvector) and row_to_json composite-array parity."""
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
class TestPgW50S248Select(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w50_s248_", dir=base_tmp)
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
                art_res["columns"],
                pg_res["columns"],
                f"Columns mismatch for {sql!r}: PG={pg_res} ART={art_res}",
            )
            self.assertEqual(
                art_res["rows"],
                pg_res["rows"],
                f"Rows mismatch for {sql!r}: PG={pg_res} ART={art_res}",
            )

    def exec_both(self, sql: str) -> None:
        self.assertIsNone(self.pg_client.simple_query(sql)["sqlstate"], f"PG failed: {sql}")
        self.assertIsNone(self.art_client.simple_query(sql)["sqlstate"], f"ART failed: {sql}")

    def test_unnest_int2vector_oidvector_select_and_typeof(self) -> None:
        queries = [
            "select pg_typeof(unnest('11 22 33'::int2vector))",
            "select unnest('11 22 33'::int2vector)",
            "select pg_typeof(unnest('11 22 33'::oidvector))",
            "select unnest('11 22 33'::oidvector)",
            "select pg_typeof(unnest('11 22 33'::int2vector)), unnest('11 22 33'::int2vector)",
            "select pg_typeof(unnest('11 22 33'::oidvector)), unnest('11 22 33'::oidvector)",
            "select unnest(''::int2vector)",
            "select pg_typeof(unnest(''::int2vector))",
            "select unnest(''::oidvector)",
            "select pg_typeof(unnest(''::oidvector))",
            "select unnest(NULL::int2vector)",
            "select unnest(NULL::oidvector)",
            "select unnest('11 -1'::oidvector)",
            "select unnest('11 22'::int2vector) + 1",
            "select unnest('11 22'::oidvector)::text",
            "select pg_typeof(unnest('11'::oidvector)), generate_series(1, 3)",
            "select pg_typeof(unnest('11'::int2vector)), generate_series(1, 3)",
            "select unnest('11 22'::int2vector), unnest('1 2 3'::oidvector)",
            # Preserve W39 S187 array-of-vector behavior
            "select pg_typeof(unnest(array['11 22 33'::int2vector]))",
            "select pg_typeof(unnest(array['11 22 33'::oidvector]))",
            "select unnest(array['11 22 33'::int2vector]), pg_typeof(unnest(array['11 22 33'::int2vector]))",
            "select unnest(array['11 22 33'::oidvector]), pg_typeof(unnest(array['11 22 33'::oidvector]))",
            # FROM TVF unnest
            "select * from unnest('11 22 33'::int2vector)",
            "select * from unnest('11 22 33'::oidvector)",
            "select * from unnest(''::int2vector)",
            "select * from unnest(''::oidvector)",
            "select * from unnest('11 -1'::oidvector)",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self.assert_pgwire_parity(q)

    def test_unnest_vector_table_columns(self) -> None:
        self.exec_both("CREATE TABLE w50_vecs (id int, i2v int2vector, oidv oidvector)")
        self.exec_both("INSERT INTO w50_vecs VALUES (1, '10 20 30', '100 200')")
        self.exec_both("INSERT INTO w50_vecs VALUES (2, '', NULL)")
        for q in [
            "SELECT id, unnest(i2v), pg_typeof(unnest(i2v)) FROM w50_vecs ORDER BY id",
            "SELECT id, unnest(oidv), pg_typeof(unnest(oidv)) FROM w50_vecs ORDER BY id",
        ]:
            with self.subTest(sql=q):
                self.assert_pgwire_parity(q)

    def test_row_to_json_composite_arrays(self) -> None:
        queries = [
            # json.sql:107 and :115
            "SELECT row_to_json(q) FROM (SELECT $$a$$ || x AS b, y AS c, ARRAY[ROW(x.*,ARRAY[1,2,3]), ROW(y.*,ARRAY[4,5,6])] AS z FROM generate_series(1,2) x, generate_series(4,5) y) q",
            "SELECT row_to_json(q,true) FROM (SELECT $$a$$ || x AS b, y AS c, ARRAY[ROW(x.*,ARRAY[1,2,3]), ROW(y.*,ARRAY[4,5,6])] AS z FROM generate_series(1,2) x, generate_series(4,5) y) q",
            # Edge cases: NULL element, empty string vs NULL, bool/float, nested ROW, wrapper subquery
            "SELECT row_to_json(q) FROM (SELECT 1 AS a, ARRAY[ROW(1, 'hi', true, 1.5::float8), ROW(2, '', false, NULL::float8), NULL] AS z) q",
            "SELECT row_to_json(q) FROM (SELECT 1 AS a, ARRAY[ROW(1, NULL::text, ARRAY[1, NULL, 3])] AS z) q",
            "SELECT row_to_json(q) FROM (SELECT 1 AS a, ARRAY[ROW(1, ROW(2, 'x'))] AS z) q",
            "SELECT row_to_json(w) FROM (SELECT * FROM (SELECT $$a$$ || x AS b, ARRAY[ROW(x, ARRAY[1,2])] AS z FROM generate_series(1,2) x) q) w",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self.assert_pgwire_parity(q)


if __name__ == "__main__":
    unittest.main()
