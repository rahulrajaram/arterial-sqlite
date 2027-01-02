#!/usr/bin/env python3
"""Wave 36 (S154): PG multi-arg DISTINCT json/jsonb_object_agg, float8/bool statefuncs,
array_shuffle/array_sample, and 2-arg width_bucket parity."""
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
class TestPgW36S154Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w36_s154_", dir=base_tmp)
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

    def test_distinct_object_agg(self) -> None:
        for sql in (
            "SELECT jsonb_object_agg(DISTINCT 'a', 'abc')",
            "SELECT jsonb_object_agg(DISTINCT k, v) FROM (VALUES ('a', 1), ('a', 1), ('a', 2), ('b', 3)) t(k, v)",
            "SELECT jsonb_object_agg(DISTINCT k, v) FROM (VALUES ('a', 2), ('a', 1), ('b', 3)) t(k, v)",
            "SELECT json_object_agg(DISTINCT k, v) FROM (VALUES ('a', 2), ('a', 1), ('b', 3)) t(k, v)",
            "SELECT jsonb_object_agg(DISTINCT k, v) FROM (VALUES ('a', NULL::int), ('a', 1)) t(k, v)",
        ):
            self.assert_pgwire_parity(sql)

    def test_float8_state_funcs(self) -> None:
        for sql in (
            "SELECT float8_accum('{4,140,2900}'::float8[], 100)",
            "SELECT float8_accum('{0,0,0}'::float8[], 42)",
            "SELECT float8_regr_accum('{4,140,2900,1290,83075,15050}'::float8[], 200, 100)",
            "SELECT float8_combine('{3,60,200}'::float8[], '{0,0,0}'::float8[])",
            "SELECT float8_combine('{0,0,0}'::float8[], '{2,180,200}'::float8[])",
            "SELECT float8_combine('{3,60,200}'::float8[], '{2,180,200}'::float8[])",
            "SELECT float8_regr_combine('{3,60,200,750,20000,2000}'::float8[], '{0,0,0,0,0,0}'::float8[])",
            "SELECT float8_regr_combine('{0,0,0,0,0,0}'::float8[], '{2,180,200,740,57800,-3400}'::float8[])",
            "SELECT float8_regr_combine('{3,60,200,750,20000,2000}'::float8[], '{2,180,200,740,57800,-3400}'::float8[])",
            "SELECT float8_combine('{1,2}'::float8[], '{0,0,0}'::float8[])",
        ):
            self.assert_pgwire_parity(sql)

    def test_bool_state_funcs(self) -> None:
        for sql in (
            """SELECT
                 booland_statefunc(NULL, NULL) IS NULL,
                 booland_statefunc(TRUE, NULL) IS NULL,
                 booland_statefunc(FALSE, NULL) IS NULL,
                 booland_statefunc(NULL, TRUE) IS NULL,
                 booland_statefunc(NULL, FALSE) IS NULL,
                 booland_statefunc(TRUE, TRUE),
                 NOT booland_statefunc(TRUE, FALSE),
                 NOT booland_statefunc(FALSE, TRUE),
                 NOT booland_statefunc(FALSE, FALSE)""",
            """SELECT
                 boolor_statefunc(NULL, NULL) IS NULL,
                 boolor_statefunc(TRUE, NULL) IS NULL,
                 boolor_statefunc(FALSE, NULL) IS NULL,
                 boolor_statefunc(NULL, TRUE) IS NULL,
                 boolor_statefunc(NULL, FALSE) IS NULL,
                 boolor_statefunc(TRUE, TRUE),
                 boolor_statefunc(TRUE, FALSE),
                 boolor_statefunc(FALSE, TRUE),
                 NOT boolor_statefunc(FALSE, FALSE)""",
        ):
            self.assert_pgwire_parity(sql)

    def test_array_shuffle_and_sample(self) -> None:
        for sql in (
            "SELECT array_shuffle('{1,2,3,4,5,6}'::int[]) <@ '{1,2,3,4,5,6}'",
            "SELECT array_shuffle('{1,2,3,4,5,6}'::int[]) @> '{1,2,3,4,5,6}'",
            "SELECT array_dims(array_shuffle('[-1:2][2:3]={{1,2},{3,NULL},{5,6},{7,8}}'::int[]))",
            "SELECT array_dims(array_shuffle('{{{1,2},{3,NULL}},{{5,6},{7,8}},{{9,10},{11,12}}}'::int[]))",
            "SELECT array_shuffle('{}'::int[])",
            "SELECT array_sample('{1,2,3,4,5,6}'::int[], 3) <@ '{1,2,3,4,5,6}'",
            "SELECT array_length(array_sample('{1,2,3,4,5,6}'::int[], 3), 1)",
            "SELECT array_dims(array_sample('[-1:2][2:3]={{1,2},{3,NULL},{5,6},{7,8}}'::int[], 3))",
            "SELECT array_dims(array_sample('{{{1,2},{3,NULL}},{{5,6},{7,8}},{{9,10},{11,12}}}'::int[], 2))",
            "SELECT array_sample('{1,2,3}'::int[], 0)",
            "SELECT array_sample('{1,2,3,4,5,6}'::int[], -1)",
            "SELECT array_sample('{1,2,3,4,5,6}'::int[], 7)",
        ):
            self.assert_pgwire_parity(sql)

    def test_width_bucket_array(self) -> None:
        for sql in (
            "SELECT width_bucket(0, ARRAY[1, 3, 5, 10])",
            "SELECT width_bucket(1, ARRAY[1, 3, 5, 10])",
            "SELECT width_bucket(2, ARRAY[1, 3, 5, 10])",
            "SELECT width_bucket(10, ARRAY[1, 3, 5, 10])",
            "SELECT width_bucket(11, ARRAY[1, 3, 5, 10])",
            "SELECT width_bucket(NULL::int, ARRAY[1, 3, 5, 10])",
            "SELECT width_bucket(5, ARRAY[]::int[])",
            "SELECT width_bucket(5, ARRAY[1, NULL, 5])",
            "SELECT width_bucket(-5.2::float8, ARRAY[1, 3, 9, 'NaN', 'NaN']::float8[])",
            "SELECT width_bucket(77::float8, ARRAY[1, 3, 9, 'NaN', 'NaN']::float8[])",
            "SELECT width_bucket('NaN'::float8, ARRAY[1, 3, 9, 'NaN', 'NaN']::float8[])",
        ):
            self.assert_pgwire_parity(sql)


if __name__ == "__main__":
    unittest.main()
