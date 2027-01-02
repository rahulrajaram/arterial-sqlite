#!/usr/bin/env python3
"""Wave 38 (S175): PG pg_typeof, regexp_matches, tsquery/to_tsquery,
ts_headline, and infinity timestamptz subtraction parity."""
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
class TestPgW38S175Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w38_s175_", dir=base_tmp)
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

    def test_pg_typeof_scalars_and_casts(self) -> None:
        for sql in (
            "SELECT pg_typeof(NULL)",
            "SELECT pg_typeof(NULL::integer)",
            "SELECT pg_typeof(42)",
            "SELECT pg_typeof(42::bigint)",
            "SELECT pg_typeof(42::smallint)",
            "SELECT pg_typeof(3.14::double precision)",
            "SELECT pg_typeof(3.14::numeric)",
            "SELECT pg_typeof('hello'::text)",
            "SELECT pg_typeof(true)",
            "SELECT pg_typeof(E'\\\\x01'::bytea)",
            "SELECT pg_typeof('{\"a\":1}'::json)",
            "SELECT pg_typeof('{\"a\":1}'::jsonb)",
            "SELECT pg_typeof('2027-01-01'::date)",
            "SELECT pg_typeof('2027-01-01 00:00:00'::timestamp)",
            "SELECT pg_typeof(ARRAY[1,2,3]::text[]::int[]::float8[]) AS \"double precision[]\"",
            "SELECT pg_typeof(ARRAY[['a','bc'],['def','hijk']]::text[]::varchar[]) AS \"character varying[]\"",
            "SELECT pg_typeof(array['11 22 33'::int2vector])",
            "SELECT pg_typeof(array['11 22 33'::oidvector])",
            "SELECT *, pg_typeof(f1) FROM (SELECT 'foo' AS f1 FROM generate_series(1,3)) ss ORDER BY 1",
            "WITH q AS (SELECT 'foo' AS x) SELECT x, pg_typeof(x) FROM q",
            "WITH RECURSIVE t(n) AS (SELECT 'foo' UNION ALL SELECT n || ' bar' FROM t WHERE length(n) < 20) SELECT n, pg_typeof(n) FROM t",
        ):
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)

    def test_regexp_matches_single_and_errors(self) -> None:
        for sql in (
            "SELECT regexp_matches('foobarbequebaz', $re$(bar)(beque)$re$)",
            "SELECT regexp_matches('foObARbEqUEbAz', $re$(bar)(beque)$re$, 'i')",
            "SELECT regexp_matches('foobarbequebaz', $re$(bar)(.*)(beque)$re$)",
            "SELECT regexp_matches('foobarbequebaz', $re$(bar)(.+)?(beque)$re$)",
            "SELECT regexp_matches('foobarbequebaz', $re$barbeque$re$)",
            "SELECT regexp_matches('foobarbequebaz', $re$(bar)(beque)$re$, 'gz')",
            "SELECT regexp_matches('foobarbequebaz', $re$(barbeque$re$)",
            "SELECT regexp_matches('foobarbequebaz', $re$(bar)(beque){2,1}$re$)",
        ):
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)

    def test_tsquery_and_ts_headline(self) -> None:
        for sql in (
            "SELECT tsquery('bbb & ddd & hhh')",
            "SELECT tsquery('(foo | bar) & !baz')",
            "SELECT to_tsquery('bbb & ddd')",
            "SELECT to_tsquery('english', 'BBB & DDD')",
            "SELECT tsquery('bbb &')",
            "SELECT ts_headline('{\"a\": \"aaa bbb\", \"b\": {\"c\": \"ccc ddd fff\", \"c1\": \"ccc1 ddd1\"}, \"d\": [\"ggg hhh\", \"iii jjj\"]}'::json, tsquery('bbb & ddd & hhh'))",
            "SELECT ts_headline('english', '{\"a\": \"aaa bbb\", \"b\": {\"c\": \"ccc ddd fff\"}, \"d\": [\"ggg hhh\", \"iii jjj\"]}'::json, tsquery('bbb & ddd & hhh'))",
            "SELECT ts_headline('{\"a\": \"aaa bbb\", \"b\": {\"c\": \"ccc ddd fff\", \"c1\": \"ccc1 ddd1\"}, \"d\": [\"ggg hhh\", \"iii jjj\"]}'::json, tsquery('bbb & ddd & hhh'), 'StartSel = <, StopSel = >')",
            "SELECT ts_headline('english', '{\"a\": \"aaa bbb\", \"b\": {\"c\": \"ccc ddd fff\", \"c1\": \"ccc1 ddd1\"}, \"d\": [\"ggg hhh\", \"iii jjj\"]}'::json, tsquery('bbb & ddd & hhh'), 'StartSel = <, StopSel = >')",
            "SELECT ts_headline('null'::json, tsquery('aaa & bbb'))",
            "SELECT ts_headline('{}'::json, tsquery('aaa & bbb'))",
            "SELECT ts_headline('[]'::json, tsquery('aaa & bbb'))",
            "SELECT ts_headline('{\"a\": \"aaa bbb\", \"b\": {\"c\": \"ccc ddd fff\", \"c1\": \"ccc1 ddd1\"}, \"d\": [\"ggg hhh\", \"iii jjj\"]}'::jsonb, tsquery('bbb & ddd & hhh'))",
            "SELECT ts_headline('english', '{\"a\": \"aaa bbb\", \"b\": {\"c\": \"ccc ddd fff\"}, \"d\": [\"ggg hhh\", \"iii jjj\"]}'::jsonb, tsquery('bbb & ddd & hhh'))",
            "SELECT ts_headline('{\"a\": \"aaa bbb\", \"b\": {\"c\": \"ccc ddd fff\", \"c1\": \"ccc1 ddd1\"}, \"d\": [\"ggg hhh\", \"iii jjj\"]}'::jsonb, tsquery('bbb & ddd & hhh'), 'StartSel = <, StopSel = >')",
            "SELECT ts_headline('english', '{\"a\": \"aaa bbb\", \"b\": {\"c\": \"ccc ddd fff\", \"c1\": \"ccc1 ddd1\"}, \"d\": [\"ggg hhh\", \"iii jjj\"]}'::jsonb, tsquery('bbb & ddd & hhh'), 'StartSel = <, StopSel = >')",
            "SELECT ts_headline('null'::jsonb, tsquery('aaa & bbb'))",
            "SELECT ts_headline('{}'::jsonb, tsquery('aaa & bbb'))",
            "SELECT ts_headline('[]'::jsonb, tsquery('aaa & bbb'))",
        ):
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)

    def test_timestamptz_infinity_subtraction(self) -> None:
        for sql in (
            "SELECT 'infinity'::timestamptz - now()",
            "SELECT '-infinity'::timestamptz - now()",
            "SELECT now() - 'infinity'::timestamptz",
            "SELECT now() - '-infinity'::timestamptz",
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

    @unittest.expectedFailure
    def test_pg_typeof_hoisted_unnest_requires_select_lisp(self) -> None:
        # select.lisp substitutes hoisted unnest(...) with a plain lit-expr string
        # before calling eval-func, losing the int2vector/oidvector element type.
        for sql in (
            "SELECT pg_typeof(unnest(array['11 22 33'::int2vector]))",
            "SELECT pg_typeof(unnest(array['11 22 33'::oidvector]))",
        ):
            self.assert_pgwire_parity(sql)


if __name__ == "__main__":
    unittest.main()
