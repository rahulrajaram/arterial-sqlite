#!/usr/bin/env python3
"""W23 S75 differential & dialect-isolation tests for PG formatting, window validation,
JSONB canonicalization, and schema-qualified CTE shadowing."""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = (
    os.environ.get("ARTERIAL_BIN")
    or shutil.which("arterial")
    or "/fast/tmp/arterial-c56/arterial"
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _resolve_pg() -> tuple[str | None, str | None]:
    pg_bin = os.environ.get("PG_BIN")
    if not pg_bin:
        found = shutil.which("initdb")
        pg_bin = os.path.dirname(os.path.realpath(found)) if found else None
    pg_lib = os.environ.get("PG_LIB")
    return pg_bin, pg_lib


def _start_server(db_path: str, dialect: str) -> tuple[subprocess.Popen[bytes], int]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_MODE"] = "server"
    env["ASQL_DIALECT"] = dialect
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = pg_oracle.PG_DEFAULT_HOST
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = "1"
    proc = subprocess.Popen(
        [DEFAULT_ARTERIAL, "run", str(REPO_ROOT / "load.lisp")],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )
    assert proc.stdout is not None and proc.stderr is not None
    while True:
        line = proc.stdout.readline()
        if not line:
            err = proc.stderr.read().decode("utf-8", "replace")
            raise RuntimeError(f"arterial-sql exited early ({proc.returncode}): {err}")
        text = line.decode("utf-8", "replace").strip()
        if text.startswith("READY "):
            return proc, int(text.split()[1])


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestW23S75PgFmtAndCte(unittest.TestCase):
    tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_pg_proc: subprocess.Popen[bytes] | None = None
    art_pg: pg_oracle.PgWireClient | None = None
    art_sq_proc: subprocess.Popen[bytes] | None = None
    art_sq: pg_oracle.PgWireClient | None = None
    pg_dir: str | None = None
    pg_bin: str | None = None
    pg_env: dict[str, str] | None = None
    pg_client: pg_oracle.PgWireClient | None = None

    @classmethod
    def setUpClass(cls) -> None:
        pg_bin, pg_lib = _resolve_pg()
        if not pg_bin or not os.path.isfile(os.path.join(pg_bin, "initdb")):
            raise unittest.SkipTest("PostgreSQL 17 binaries unavailable (set PG_BIN)")
        cls.pg_bin = pg_bin
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s75_", dir="/fast/tmp")

        cls.art_pg_proc, pg_port_art = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.tmpdir.name, "art_pg.db")
        )
        cls.art_pg = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            pg_port_art,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

        cls.art_sq_proc, sq_port_art = _start_server(
            os.path.join(cls.tmpdir.name, "art_sq.db"), "sqlite"
        )
        cls.art_sq = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            sq_port_art,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

        cls.pg_dir = os.path.join(cls.tmpdir.name, "pgdata")
        cls.pg_env = os.environ.copy()
        cls.pg_env["LC_ALL"] = "C"
        if pg_lib:
            existing = cls.pg_env.get("LD_LIBRARY_PATH", "")
            cls.pg_env["LD_LIBRARY_PATH"] = f"{pg_lib}:{existing}" if existing else pg_lib
        subprocess.run(
            [
                os.path.join(pg_bin, "initdb"),
                "-D",
                cls.pg_dir,
                "-U",
                pg_oracle.PG_DEFAULT_USER,
                "--auth=trust",
                "-E",
                "UTF8",
                "--locale=C",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        pg_port = pg_oracle._pick_free_port()
        subprocess.run(
            [
                os.path.join(pg_bin, "pg_ctl"),
                "-D",
                cls.pg_dir,
                "-l",
                os.path.join(cls.tmpdir.name, "pg.log"),
                "-o",
                f"-p {pg_port} -k {cls.tmpdir.name} -h 127.0.0.1",
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
        )
        cls.pg_client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        for client in (cls.art_pg, cls.art_sq, cls.pg_client):
            if client is not None:
                client.close()
        for proc in (cls.art_pg_proc, cls.art_sq_proc):
            if proc is not None:
                proc.terminate()
                try:
                    proc.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    proc.kill()
                    proc.wait(timeout=5)
                if proc.stdout is not None:
                    proc.stdout.close()
                if proc.stderr is not None:
                    proc.stderr.close()
        if cls.pg_dir and cls.pg_bin and cls.pg_env:
            subprocess.run(
                [os.path.join(cls.pg_bin, "pg_ctl"), "-D", cls.pg_dir, "stop", "-m", "fast"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()

    def _assert_pg_match(self, sql: str) -> None:
        assert self.pg_client is not None and self.art_pg is not None
        pg = self.pg_client.simple_query(sql)
        art = self.art_pg.simple_query(sql)
        self.assertIsNone(pg["sqlstate"], f"PG failed on {sql}: {pg}")
        self.assertIsNone(art["sqlstate"], f"ART failed on {sql}: {art}")
        self.assertEqual(art["rows"], pg["rows"], f"PG parity mismatch for: {sql}")

    def test_pg_float_and_jsonb_cast_formatting(self) -> None:
        assert self.pg_client is not None and self.art_pg is not None and self.art_sq is not None
        for q in (
            "SELECT (-3)::float4, (-3)::float8, (-3)::numeric, 0::float8, '-0.0'::float8",
            "SELECT x, lag(x, 1) OVER (ORDER BY x) FROM (SELECT x::numeric AS x FROM generate_series(1, 3) x) s ORDER BY x",
            "SELECT SUM(n::numeric) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) FROM (VALUES (1, 1.01), (2, 2), (3, 3)) v(i, n)",
            "SELECT '1.0'::jsonb::float, '12345.05'::jsonb::float4, '12345.0000000000000000000000000000000000000000000005'::jsonb::float4, '12345.0000000000000000000000000000000000000000000005'::jsonb::float8",
        ):
            self._assert_pg_match(q)

        # SQLite mode over pgwire still preserves '.0' on REAL values
        sq = self.art_sq.simple_query("SELECT CAST(-3 AS REAL), CAST(0 AS REAL)")
        self.assertIsNone(sq["sqlstate"], sq)
        self.assertEqual(sq["rows"], [["-3.0", "0.0"]])

    def test_values_boolean_and_cte_subquery_propagation(self) -> None:
        assert self.art_sq is not None
        for q in (
            "VALUES (1, true), (2, false)",
            "SELECT i, b, bool_and(b) OVER w, bool_or(b) OVER w "
            "FROM (VALUES (1, true), (2, true), (3, false), (4, false), (5, true)) v(i, b) "
            "WINDOW w AS (ORDER BY i ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING) ORDER BY i",
            "WITH cte(i, b) AS (VALUES (1, true), (2, false)) SELECT * FROM cte ORDER BY i",
        ):
            self._assert_pg_match(q)

        # SQLite mode still renders VALUES(true) as 1/0
        sq = self.art_sq.simple_query("VALUES (1, true), (2, false)")
        self.assertIsNone(sq["sqlstate"], sq)
        self.assertEqual(sq["rows"], [["1", "1"], ["2", "0"]])

    def test_avg_and_stddev_pop_numeric_scales(self) -> None:
        for q in (
            "SELECT i, AVG(v::bigint) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) "
            "FROM (VALUES (1, 1), (2, 2), (3, NULL), (4, NULL)) t(i, v) ORDER BY i",
            "SELECT i, AVG(v::numeric) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) "
            "FROM (VALUES (1, 1.5), (2, 2.5), (3, NULL), (4, NULL)) t(i, v) ORDER BY i",
            "SELECT i, AVG(v::float8) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) "
            "FROM (VALUES (1, 1), (2, 2), (3, NULL)) t(i, v) ORDER BY i",
            "SELECT STDDEV_POP(n::bigint) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) "
            "FROM (VALUES (1, NULL), (2, 600), (3, 470), (4, 170), (5, 430), (6, 300)) r(i, n)",
        ):
            self._assert_pg_match(q)

    def test_jsonb_column_canonicalization(self) -> None:
        assert self.pg_client is not None and self.art_pg is not None
        setup = (
            "DROP TABLE IF EXISTS s75_nestjsonb;"
            "CREATE TEMP TABLE s75_nestjsonb (j jsonb);"
            "INSERT INTO s75_nestjsonb (j) VALUES ('{\"a\":[[\"b\",{\"x\":1}],[\"b\",{\"x\":2}]],\"c\":3}');"
            "INSERT INTO s75_nestjsonb (j) VALUES ('[[14,2,3]]');"
        )
        for s in setup.strip(";").split(";"):
            self.pg_client.simple_query(s)
            self.art_pg.simple_query(s)
        self._assert_pg_match("SELECT * FROM s75_nestjsonb WHERE j @> '{\"c\":3}'")
        self._assert_pg_match("SELECT j FROM s75_nestjsonb WHERE j @> '[[14]]'")

    def test_window_group_by_positional_42P20(self) -> None:
        assert self.pg_client is not None and self.art_pg is not None and self.art_sq is not None
        for client in (self.pg_client, self.art_pg, self.art_sq):
            client.simple_query("DROP TABLE IF EXISTS s75_emp")
            client.simple_query("CREATE TABLE s75_emp (depname text, salary int)")
            client.simple_query("INSERT INTO s75_emp VALUES ('a', 100)")

        q1 = "SELECT rank() OVER (ORDER BY 1), count(*) FROM s75_emp GROUP BY 1"
        pg1 = self.pg_client.simple_query(q1)
        art1 = self.art_pg.simple_query(q1)
        self.assertEqual(pg1["sqlstate"], "42P20")
        self.assertEqual(art1["sqlstate"], "42P20")

        q2 = "SELECT depname FROM s75_emp WHERE row_number() OVER (ORDER BY salary) < 10 GROUP BY 99"
        pg2 = self.pg_client.simple_query(q2)
        art2 = self.art_pg.simple_query(q2)
        self.assertEqual(pg2["sqlstate"], "42P20")
        self.assertEqual(art2["sqlstate"], "42P20")

        # SQLite mode preserves 42803
        sq1 = self.art_sq.simple_query(q1)
        self.assertEqual(sq1["sqlstate"], "42803")

    def test_schema_qualified_public_table_not_shadowed_by_cte(self) -> None:
        assert self.pg_client is not None and self.art_pg is not None
        for client in (self.pg_client, self.art_pg):
            client.simple_query("DROP TABLE IF EXISTS s75_t")
            client.simple_query("CREATE TABLE s75_t (f int)")
            client.simple_query("INSERT INTO s75_t VALUES (10), (20)")

        self._assert_pg_match("WITH s75_t AS (SELECT 999 AS f) SELECT SUM(f) FROM public.s75_t")
        self._assert_pg_match("WITH s75_t AS (SELECT 999 AS f) SELECT SUM(f) FROM s75_t")
        self._assert_pg_match(
            "WITH s75_t AS (SELECT 999 AS f) "
            "SELECT b.f AS base_f, c.f AS cte_f FROM public.s75_t b LEFT JOIN s75_t c ON true ORDER BY b.f"
        )
        self._assert_pg_match(
            "WITH RECURSIVE s75_t AS (SELECT 100 AS f UNION ALL SELECT f + 1 FROM public.s75_t WHERE f < 15) "
            "SELECT SUM(f) FROM s75_t"
        )


if __name__ == "__main__":
    unittest.main()
