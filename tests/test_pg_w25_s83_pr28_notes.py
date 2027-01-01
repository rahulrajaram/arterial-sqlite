#!/usr/bin/env python3
"""W25 S83 tests for PR #28 medium notes and Wave 24 Select/PGWire parity fixes."""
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
class TestW25S83Pr28Notes(unittest.TestCase):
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
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s83_", dir="/fast/tmp")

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
                [os.path.join(pg_bin := cls.pg_bin, "pg_ctl"), "-D", cls.pg_dir, "stop", "-m", "fast"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()

    def _exec_both(self, sql: str) -> None:
        assert self.pg_client is not None and self.art_pg is not None
        pg = self.pg_client.simple_query(sql)
        art = self.art_pg.simple_query(sql)
        self.assertIsNone(pg["sqlstate"], f"PG failed on {sql}: {pg}")
        self.assertIsNone(art["sqlstate"], f"ART failed on {sql}: {art}")

    def _assert_pg_match(self, sql: str) -> None:
        assert self.pg_client is not None and self.art_pg is not None
        pg = self.pg_client.simple_query(sql)
        art = self.art_pg.simple_query(sql)
        self.assertIsNone(pg["sqlstate"], f"PG failed on {sql}: {pg}")
        self.assertIsNone(art["sqlstate"], f"ART failed on {sql}: {art}")
        self.assertEqual(art["rows"], pg["rows"], f"PG parity mismatch for: {sql}")

    def _assert_pg_err(self, sql: str, code: str) -> None:
        assert self.pg_client is not None and self.art_pg is not None
        pg = self.pg_client.simple_query(sql)
        art = self.art_pg.simple_query(sql)
        self.assertEqual(pg["sqlstate"], code, f"PG expected {code} on {sql}: {pg}")
        self.assertEqual(art["sqlstate"], code, f"ART expected {code} on {sql}: {art}")

    def test_cross_join_ambiguous_where_42702(self) -> None:
        assert self.art_sq is not None
        for ddl in (
            "DROP TABLE IF EXISTS s83_a",
            "DROP TABLE IF EXISTS s83_b",
            "DROP TABLE IF EXISTS s83_c",
            "DROP TABLE IF EXISTS s83_ea",
            "DROP TABLE IF EXISTS s83_eb",
            "CREATE TABLE s83_a (x int, a_id int)",
            "CREATE TABLE s83_b (x int, b_id int)",
            "CREATE TABLE s83_c (y int)",
            "CREATE TABLE s83_ea (x int)",
            "CREATE TABLE s83_eb (x int)",
            "INSERT INTO s83_a VALUES (1, 10)",
            "INSERT INTO s83_b VALUES (2, 20)",
            "INSERT INTO s83_c VALUES (1)",
        ):
            self._exec_both(ddl)
            sq = self.art_sq.simple_query(ddl)
            self.assertIsNone(sq["sqlstate"], sq)

        # Disjoint non-empty leaves: previously pushed x = 1 to both leaves -> 0 rows!
        self._assert_pg_err("SELECT s83_a.a_id, s83_b.b_id FROM s83_a CROSS JOIN s83_b WHERE x = 1", "42702")
        sq_disjoint = self.art_sq.simple_query("SELECT s83_a.a_id, s83_b.b_id FROM s83_a CROSS JOIN s83_b WHERE x = 1")
        self.assertEqual(sq_disjoint["sqlstate"], "42702", sq_disjoint)

        # 3-way cross join with ambiguous column referencing third leaf
        self._assert_pg_err("SELECT s83_a.a_id FROM s83_a CROSS JOIN s83_c CROSS JOIN s83_b WHERE x = s83_c.y", "42702")

        # Empty leaves in PG mode still raise 42702
        self._assert_pg_err("SELECT * FROM s83_ea CROSS JOIN s83_eb WHERE x = 1", "42702")
        self._assert_pg_err("SELECT * FROM s83_a CROSS JOIN s83_eb WHERE x = 1", "42702")

        # Qualified column works as expected
        self._assert_pg_match("SELECT s83_a.x, s83_b.x FROM s83_a CROSS JOIN s83_b WHERE s83_a.x = 1")

        # JOIN ... USING merged column + CROSS JOIN
        self._assert_pg_match("SELECT x, s83_c.y FROM (s83_a JOIN s83_b USING (x)) CROSS JOIN s83_c WHERE x = 1")
        self._assert_pg_err("SELECT s83_a.a_id FROM (s83_a JOIN s83_b USING (x)) CROSS JOIN s83_ea WHERE x = 1", "42702")

    def test_cte_shadowed_table_scale_and_oid_isolation(self) -> None:
        self._exec_both("DROP TABLE IF EXISTS s83_num")
        self._exec_both("CREATE TABLE s83_num (a numeric(10, 2))")
        self._exec_both("INSERT INTO s83_num VALUES (1)")

        # CTE without numeric scale shadowing scaled table must not leak 1.00
        self._assert_pg_match("WITH s83_num AS (SELECT 1 AS a) SELECT a FROM s83_num")
        self._assert_pg_match("WITH s83_num AS (SELECT * FROM (VALUES (1)) v(a)) SELECT a FROM s83_num")
        # Schema-qualified public.s83_num still uses table's scale
        self._assert_pg_match("WITH s83_num AS (SELECT 1 AS a) SELECT a FROM public.s83_num")

        # Shadowing int/bool base tables must not leak int/bool OID or avg scale
        self._exec_both("DROP TABLE IF EXISTS s83_int_t")
        self._exec_both("CREATE TABLE s83_int_t (a int)")
        self._assert_pg_match("WITH s83_int_t AS (SELECT 1.5::float8 AS a) SELECT avg(a) FROM s83_int_t")

        self._exec_both("DROP TABLE IF EXISTS s83_bool_t")
        self._exec_both("CREATE TABLE s83_bool_t (a bool)")
        self._assert_pg_match("WITH s83_bool_t AS (SELECT 1 AS a) SELECT a FROM s83_bool_t")

    def test_subquery_star_boolean_oid_alignment(self) -> None:
        self._exec_both("DROP TABLE IF EXISTS s83_child")
        self._exec_both("DROP TABLE IF EXISTS s83_parent")
        self._exec_both("CREATE TABLE s83_parent (k int, pd int)")
        self._exec_both("CREATE TABLE s83_child (k int, cd int, flag bool)")
        self._exec_both("INSERT INTO s83_parent VALUES (1, 10), (2, 20), (3, 30)")
        self._exec_both("INSERT INTO s83_child VALUES (1, 100, false)")

        self._assert_pg_match(
            "SELECT p.*, linked FROM s83_parent p "
            "LEFT JOIN (SELECT c.*, true AS linked FROM s83_child c) AS ss "
            "ON (p.k = ss.k) ORDER BY p.k"
        )
        self._assert_pg_match(
            "SELECT p.k, ss.flag, ss.linked FROM s83_parent p "
            "LEFT JOIN (SELECT c.*, true AS linked FROM s83_child c) AS ss "
            "ON (p.k = ss.k) ORDER BY p.k"
        )

    def test_outer_correlated_aggregates_in_scalar_subqueries(self) -> None:
        self._exec_both("DROP TABLE IF EXISTS s83_bool_empty")
        self._exec_both("CREATE TABLE s83_bool_empty (b1 bool)")

        # Outer-level aggregate inside subquery FILTER (aggregates.sql:885, 907)
        self._assert_pg_match(
            "SELECT (SELECT count(*) FILTER (WHERE outer_c <> 0) FROM (VALUES (1)) t0(inner_c)) "
            "FROM (VALUES (2), (3)) t1(outer_c)"
        )
        self._assert_pg_match(
            "SELECT (SELECT max(0) FILTER (WHERE b1)) FROM s83_bool_empty"
        )

        # Inner-level aggregate stays inner
        self._assert_pg_match(
            "SELECT (SELECT count(*) FROM (VALUES (1)) t0(inner_c)) "
            "FROM (VALUES (2), (3)) t1(outer_c)"
        )
        self._assert_pg_match(
            "SELECT (SELECT count(inner_c) FILTER (WHERE outer_c <> 0) FROM (VALUES (1)) t0(inner_c)) "
            "FROM (VALUES (2), (3)) t1(outer_c)"
        )

        # Mixed outer + inner aggregate, GROUP BY, and outer agg in subquery WHERE
        self._assert_pg_match(
            "SELECT (SELECT max(outer_c) + min(inner_c) FROM (VALUES (1), (5)) t0(inner_c)) "
            "FROM (VALUES (2), (3)) t1(outer_c)"
        )
        self._assert_pg_match(
            "SELECT outer_c, (SELECT count(*) FILTER (WHERE outer_c <> 0) FROM (VALUES (1)) t0(inner_c)) "
            "FROM (VALUES (2), (3)) t1(outer_c) GROUP BY outer_c ORDER BY outer_c"
        )
        self._assert_pg_match(
            "SELECT (SELECT 1 FROM (VALUES (1)) t0(inner_c) WHERE sum(outer_c) > 0) "
            "FROM (VALUES (2), (3)) t1(outer_c)"
        )

        # Nested aggregate error 42803
        self._assert_pg_err(
            "SELECT (SELECT max(outer_c) FILTER (WHERE sum(outer_c) > 0) FROM (VALUES (1)) t0(inner_c)) "
            "FROM (VALUES (2), (3)) t1(outer_c)",
            "42803",
        )


if __name__ == "__main__":
    unittest.main()
