#!/usr/bin/env python3
"""S68 differential parity tests for window functions (live PG 17.12 + SQLite sanity)."""
from __future__ import annotations

import math
import os
import pathlib
import shutil
import sqlite3
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = (
    os.environ.get("ARTERIAL_BIN")
    or shutil.which("arterial")
    or "/fast/tmp/arterial-c56/arterial"
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import bench_ecommerce as be  # noqa: E402
import pg_oracle  # noqa: E402


def _resolve_pg() -> tuple[str | None, str | None]:
    pg_bin = os.environ.get("PG_BIN")
    if not pg_bin:
        found = shutil.which("initdb")
        pg_bin = os.path.dirname(os.path.realpath(found)) if found else None
    pg_lib = os.environ.get("PG_LIB")
    return pg_bin, pg_lib


def _run_sqlite_cli(sql: str, timeout: int = 30) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    env["ASQL_DIALECT"] = "sqlite"
    return subprocess.run(
        [str(BIN_PATH), "--memory", "-c", sql],
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestWindowS68PgParity(unittest.TestCase):
    tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_proc: subprocess.Popen[bytes] | None = None
    art_client: pg_oracle.PgWireClient | None = None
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
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s68_win_", dir="/fast/tmp")
        db_path = os.path.join(cls.tmpdir.name, "art.db")
        cls.art_proc, art_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, db_path
        )
        cls.art_client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            art_port,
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
        if cls.art_client is not None:
            cls.art_client.close()
        if cls.pg_client is not None:
            cls.pg_client.close()
        if cls.art_proc is not None:
            cls.art_proc.terminate()
            try:
                cls.art_proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls.art_proc.kill()
                cls.art_proc.wait(timeout=5)
            if cls.art_proc.stdout is not None:
                cls.art_proc.stdout.close()
            if cls.art_proc.stderr is not None:
                cls.art_proc.stderr.close()
        if cls.pg_dir and cls.pg_bin and cls.pg_env:
            subprocess.run(
                [os.path.join(cls.pg_bin, "pg_ctl"), "-D", cls.pg_dir, "stop", "-m", "fast"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()

    def _both(self, sql: str) -> tuple[dict, dict]:
        assert self.pg_client is not None and self.art_client is not None
        pg = self.pg_client.simple_query(sql)
        art = self.art_client.simple_query(sql)
        return pg, art

    def _assert_match(self, sql: str, multiset: bool = False) -> None:
        pg, art = self._both(sql)
        self.assertIsNone(pg["sqlstate"], f"PG failed on {sql}: {pg}")
        self.assertIsNone(art["sqlstate"], f"ART failed on {sql}: {art}")
        pg_rows = sorted(pg["rows"], key=lambda r: ["" if c is None else c for c in r]) if multiset else pg["rows"]
        art_rows = sorted(art["rows"], key=lambda r: ["" if c is None else c for c in r]) if multiset else art["rows"]
        self.assertEqual(art_rows, pg_rows, f"Mismatch for SQL: {sql}")

    def _assert_approx_match(self, sql: str, places: int = 10) -> None:
        pg, art = self._both(sql)
        self.assertIsNone(pg["sqlstate"], f"PG failed on {sql}: {pg}")
        self.assertIsNone(art["sqlstate"], f"ART failed on {sql}: {art}")
        self.assertEqual(len(art["rows"]), len(pg["rows"]), f"Row count mismatch for {sql}")
        for r_art, r_pg in zip(art["rows"], pg["rows"]):
            self.assertEqual(len(r_art), len(r_pg))
            for va, vp in zip(r_art, r_pg):
                if vp is None or va is None:
                    self.assertEqual(va, vp)
                else:
                    try:
                        fa, fp = float(va), float(vp)
                        if math.isnan(fp) or math.isinf(fp):
                            self.assertEqual(va, vp, f"SQL: {sql}")
                        else:
                            self.assertAlmostEqual(fa, fp, places=places, msg=f"SQL: {sql}")
                    except ValueError:
                        self.assertEqual(va, vp, f"SQL: {sql}")

    def _assert_sqlstate(self, sql: str, expected_state: str) -> None:
        pg, art = self._both(sql)
        self.assertEqual(pg["sqlstate"], expected_state, f"Unexpected PG state on {sql}: {pg}")
        self.assertEqual(art["sqlstate"], expected_state, f"ART state mismatch on {sql}: {art}")

    def test_pg_default_nulls_ordering_and_topk(self) -> None:
        setup = (
            "DROP TABLE IF EXISTS s68_nulls;"
            "CREATE TABLE s68_nulls (id int, grp int, k int);"
            "INSERT INTO s68_nulls VALUES "
            "(1, 1, 20), (2, 1, NULL), (3, 1, 10), (4, 1, 10), "
            "(5, 2, NULL), (6, 2, 5);"
        )
        for s in setup.strip(";").split(";"):
            self._both(s)

        self._assert_approx_match(
            "SELECT id, "
            "ROW_NUMBER() OVER (PARTITION BY grp ORDER BY k) AS rn_asc, "
            "ROW_NUMBER() OVER (PARTITION BY grp ORDER BY k DESC) AS rn_desc, "
            "RANK() OVER (PARTITION BY grp ORDER BY k) AS rk_asc, "
            "DENSE_RANK() OVER (PARTITION BY grp ORDER BY k DESC) AS drk_desc, "
            "PERCENT_RANK() OVER (PARTITION BY grp ORDER BY k) AS pr_asc, "
            "CUME_DIST() OVER (PARTITION BY grp ORDER BY k) AS cd_asc "
            "FROM s68_nulls ORDER BY id"
        )
        # Top-K pushdown respects PG default NULLS ordering (ASC -> NULLS LAST, DESC -> NULLS FIRST)
        self._assert_match(
            "SELECT id, rn FROM ("
            "  SELECT id, ROW_NUMBER() OVER (PARTITION BY grp ORDER BY k ASC, id ASC) AS rn "
            "  FROM s68_nulls"
            ") sub WHERE rn <= 2 ORDER BY id"
        )
        self._assert_match(
            "SELECT id, rn FROM ("
            "  SELECT id, ROW_NUMBER() OVER (PARTITION BY grp ORDER BY k DESC, id ASC) AS rn "
            "  FROM s68_nulls"
            ") sub WHERE rn <= 2 ORDER BY id"
        )

    def test_ntile_nth_value_lag_lead_edge_cases(self) -> None:
        self._assert_match(
            "SELECT i, ntile(NULL) OVER (ORDER BY i), nth_value(i, NULL) OVER (ORDER BY i) "
            "FROM (VALUES (1), (2), (3)) t(i) ORDER BY i"
        )
        self._assert_match(
            "SELECT i, "
            "lag(i, -1, 99) OVER (ORDER BY i), "
            "lead(i, -1, 88) OVER (ORDER BY i), "
            "lag(i, 0, 77) OVER (ORDER BY i), "
            "lag(i, NULL, 66) OVER (ORDER BY i), "
            "lead(i, NULL, 55) OVER (ORDER BY i) "
            "FROM (VALUES (1), (2), (3)) t(i) ORDER BY i"
        )
        self._assert_sqlstate("SELECT ntile(0) OVER (ORDER BY x) FROM (VALUES (1)) t(x)", "22014")
        self._assert_sqlstate("SELECT nth_value(x, 0) OVER (ORDER BY x) FROM (VALUES (1)) t(x)", "22016")

    def test_range_inf_and_special_floats(self) -> None:
        setup = (
            "DROP TABLE IF EXISTS s68_num;"
            "CREATE TABLE s68_num (id int, v float8);"
            "INSERT INTO s68_num VALUES "
            "(0, '-infinity'), (1, -3), (2, -1), (3, 0), (4, 1.5), (5, 100), (6, 'infinity'), (7, 'NaN');"
        )
        for s in setup.strip(";").split(";"):
            self._both(s)

        for frame in (
            "'inf' preceding and 'inf' following",
            "'inf' preceding and 'inf' preceding",
            "'inf' following and 'inf' following",
            "2 preceding and 2 following",
        ):
            self._assert_match(
                f"SELECT id, first_value(id) OVER w, last_value(id) OVER w "
                f"FROM s68_num WINDOW w AS (ORDER BY v RANGE BETWEEN {frame}) ORDER BY id"
            )
            self._assert_match(
                f"SELECT id, first_value(id) OVER w, last_value(id) OVER w "
                f"FROM s68_num WINDOW w AS (ORDER BY v DESC RANGE BETWEEN {frame}) ORDER BY id"
            )

        # NaN recovery in bounded frames + running SUM/MIN/MAX with special floats
        self._assert_approx_match(
            "SELECT a, SUM(b) OVER (ORDER BY a ROWS BETWEEN 1 PRECEDING AND CURRENT ROW) "
            "FROM (VALUES (1, 1.0::float8), (2, 2.0::float8), (3, 'NaN'::float8), (4, 3.0::float8), (5, 4.0::float8)) t(a, b) "
            "ORDER BY a"
        )
        self._assert_approx_match(
            "SELECT a, "
            "SUM(b) OVER (ORDER BY a), "
            "MIN(b) OVER (ORDER BY a), "
            "MAX(b) OVER (ORDER BY a) "
            "FROM (VALUES (1, 1::float8), (2, '-infinity'::float8), (3, 'infinity'::float8), (4, 'NaN'::float8)) t(a, b) "
            "ORDER BY a"
        )

    def test_extra_and_boolean_window_aggregates(self) -> None:
        self._assert_match(
            "SELECT i, bool_and(b) OVER w, every(b) OVER w, bool_or(b) OVER w "
            "FROM (VALUES (1, true), (2, true), (3, false), (4, false), (5, true)) t(i, b) "
            "WINDOW w AS (ORDER BY i ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING) ORDER BY i"
        )
        self._assert_approx_match(
            "SELECT i, "
            "var_pop(v) OVER w, var_samp(v) OVER w, variance(v) OVER w, "
            "stddev_pop(v) OVER w, stddev_samp(v) OVER w, stddev(v) OVER w "
            "FROM (VALUES (1, 600), (2, 470), (3, 170), (4, 430), (5, 300)) t(i, v) "
            "WINDOW w AS (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) ORDER BY i"
        )
        self._assert_match(
            "SELECT i, "
            "string_agg(s, ',') OVER (ORDER BY i ROWS BETWEEN 1 PRECEDING AND 1 FOLLOWING EXCLUDE CURRENT ROW), "
            "bit_and(m) OVER (ORDER BY i ROWS BETWEEN 1 PRECEDING AND CURRENT ROW), "
            "bit_or(m) OVER (ORDER BY i ROWS BETWEEN 1 PRECEDING AND CURRENT ROW), "
            "bit_xor(m) OVER (ORDER BY i ROWS BETWEEN 1 PRECEDING AND CURRENT ROW), "
            "any_value(s) OVER (ORDER BY i ROWS BETWEEN 1 FOLLOWING AND 2 FOLLOWING) "
            "FROM (VALUES (1, 'a', 7), (2, 'b', 3), (3, 'c', 5), (4, NULL, 1)) t(i, s, m) "
            "ORDER BY i"
        )

    def test_window_sqlstates(self) -> None:
        cases = [
            ("SELECT sum(x) OVER (RANGE BETWEEN UNBOUNDED FOLLOWING AND CURRENT ROW) FROM (VALUES (1)) t(x)", "42P20"),
            ("SELECT sum(x) OVER (RANGE BETWEEN CURRENT ROW AND UNBOUNDED PRECEDING) FROM (VALUES (1)) t(x)", "42P20"),
            ("SELECT sum(x) OVER (ROWS BETWEEN 1 FOLLOWING AND CURRENT ROW) FROM (VALUES (1)) t(x)", "42P20"),
            ("SELECT sum(x) OVER (ROWS BETWEEN CURRENT ROW AND 1 PRECEDING) FROM (VALUES (1)) t(x)", "42P20"),
            ("SELECT sum(x) OVER (ROWS BETWEEN 1 FOLLOWING AND 1 PRECEDING) FROM (VALUES (1)) t(x)", "42P20"),
            ("SELECT sum(x) OVER (RANGE BETWEEN 1 PRECEDING AND 1 FOLLOWING) FROM (VALUES (1)) t(x)", "42P20"),
            ("SELECT sum(x) OVER (GROUPS BETWEEN 1 PRECEDING AND 1 FOLLOWING) FROM (VALUES (1)) t(x)", "42P20"),
            ("SELECT count(DISTINCT x) OVER () FROM (VALUES (1)) t(x)", "0A000"),
            ("SELECT sum(x) OVER (ROWS -1 PRECEDING) FROM (VALUES (1)) t(x)", "22013"),
            ("SELECT sum(x) OVER (ORDER BY x RANGE BETWEEN 'NaN' PRECEDING AND 1 FOLLOWING) FROM (VALUES (1.0::float8)) t(x)", "22013"),
            ("SELECT sum(x) OVER (ORDER BY x RANGE BETWEEN -1 PRECEDING AND 1 FOLLOWING) FROM (VALUES (1)) t(x)", "22013"),
        ]
        for sql, code in cases:
            self._assert_sqlstate(sql, code)

    def test_customer_ltv_ranking_seeded_parity_vs_pg(self) -> None:
        for stmt in be._load_schema_statements():
            self._both(stmt)
        seed_stmts, _, _ = be.generate_seed_data(2)
        for stmt in seed_stmts:
            self._both(stmt)
        self._assert_approx_match(be.SQL_CUSTOMER_LTV_RANKING, places=10)


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestWindowS68SqliteSanity(unittest.TestCase):
    def test_sqlite_nulls_and_errors_preserved(self) -> None:
        sql = (
            "CREATE TABLE t(id int, k int, v int);"
            "INSERT INTO t VALUES (1, 10, 5), (2, NULL, 7), (3, 20, 9);"
            "SELECT id, ROW_NUMBER() OVER (ORDER BY k), ROW_NUMBER() OVER (ORDER BY k DESC) "
            "FROM t ORDER BY id;"
        )
        r_art = _run_sqlite_cli(sql)
        self.assertEqual(r_art.returncode, 0, r_art.stderr)
        con = sqlite3.connect(":memory:")
        con.execute("CREATE TABLE t(id int, k int, v int)")
        con.executemany("INSERT INTO t VALUES (?, ?, ?)", [(1, 10, 5), (2, None, 7), (3, 20, 9)])
        sq_rows = con.execute(
            "SELECT id, ROW_NUMBER() OVER (ORDER BY k), ROW_NUMBER() OVER (ORDER BY k DESC) FROM t ORDER BY id"
        ).fetchall()
        art_rows = [tuple(int(x) for x in ln.split("\t")) for ln in r_art.stdout.strip().splitlines()]
        self.assertEqual(art_rows, sq_rows)

        for err_sql in (
            "SELECT ntile(NULL) OVER () FROM (VALUES (1))",
            "SELECT lag(column1, -1) OVER () FROM (VALUES (1))",
            "SELECT sum(column1) OVER (ROWS BETWEEN 1 FOLLOWING AND CURRENT ROW) FROM (VALUES (1))",
        ):
            r = _run_sqlite_cli(err_sql)
            self.assertNotEqual(r.returncode, 0, f"Expected SQLite error for {err_sql}")


if __name__ == "__main__":
    unittest.main()
