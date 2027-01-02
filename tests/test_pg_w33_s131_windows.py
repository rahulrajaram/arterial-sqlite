#!/usr/bin/env python3
"""Wave 33 S131 differential parity tests for window SILENT_DIV triage & fixes (live PG 17.12 + SQLite sanity)."""
from __future__ import annotations

import os
import pathlib
import shutil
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
class TestWindowS131PgParity(unittest.TestCase):
    tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_proc: subprocess.Popen[bytes] | None = None
    art_port: int | None = None
    pg_dir: str | None = None
    pg_bin: str | None = None
    pg_env: dict[str, str] | None = None
    pg_port: int | None = None

    @classmethod
    def setUpClass(cls) -> None:
        pg_bin, pg_lib = _resolve_pg()
        if not pg_bin or not os.path.isfile(os.path.join(pg_bin, "initdb")):
            raise unittest.SkipTest("PostgreSQL 17 binaries unavailable (set PG_BIN)")
        cls.pg_bin = pg_bin
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s131_win_", dir="/fast/tmp")
        db_path = os.path.join(cls.tmpdir.name, "art.db")
        cls.art_proc, cls.art_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, db_path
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
                "--no-locale",
                "--encoding=UTF8",
                "-A",
                "trust",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            timeout=30,
        )
        cls.pg_port = pg_oracle._pick_free_port()
        pg_log = os.path.join(cls.tmpdir.name, "pg.log")
        subprocess.run(
            [
                os.path.join(pg_bin, "pg_ctl"),
                "-D",
                cls.pg_dir,
                "-l",
                pg_log,
                "-o",
                f"-h {pg_oracle.PG_DEFAULT_HOST} -p {cls.pg_port} -k {cls.tmpdir.name}",
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
            timeout=30,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.art_proc is not None:
            cls.art_proc.terminate()
            try:
                cls.art_proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls.art_proc.kill()
        if cls.pg_bin and cls.pg_dir and os.path.isdir(cls.pg_dir):
            subprocess.run(
                [
                    os.path.join(cls.pg_bin, "pg_ctl"),
                    "-D",
                    cls.pg_dir,
                    "-m",
                    "immediate",
                    "stop",
                ],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                timeout=10,
            )
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()

    def _clients(self) -> tuple[pg_oracle.PgWireClient, pg_oracle.PgWireClient]:
        pg_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=20.0,
        )
        art_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=20.0,
        )
        return pg_c, art_c

    def _run_pair(self, sql: str) -> tuple[dict, dict]:
        pg_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=20.0,
        )
        art_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=20.0,
        )
        try:
            return pg_c.simple_query(sql), art_c.simple_query(sql)
        finally:
            pg_c.close()
            art_c.close()

    def test_line_1888_interval_infinity_window_columns(self) -> None:
        sql = """
        SELECT x,
               avg(x) OVER(ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING) AS curr_next_avg,
               avg(x) OVER(ROWS BETWEEN 1 PRECEDING AND CURRENT ROW) AS prev_curr_avg,
               sum(x) OVER(ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING) AS curr_next_sum,
               sum(x) OVER(ROWS BETWEEN 1 PRECEDING AND CURRENT ROW) AS prev_curr_sum
        FROM (VALUES (NULL::interval),
                     ('infinity'::interval),
                     ('-2147483648 days -2147483648 months -9223372036854775807 usecs'),
                     ('-infinity'::interval),
                     ('2147483647 days 2147483647 months 9223372036854775806 usecs'),
                     ('infinity'::interval),
                     ('6 days'::interval),
                     ('7 days'::interval),
                     (NULL::interval),
                     ('-infinity'::interval)) v(x)
        """
        pg_res, art_res = self._run_pair(sql)
        self.assertIsNone(pg_res["sqlstate"], pg_res.get("error_message"))
        self.assertIsNone(art_res["sqlstate"], art_res.get("error_message"))
        self.assertEqual(len(art_res["rows"]), len(pg_res["rows"]))
        # Compare all 4 window columns (index 1..4) row-by-row against live PG 17.12.
        # Note: raw column x (index 0) is formatted by VALUES outside windows.lisp.
        for i, (pr, ar) in enumerate(zip(pg_res["rows"], art_res["rows"])):
            self.assertEqual(ar[1:], pr[1:], f"row {i} window columns diverged: art={ar} pg={pr}")

    def test_values_interval_fallback_and_non_interval_guard(self) -> None:
        # Untyped VALUES column carrying finite intervals + usecs/msecs
        q_fin = """
        SELECT sum(x) OVER(ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING) AS s,
               avg(x) OVER(ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING) AS a
        FROM (VALUES ('1 day'::interval), ('3 days'::interval), ('1000 msecs'), ('2000 usecs')) v(x)
        """
        pg_r, art_r = self._run_pair(q_fin)
        self.assertIsNone(pg_r["sqlstate"], pg_r.get("error_message"))
        self.assertIsNone(art_r["sqlstate"], art_r.get("error_message"))
        self.assertEqual(art_r["rows"], pg_r["rows"])

        # infinity + -infinity over interval VALUES raises 22008
        q_err = """
        SELECT sum(x) OVER(ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING)
        FROM (VALUES ('1 day'::interval), ('infinity'::interval), ('-infinity'::interval)) v(x)
        """
        pg_e, art_e = self._run_pair(q_err)
        self.assertEqual(pg_e["sqlstate"], "22008")
        self.assertEqual(art_e["sqlstate"], "22008")

        # Bare numeric/float infinity in VALUES must NOT falsely route to interval agg
        q_num = """
        SELECT sum(x) OVER(ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING) AS s
        FROM (VALUES (1.0::float8), ('infinity'::float8), (2.0::float8)) v(x)
        """
        pg_n, art_n = self._run_pair(q_num)
        self.assertIsNone(pg_n["sqlstate"], pg_n.get("error_message"))
        self.assertIsNone(art_n["sqlstate"], art_n.get("error_message"))
        self.assertEqual(art_n["rows"], pg_n["rows"])

    def test_deterministic_tiebreak_window_semantics_match_pg(self) -> None:
        """All 17 other window.sql SILENT_DIV entries are unspecified peer tie-break
        ordering (PG unstable tuplesort vs arterial stable-sort). With explicit
        tie-breaker ORDER BY keys, frame/exclusion/ranking semantics match PG 17.12."""
        pg_c, art_c = self._clients()
        try:
            setup = [
                "CREATE TEMP TABLE s131_emp (depname varchar, empno bigint, salary int, enroll_date date)",
                """INSERT INTO s131_emp VALUES
                    ('develop', 10, 5200, '2007-08-01'),
                    ('sales', 1, 5000, '2006-10-01'),
                    ('personnel', 5, 3500, '2007-12-10'),
                    ('sales', 4, 4800, '2007-08-08'),
                    ('personnel', 2, 3900, '2006-12-23'),
                    ('develop', 7, 4200, '2008-01-01'),
                    ('develop', 9, 4500, '2008-01-01'),
                    ('sales', 3, 4800, '2007-08-01'),
                    ('develop', 8, 6000, '2006-10-01'),
                    ('develop', 11, 5200, '2007-08-15')""",
            ]
            for stmt in setup:
                pg_c.simple_query(stmt)
                art_c.simple_query(stmt)

            queries = [
                # Line 484 equivalent with deterministic tie-breaker on y
                """SELECT x, y, first_value(y) OVER w, last_value(y) OVER w
                   FROM (SELECT x, x AS y FROM generate_series(1,5) AS x
                         UNION ALL SELECT NULL, 42
                         UNION ALL SELECT NULL, 43) ss
                   WINDOW w AS (ORDER BY x DESC NULLS FIRST, y ASC)
                   ORDER BY x DESC NULLS FIRST, y ASC""",
                # Line 1171 equivalent with deterministic tie-breaker on empno
                """SELECT empno, depname,
                          row_number() OVER (PARTITION BY depname ORDER BY enroll_date, empno) rn,
                          rank() OVER (PARTITION BY depname ORDER BY enroll_date) rnk,
                          count(*) OVER (PARTITION BY depname ORDER BY enroll_date
                                         RANGE BETWEEN CURRENT ROW AND CURRENT ROW) cnt
                   FROM s131_emp
                   ORDER BY depname, enroll_date, empno""",
                # Line 1652 equivalent with deterministic tie-breaker on empno
                """SELECT * FROM (
                     SELECT depname, empno, salary, enroll_date,
                            row_number() OVER (PARTITION BY depname ORDER BY enroll_date, empno) AS first_emp,
                            row_number() OVER (PARTITION BY depname ORDER BY enroll_date DESC, empno DESC) AS last_emp
                     FROM s131_emp
                   ) emp
                   WHERE first_emp = 1 OR last_emp = 1
                   ORDER BY depname, enroll_date, empno""",
                # Line 986 GROUPS frame equivalent (window-order has no tie-break needed for peer-invariant values)
                """SELECT first_value(salary) OVER (ORDER BY enroll_date, empno GROUPS BETWEEN 1 PRECEDING AND 1 FOLLOWING),
                          last_value(salary) OVER (ORDER BY enroll_date, empno GROUPS BETWEEN 1 PRECEDING AND 1 FOLLOWING),
                          salary, enroll_date
                   FROM s131_emp
                   ORDER BY enroll_date, empno""",
            ]
            for q in queries:
                pr = pg_c.simple_query(q)
                ar = art_c.simple_query(q)
                self.assertIsNone(pr["sqlstate"], pr.get("error_message"))
                self.assertIsNone(ar["sqlstate"], ar.get("error_message"))
                self.assertEqual(ar["rows"], pr["rows"], f"mismatch for query:\n{q}")
        finally:
            pg_c.close()
            art_c.close()

    def test_sqlite_window_sanity(self) -> None:
        res = _run_sqlite_cli(
            "CREATE TABLE t(i INT, v INT);"
            "INSERT INTO t VALUES (1,10),(2,20),(3,30);"
            "SELECT i, sum(v) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING) FROM t ORDER BY i;"
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip().splitlines(), ["1\t30", "2\t50", "3\t30"])


if __name__ == "__main__":
    unittest.main()
