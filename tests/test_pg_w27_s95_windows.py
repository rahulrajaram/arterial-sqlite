#!/usr/bin/env python3
"""Differential parity tests for Wave 27 S95: temporal RANGE frames, interval window aggs, and PR #29 notes."""
from __future__ import annotations

from contextlib import contextmanager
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
DEFAULT_PG_BIN = os.environ.get("PG_BIN") or (
    os.path.dirname(os.path.realpath(shutil.which("initdb")))
    if shutil.which("initdb")
    else "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin"
)
DEFAULT_PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _stop_server(proc: subprocess.Popen[bytes]) -> None:
    if proc.poll() is None:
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


def _run_lisp(code: str, dialect: str = "pg") -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_DIALECT"] = dialect
    program = (
        f'(load "{REPO_ROOT / "load.lisp"}") '
        '(let ((asql.util:*sql-dialect* '
        '(or (asql.util:parse-dialect-name (asql.util:get-env "ASQL_DIALECT")) :sqlite))) '
        f"{code})"
    )
    return subprocess.run(
        [DEFAULT_ARTERIAL, "eval", "-p", program],
        env=env,
        text=True,
        capture_output=True,
        timeout=30,
    )


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL)
    and pathlib.Path(DEFAULT_ARTERIAL).is_file()
    and os.path.isdir(DEFAULT_PG_BIN),
    "arterial binary or PostgreSQL 17 binaries unavailable",
)
class TestPgW27S95Windows(unittest.TestCase):
    pg_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    pg_env: dict[str, str] = {}
    pg_port: int = 0
    art_pg_proc: subprocess.Popen[bytes] | None = None
    art_pg_port: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s95_pg_", dir="/fast/tmp")
        pgdata = os.path.join(cls.pg_tmpdir.name, "pgdata")
        cls.pg_env = os.environ.copy()
        cls.pg_env["LC_ALL"] = "C"
        if os.path.isdir(DEFAULT_PG_LIB):
            existing = cls.pg_env.get("LD_LIBRARY_PATH", "")
            cls.pg_env["LD_LIBRARY_PATH"] = f"{DEFAULT_PG_LIB}:{existing}" if existing else DEFAULT_PG_LIB
        cls.pg_port = pg_oracle._pick_free_port()
        subprocess.run(
            [
                os.path.join(DEFAULT_PG_BIN, "initdb"),
                "-D",
                pgdata,
                "-U",
                pg_oracle.PG_DEFAULT_USER,
                "-A",
                "trust",
                "--encoding=UTF8",
                "--locale=C",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        subprocess.run(
            [
                os.path.join(DEFAULT_PG_BIN, "pg_ctl"),
                "-D",
                pgdata,
                "-o",
                f"-p {cls.pg_port} -k {cls.pg_tmpdir.name} -h {pg_oracle.PG_DEFAULT_HOST}",
                "-l",
                os.path.join(cls.pg_tmpdir.name, "pg.log"),
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s95_art_", dir="/fast/tmp")
        cls.art_pg_proc, cls.art_pg_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.art_tmpdir.name, "pg.db")
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.art_pg_proc is not None:
            _stop_server(cls.art_pg_proc)
        if cls.art_tmpdir is not None:
            cls.art_tmpdir.cleanup()
        if cls.pg_tmpdir is not None:
            pgdata = os.path.join(cls.pg_tmpdir.name, "pgdata")
            if os.path.isdir(pgdata):
                subprocess.run(
                    [os.path.join(DEFAULT_PG_BIN, "pg_ctl"), "-D", pgdata, "stop", "-m", "fast"],
                    env=cls.pg_env,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                )
            cls.pg_tmpdir.cleanup()

    @contextmanager
    def _pair(self):
        pc = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        ac = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield pc, ac
        finally:
            pc.close()
            ac.close()

    def _assert_rows_equal(self, pg_c, art_c, sql: str) -> None:
        pr = pg_c.simple_query(sql)
        ar = art_c.simple_query(sql)
        self.assertIsNone(pr["sqlstate"], f"PG error on {sql!r}: {pr}")
        self.assertIsNone(ar["sqlstate"], f"ART error on {sql!r}: {ar}")
        self.assertEqual(ar["rows"], pr["rows"], f"row mismatch for {sql!r}")

    def _assert_both_sqlstate(self, pg_c, art_c, sql: str, expected_code: str) -> None:
        pr = pg_c.simple_query(sql)
        ar = art_c.simple_query(sql)
        self.assertEqual(pr["sqlstate"], expected_code, f"PG sqlstate on {sql!r}: {pr}")
        self.assertEqual(ar["sqlstate"], expected_code, f"ART sqlstate on {sql!r}: {ar}")

    def test_temporal_range_frames_datetimes(self) -> None:
        with self._pair() as (pg_c, art_c):
            for s in [
                """CREATE TEMP TABLE datetimes(
                    id int,
                    f_time time,
                    f_timetz timetz,
                    f_interval interval,
                    f_timestamptz timestamptz,
                    f_timestamp timestamp
                )""",
                """INSERT INTO datetimes VALUES
                (0, '10:00', '10:00 BST', '-infinity', '-infinity', '-infinity'),
                (1, '11:00', '11:00 BST', '1 year', '2000-10-19 10:23:54+01', '2000-10-19 10:23:54'),
                (2, '12:00', '12:00 BST', '2 years', '2001-10-19 10:23:54+01', '2001-10-19 10:23:54'),
                (3, '13:00', '13:00 BST', '3 years', '2001-10-19 10:23:54+01', '2001-10-19 10:23:54'),
                (4, '14:00', '14:00 BST', '4 years', '2002-10-19 10:23:54+01', '2002-10-19 10:23:54'),
                (5, '15:00', '15:00 BST', '5 years', '2003-10-19 10:23:54+01', '2003-10-19 10:23:54'),
                (6, '15:00', '15:00 BST', '5 years', '2004-10-19 10:23:54+01', '2004-10-19 10:23:54'),
                (7, '17:00', '17:00 BST', '7 years', '2005-10-19 10:23:54+01', '2005-10-19 10:23:54'),
                (8, '18:00', '18:00 BST', '8 years', '2006-10-19 10:23:54+01', '2006-10-19 10:23:54'),
                (9, '19:00', '19:00 BST', '9 years', '2007-10-19 10:23:54+01', '2007-10-19 10:23:54'),
                (10, '20:00', '20:00 BST', '10 years', '2008-10-19 10:23:54+01', '2008-10-19 10:23:54'),
                (11, '21:00', '21:00 BST', 'infinity', 'infinity', 'infinity')""",
            ]:
                pg_c.simple_query(s)
                art_c.simple_query(s)

            # Check window columns (avoiding raw f_time/f_timetz/f_timestamptz display format diffs)
            for col, off1, off2 in [
                ("f_time", "'70 min'::interval", "'2 hours'::interval"),
                ("f_timetz", "'70 min'::interval", "'2 hours'::interval"),
                ("f_interval", "'1 year'::interval", "'1 year'::interval"),
                ("f_timestamptz", "'1 year'::interval", "'1 year'::interval"),
                ("f_timestamp", "'1 year'::interval", "'1 year'::interval"),
            ]:
                for frame in [
                    f"range between {off1} preceding and {off2} following",
                    "range between 'infinity'::interval preceding and 'infinity'::interval following",
                    "range between 'infinity'::interval preceding and 'infinity'::interval preceding",
                    "range between 'infinity'::interval following and 'infinity'::interval following",
                ]:
                    sql = (
                        f"SELECT id, first_value(id) OVER w, last_value(id) OVER w "
                        f"FROM datetimes WINDOW w AS (ORDER BY {col} {frame}) ORDER BY id"
                    )
                    self._assert_rows_equal(pg_c, art_c, sql)

            # Exact full-row match for f_interval and f_timestamp
            for col in ("f_interval", "f_timestamp"):
                for frame in [
                    "range between '1 year'::interval preceding and '1 year'::interval following",
                    "range between 'infinity'::interval preceding and 'infinity'::interval following",
                    "range between 'infinity'::interval preceding and 'infinity'::interval preceding",
                    "range between 'infinity'::interval following and 'infinity'::interval following",
                ]:
                    sql = (
                        f"SELECT id, {col}, first_value(id) OVER w, last_value(id) OVER w "
                        f"FROM datetimes WINDOW w AS (ORDER BY {col} {frame}) ORDER BY id"
                    )
                    self._assert_rows_equal(pg_c, art_c, sql)

            # Interval magnitude ordering: '10 years' must sort after '9 years', not after '1 year'
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT id, f_interval, row_number() OVER (ORDER BY f_interval) "
                "FROM datetimes ORDER BY 3",
            )

            # Negative interval offsets must fail with SQLSTATE 22013
            for sql in [
                "SELECT id, first_value(id) OVER (ORDER BY f_time DESC RANGE BETWEEN '-70 min' PRECEDING AND '2 hours' FOLLOWING) FROM datetimes",
                "SELECT id, first_value(id) OVER (ORDER BY f_timetz DESC RANGE BETWEEN '70 min' PRECEDING AND '-2 hours' FOLLOWING) FROM datetimes",
                "SELECT id, first_value(id) OVER (ORDER BY f_interval RANGE BETWEEN '-infinity'::interval FOLLOWING AND 'infinity'::interval FOLLOWING) FROM datetimes",
                "SELECT id, first_value(id) OVER (ORDER BY f_timestamp DESC RANGE BETWEEN '-1 year' PRECEDING AND '1 year' FOLLOWING) FROM datetimes",
            ]:
                self._assert_both_sqlstate(pg_c, art_c, sql, "22013")

    def test_temporal_mixed_tz_and_date_and_no_wraparound(self) -> None:
        with self._pair() as (pg_c, art_c):
            for s in [
                "CREATE TEMP TABLE tz_times(id int, t timetz)",
                "INSERT INTO tz_times VALUES (1, '10:00+00'), (2, '11:30+01'), (3, '12:00+02'), (4, '00:30+02'), (5, '22:00+00')",
                "CREATE TEMP TABLE plain_times(id int, t time)",
                "INSERT INTO plain_times VALUES (1, '00:30'), (2, '23:30'), (3, '01:00')",
                "CREATE TEMP TABLE dates(id int, d date, v int)",
                "INSERT INTO dates VALUES (1, '2020-01-31', 10), (2, '2020-02-29', 20), (3, '2021-02-28', 30), (4, NULL, 40)",
                "CREATE TEMP TABLE tstz(id int, ts timestamptz)",
                "INSERT INTO tstz VALUES (1, '2020-01-01 10:00:00+00'), (2, '2020-01-01 11:00:00+01'), (3, '2020-01-01 12:30:00+01')",
            ]:
                pg_c.simple_query(s)
                art_c.simple_query(s)

            # timetz: UTC-normalized, unwrapped, tie-break by zone-west-of-UTC
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT id, rank() OVER (ORDER BY t), "
                "first_value(id) OVER w, last_value(id) OVER w "
                "FROM tz_times "
                "WINDOW w AS (ORDER BY t RANGE BETWEEN '30 min'::interval PRECEDING AND '30 min'::interval FOLLOWING) "
                "ORDER BY id",
            )
            # timetz 0-sec range distinguishes equal UTC times with different zones
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT id, first_value(id) OVER w, last_value(id) OVER w "
                "FROM tz_times "
                "WINDOW w AS (ORDER BY t RANGE BETWEEN '0 sec'::interval PRECEDING AND '0 sec'::interval FOLLOWING) "
                "ORDER BY id",
            )
            # time does not wrap around midnight
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT id, first_value(id) OVER w, last_value(id) OVER w "
                "FROM plain_times "
                "WINDOW w AS (ORDER BY t RANGE BETWEEN '1 hour'::interval PRECEDING AND '1 hour'::interval FOLLOWING) "
                "ORDER BY id",
            )
            # time ignores days/months component of interval offset
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT id, first_value(id) OVER w, last_value(id) OVER w "
                "FROM plain_times "
                "WINDOW w AS (ORDER BY t RANGE BETWEEN '1 day 1 hour'::interval PRECEDING AND '1 day 1 hour'::interval FOLLOWING) "
                "ORDER BY id",
            )
            # date month-end / leap-year clamping + NULL key isolation
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT id, sum(v) OVER (ORDER BY d RANGE BETWEEN '1 month'::interval PRECEDING AND '1 year'::interval FOLLOWING) "
                "FROM dates ORDER BY id",
            )
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT id, sum(v) OVER (ORDER BY d RANGE BETWEEN '12 hours'::interval PRECEDING AND '12 hours'::interval FOLLOWING) "
                "FROM dates ORDER BY id",
            )
            # timestamptz equal UTC instants are peers
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT id, rank() OVER (ORDER BY ts), "
                "first_value(id) OVER (ORDER BY ts RANGE BETWEEN '1 hour'::interval PRECEDING AND '1 hour'::interval FOLLOWING), "
                "last_value(id) OVER (ORDER BY ts RANGE BETWEEN '1 hour'::interval PRECEDING AND '1 hour'::interval FOLLOWING) "
                "FROM tstz ORDER BY id",
            )

    def test_interval_window_sum_avg_and_case_window(self) -> None:
        with self._pair() as (pg_c, art_c):
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT i, AVG(v::interval) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) "
                "FROM (VALUES(1,'1 sec'),(2,'2 sec'),(3,NULL),(4,NULL)) t(i,v) ORDER BY i",
            )
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT i, SUM(v::interval) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) "
                "FROM (VALUES(1,'1 sec'),(2,'2 sec'),(3,NULL),(4,NULL)) t(i,v) ORDER BY i",
            )
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT i, AVG(v::interval) OVER () "
                "FROM (VALUES(1,'1 mon'),(2,'2 mons')) t(i,v) ORDER BY i",
            )
            pg_c.simple_query("CREATE TEMP TABLE emps(empno int, depname text, salary int)")
            art_c.simple_query("CREATE TEMP TABLE emps(empno int, depname text, salary int)")
            pg_c.simple_query("INSERT INTO emps VALUES (1,'s',5000),(2,'s',4000),(3,'d',6000)")
            art_c.simple_query("INSERT INTO emps VALUES (1,'s',5000),(2,'s',4000),(3,'d',6000)")
            # window.sql:132: CASE wrapping window call inside subquery
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT empno, depadj, MAX(depadj) OVER () FROM ("
                "SELECT *, CASE WHEN AVG(salary) OVER (PARTITION BY depname) < salary THEN 200 END AS depadj "
                "FROM emps) s ORDER BY empno",
            )
            # interval infinity + -infinity raises 22008
            self._assert_both_sqlstate(
                pg_c,
                art_c,
                "SELECT SUM(v::interval) OVER () FROM (VALUES ('infinity'), ('-infinity')) t(v)",
                "22008",
            )

    def test_pr29_float_predicate_and_decimal_exponent(self) -> None:
        # PR #29: %window-expr-float-p must recognize floor/ceil/ceiling/sign/greatest/least
        res = _run_lisp(
            """
            (let* ((fcol (asql.sql::make-cast-expr :arg (asql.sql::make-lit-expr :value 1.5) :type "double precision"))
                   (ncol (asql.sql::make-cast-expr :arg (asql.sql::make-lit-expr :value 1.5) :type "numeric"))
                   (mk1 (lambda (fn arg) (asql.sql::make-func-expr :name fn :args (list arg))))
                   (mk2 (lambda (fn a b) (asql.sql::make-func-expr :name fn :args (list a b)))))
              (list
                (asql.exec::%window-expr-float-p (funcall mk1 "floor" fcol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk1 "floor" ncol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk1 "ceil" fcol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk1 "ceil" ncol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk1 "ceiling" fcol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk1 "ceiling" ncol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk1 "sign" fcol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk1 "sign" ncol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk2 "greatest" ncol fcol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk2 "greatest" ncol ncol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk2 "least" fcol ncol) nil nil)
                (asql.exec::%window-expr-float-p (funcall mk2 "least" ncol ncol) nil nil)))
            """
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(
            res.stdout.strip().splitlines()[-1],
            "(T NIL T NIL T NIL T NIL T NIL T NIL)",
        )

        # PR #29: %window-parse-decimal-string accepts "1.5e-200" (scale 201) up to scale 1000
        res2 = _run_lisp(
            """
            (flet ((chk (s)
                     (multiple-value-bind (m sc) (asql.exec::%window-parse-decimal-string s)
                       (list m sc))))
              (list (chk "1.5e-200")
                    (chk "1.5e-999")
                    (chk "1.5e-1000")
                    (chk "1e200")))
            """
        )
        self.assertEqual(res2.returncode, 0, res2.stderr)
        lines = res2.stdout.strip().splitlines()[-1]
        self.assertTrue(lines.startswith("((15 201) (15 1000) (NIL NIL) ("), lines)

        with self._pair() as (pg_c, art_c):
            # End-to-end PG 17.12 parity for var_pop/stddev_pop on 1.5e-200::numeric
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT var_pop(x) OVER () FROM (VALUES (1.5e-200::numeric), (2.5e-200::numeric)) t(x)",
            )
            self._assert_rows_equal(
                pg_c,
                art_c,
                "SELECT stddev_pop(x) OVER () FROM (VALUES (1.5e-200::numeric), (2.5e-200::numeric)) t(x)",
            )


if __name__ == "__main__":
    unittest.main()
