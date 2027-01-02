#!/usr/bin/env python3
"""Wave 27 (S94): pg_input_is_valid typmods/dates, NUMERIC/ROUND/TIMETZ/INTERVAL,
array_agg/json*_object_agg/json*_agg, and JOIN ... USING SELECT * column ordering."""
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


def _run_lisp_pg(lisp_body: str, workdir: str) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env.pop("ASQL_MODE", None)
    env.pop("ASQL_DIALECT", None)
    env["ASQL_ROOT"] = str(REPO_ROOT)
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", dir=workdir, delete=False) as tf:
        tf.write(f'(load "{REPO_ROOT / "load.lisp"}")\n')
        tf.write("(in-package #:asql.exec)\n")
        tf.write(f"(let ((*sql-dialect* :postgres))\n{lisp_body}\n)\n")
        probe_path = tf.name
    try:
        return subprocess.run(
            [ARTERIAL_BIN, "run", probe_path],
            cwd=str(REPO_ROOT),
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
    finally:
        try:
            os.unlink(probe_path)
        except OSError:
            pass


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW27S94Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w27_s94_", dir=base_tmp)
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

    def assert_pg_parity(self, sql: str, *, check_columns: bool = False) -> dict[str, object]:
        pg_res = self.pg_client.simple_query(sql)
        art_res = self.art_client.simple_query(sql)
        self.assertEqual(
            art_res["sqlstate"],
            pg_res["sqlstate"],
            f"SQLSTATE mismatch for {sql!r}: PG={pg_res} ART={art_res}",
        )
        if pg_res["sqlstate"] is None:
            if check_columns:
                self.assertEqual(
                    art_res["columns"],
                    pg_res["columns"],
                    f"Column mismatch for {sql!r}: PG={pg_res} ART={art_res}",
                )
            self.assertEqual(
                art_res["rows"],
                pg_res["rows"],
                f"Row mismatch for {sql!r}: PG={pg_res} ART={art_res}",
            )
        return art_res

    def test_pg_input_is_valid_typmods_and_dates(self) -> None:
        queries = [
            "SELECT pg_input_is_valid('12.345', 'numeric(5,2)')",
            "SELECT pg_input_is_valid('1234.5', 'numeric(5,2)')",
            "SELECT pg_input_is_valid('999.995', 'numeric(5,2)')",
            "SELECT pg_input_is_valid('999.994', 'numeric(5,2)')",
            "SELECT pg_input_is_valid('abc', 'varchar(2)')",
            "SELECT pg_input_is_valid('ab  ', 'varchar(2)')",
            "SELECT pg_input_is_valid('ab  ', 'char(3)')",
            "SELECT pg_input_is_valid('abcd', 'char(3)')",
            "SELECT pg_input_is_valid('2025-02-30', 'date')",
            "SELECT pg_input_is_valid('2025-02-29', 'date')",
            "SELECT pg_input_is_valid('2024-02-29', 'date')",
            "SELECT pg_input_is_valid('2025-02-30 12:00:00', 'timestamp(3)')",
            "SELECT pg_input_is_valid('2025-02-28 24:00:00', 'timestamp')",
            "SELECT pg_input_is_valid('2025-02-28 25:00:00', 'timestamp')",
            "SELECT pg_input_is_valid('12:34:56.789+02', 'time(3) with time zone')",
            "SELECT pg_input_is_valid('25:00:00+02', 'time(3) with time zone')",
            "SELECT pg_input_is_valid('{12:34:56+02}', 'time(3) with time zone[]')",
            "SELECT pg_input_is_valid('123', 'integer')",
            "SELECT pg_input_is_valid('123', 'integer(5)')",
            "SELECT pg_input_is_valid('2025-01-01', 'date(3)')",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_numeric_round_and_high_precision(self) -> None:
        queries = [
            "SELECT ROUND(2.5::NUMERIC, 0), ROUND(2.5::NUMERIC), ROUND(-2.5::NUMERIC, 0)",
            "SELECT ROUND(2.5::FLOAT8), ROUND(3.5::FLOAT8)",
            "SELECT ROUND(123.455::NUMERIC, 2), ROUND(-123.455::NUMERIC, 2)",
            "SELECT ROUND(125::NUMERIC, -1), ROUND(-125::NUMERIC, -1)",
            "SELECT ROUND(-0.1::NUMERIC, 0), ROUND(-0.1::FLOAT8)",
            "SELECT ROUND('999999999999999999999999999999.125'::NUMERIC, 2)",
            "SELECT CAST('999999999999999999999999999999.123456' AS NUMERIC)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

        # Verify typmod-bearing CAST(... AS NUMERIC(p, s)) in operators.lisp directly.
        res = _run_lisp_pg(
            """
            (let ((ec (make-ectx :frame (make-rowframe :groups nil))))
              (flet ((cnum (val ty)
                       (eval-expr (make-cast-expr :arg (make-lit-expr :value val) :type ty) ec)))
                (unless (string= (cnum 123.455d0 "NUMERIC(5,2)") "123.46")
                  (error "bad positive round: ~S" (cnum 123.455d0 "NUMERIC(5,2)")))
                (unless (string= (cnum -123.455d0 "NUMERIC(5,2)") "-123.46")
                  (error "bad negative round: ~S" (cnum -123.455d0 "NUMERIC(5,2)")))
                (unless (string= (cnum 15.25d0 "NUMERIC(8,3)") "15.250")
                  (error "bad scale 3 format: ~S" (cnum 15.25d0 "NUMERIC(8,3)")))
                (handler-case
                    (progn (cnum 999.995d0 "NUMERIC(5,2)")
                           (error "expected 22003 overflow"))
                  (sql-runtime-error (e)
                    (unless (string= (asql-error-code e) "22003")
                      (error "unexpected code ~A" (asql-error-code e)))))
                (format t "OK~%")))
            """,
            self.workdir,
        )
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertIn("OK", res.stdout)

    def test_timetz_cast_and_temporal_aggregates(self) -> None:
        for cli in (self.pg_client, self.art_client):
            self.assertIsNone(
                cli.simple_query(
                    "CREATE TEMP TABLE t_s94_metrics "
                    "(id INT PRIMARY KEY, iv INTERVAL, ttz TIME(3) WITH TIME ZONE, num NUMERIC(8,3))"
                )["sqlstate"]
            )
            self.assertIsNone(
                cli.simple_query(
                    "INSERT INTO t_s94_metrics VALUES "
                    "(1, '1 hour 30 mins', '08:00:00.125+00', 10.125), "
                    "(2, '45 mins', '09:15:00.375+02', 20.375)"
                )["sqlstate"]
            )
            self.assertIsNone(
                cli.simple_query("CREATE TEMP TABLE t_s94_tz_tie (ttz TIMETZ)")["sqlstate"]
            )
            self.assertIsNone(
                cli.simple_query(
                    "INSERT INTO t_s94_tz_tie VALUES ('08:00:00+00'), ('09:00:00+01')"
                )["sqlstate"]
            )
        for sql in (
            "SELECT SUM(iv), AVG(iv), MIN(iv), MAX(iv), MIN(ttz), MAX(ttz) FROM t_s94_metrics",
            "SELECT SUM(iv), AVG(iv), MAX(ttz) FROM t_s94_metrics WHERE id < 0",
            "SELECT MAX(ttz), MIN(ttz) FROM t_s94_tz_tie",
        ):
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

        # Verify typmod-bearing TIME(3) WITH TIME ZONE / TIMETZ(3) cast directly.
        res = _run_lisp_pg(
            """
            (let ((ec (make-ectx :frame (make-rowframe :groups nil))))
              (flet ((ctz (val ty)
                       (eval-expr (make-cast-expr :arg (make-lit-expr :value val) :type ty) ec)))
                (unless (string= (ctz "12:34:56.7895+02:00" "TIME(3) WITH TIME ZONE") "12:34:56.79+02")
                  (error "bad timetz(3) round: ~S" (ctz "12:34:56.7895+02:00" "TIME(3) WITH TIME ZONE")))
                (unless (string= (ctz "12:34:56.7885+02:00" "TIMETZ(3)") "12:34:56.789+02")
                  (error "bad timetz(3) half-up: ~S" (ctz "12:34:56.7885+02:00" "TIMETZ(3)")))
                (unless (string= (ctz "23:59:59.9999+02:00" "TIME(3) WITH TIME ZONE") "24:00:00+02")
                  (error "bad timetz(3) carry: ~S" (ctz "23:59:59.9999+02:00" "TIME(3) WITH TIME ZONE")))
                (format t "OK~%")))
            """,
            self.workdir,
        )
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertIn("OK", res.stdout)

    def test_array_json_and_object_aggs(self) -> None:
        queries = [
            "SELECT array_agg(x ORDER BY x DESC) FROM (VALUES (1), (NULL), (2)) t(x)",
            "SELECT array_agg(DISTINCT x ORDER BY x DESC NULLS LAST) FROM (VALUES (1), (NULL), (2), (1), (NULL)) t(x)",
            "SELECT array_agg(x) FROM (VALUES (1)) t(x) WHERE false",
            "SELECT array_agg('{}'::int[]) FROM (VALUES (1)) t(x)",
            "SELECT array_agg(NULL::int[]) FROM (VALUES (1)) t(x)",
            "SELECT jsonb_object_agg(k, v ORDER BY o), json_object_agg(k, v ORDER BY o), jsonb_agg(v ORDER BY o), json_agg(v ORDER BY o) "
            "FROM (VALUES (1, 'a', 1), (2, 'b', NULL), (3, 'a', 2)) t(o, k, v)",
            "SELECT jsonb_object_agg(k, v), json_object_agg(k, v), jsonb_agg(v), json_agg(v) "
            "FROM (VALUES ('a', 1)) t(k, v) WHERE false",
            "SELECT jsonb_object_agg(k, v) FROM (VALUES (NULL::text, 1)) t(k, v)",
            "SELECT json_object_agg(k, v) FROM (VALUES (NULL::text, 1)) t(k, v)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_join_using_select_star_order_and_sqlite_preserved(self) -> None:
        for cli in (self.pg_client, self.art_client):
            for ddl in (
                "CREATE TEMP TABLE j_t1 (a INT, b INT, c TEXT)",
                "CREATE TEMP TABLE j_t2 (a INT, b INT)",
                "CREATE TEMP TABLE j_t3 (d INT, b INT)",
                "CREATE TEMP TABLE j_a (x INT, y INT)",
                "CREATE TEMP TABLE j_b (y INT, z INT)",
                "CREATE TEMP TABLE j_c (y INT, w INT)",
                "INSERT INTO j_t1 VALUES (1, 2, 'a'), (3, 2, 'b')",
                "INSERT INTO j_t2 VALUES (10, 2)",
                "INSERT INTO j_t3 VALUES (4, 2)",
                "INSERT INTO j_a VALUES (1, 2)",
                "INSERT INTO j_b VALUES (2, 3)",
                "INSERT INTO j_c VALUES (2, 4)",
            ):
                self.assertIsNone(cli.simple_query(ddl)["sqlstate"])

        queries = [
            "SELECT * FROM j_t1 JOIN j_t2 USING (b) ORDER BY j_t1.a",
            "SELECT * FROM (j_t1 JOIN j_t2 USING (b)) CROSS JOIN j_t3 ORDER BY j_t1.a",
            "SELECT * FROM j_t3 CROSS JOIN (j_t1 JOIN j_t2 USING (b)) ORDER BY j_t1.a",
            "SELECT * FROM (j_a JOIN j_b USING (y)) JOIN j_c USING (y)",
            "SELECT j_t1.* FROM j_t1 JOIN j_t2 USING (b) ORDER BY j_t1.a",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql, check_columns=True)

        # SQLite mode: banker's ROUND and first-copy JOIN ... USING * order must remain intact.
        sq_res = _run_eval(
            str(REPO_ROOT),
            "CREATE TABLE t1(a INT, b INT, c TEXT);"
            "CREATE TABLE t2(a INT, b INT);"
            "INSERT INTO t1 VALUES (1, 2, 'a');"
            "INSERT INTO t2 VALUES (10, 2);"
            "SELECT ROUND(2.5), ROUND(3.5);"
            "SELECT * FROM t1 JOIN t2 USING (b);",
            "sqlite",
        )
        self.assertEqual(sq_res.returncode, 0, sq_res.stdout + sq_res.stderr)
        lines = sq_res.stdout.strip().splitlines()
        self.assertEqual(lines, ["2.0\t4.0", "1\t2\ta\t10"], sq_res.stdout)


if __name__ == "__main__":
    unittest.main()
