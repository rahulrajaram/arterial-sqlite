#!/usr/bin/env python3
"""Wave 28 S103 differential tests for pgwire typmods, temporal formatting, and SET LOCAL TIME ZONE."""
from __future__ import annotations

import os
import pathlib
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = (
    os.environ.get("ARTERIAL_BIN")
    or "/fast/tmp/arterial-c56/arterial"
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402
from test_pg_w27_s93_pgwire import _extended_exec, _read_until_ready, _resolve_pg  # noqa: E402


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN)",
)
class TestW28S103Pgwire(unittest.TestCase):
    tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_proc: subprocess.Popen[bytes] | None = None
    art: pg_oracle.PgWireClient | None = None
    pg_dir: str | None = None
    pg_bin: str | None = None
    pg_env: dict[str, str] | None = None
    pg: pg_oracle.PgWireClient | None = None

    @classmethod
    def setUpClass(cls) -> None:
        pg_bin, pg_lib = _resolve_pg()
        if not pg_bin or not os.path.isfile(os.path.join(pg_bin, "initdb")):
            raise unittest.SkipTest("PostgreSQL 17 binaries unavailable (set PG_BIN)")
        cls.pg_bin = pg_bin
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s103_", dir="/fast/tmp")

        cls.art_proc, art_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.tmpdir.name, "art.db")
        )
        cls.art = pg_oracle.PgWireClient(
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
        cls.pg = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        for client in (cls.art, cls.pg):
            if client is not None:
                client.close()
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

    def _both_simple(self, sql: str) -> tuple[dict[str, object], dict[str, object]]:
        assert self.pg is not None and self.art is not None
        pg_res = self.pg.simple_query(sql)
        art_res = self.art.simple_query(sql)
        self.assertEqual(
            art_res["sqlstate"], pg_res["sqlstate"], f"sqlstate mismatch on {sql}: pg={pg_res} art={art_res}"
        )
        self.assertEqual(
            art_res["tx_status"], pg_res["tx_status"], f"tx_status mismatch on {sql}: pg={pg_res} art={art_res}"
        )
        self.assertEqual(
            art_res["rows"], pg_res["rows"], f"rows mismatch on {sql}: pg={pg_res} art={art_res}"
        )
        return pg_res, art_res

    def _both_ext(self, sql: str) -> tuple[dict[str, object], dict[str, object]]:
        assert self.pg is not None and self.art is not None
        pg_res = _extended_exec(self.pg, sql)
        art_res = _extended_exec(self.art, sql)
        self.assertEqual(
            art_res["sqlstate"], pg_res["sqlstate"], f"ext sqlstate mismatch on {sql}: pg={pg_res} art={art_res}"
        )
        self.assertEqual(
            art_res["tx_status"], pg_res["tx_status"], f"ext tx_status mismatch on {sql}: pg={pg_res} art={art_res}"
        )
        self.assertEqual(
            art_res["rows"], pg_res["rows"], f"ext rows mismatch on {sql}: pg={pg_res} art={art_res}"
        )
        return pg_res, art_res

    def test_s8_typmod_numeric_and_timetz_parity(self) -> None:
        self._both_simple(
            "SELECT CAST('1 day 02:03:04.567' AS INTERVAL) AS iv, "
            "CAST('12:34:56.7895+02:00' AS TIME(3) WITH TIME ZONE) AS ttz"
        )
        self._both_ext(
            "SELECT CAST('12:34:56.7895+02:00' AS TIME(3) WITH TIME ZONE) AS ttz, "
            "'23:59:59.9999+02:00'::TIMETZ(3) AS carry_ttz"
        )
        self._both_simple(
            "SELECT CAST(123.455 AS NUMERIC(5,2)) AS r_up, "
            "CAST(-123.455 AS NUMERIC(5,2)) AS r_neg, "
            "ROUND(2.5::NUMERIC, 0) AS r_half, "
            "CAST('999999999999999999999999999999.123456' AS NUMERIC) AS big_num"
        )
        self._both_ext(
            "SELECT CAST(123.455 AS NUMERIC(5,2)) AS r_up, "
            "CAST(123.6 AS NUMERIC(5)) AS r_int, "
            "CAST(-123.455 AS NUMERIC(5,2)) AS r_neg"
        )
        # Numeric precision overflow must error cleanly before RowDescription
        self._both_simple("SELECT CAST(999.995 AS NUMERIC(5,2))")
        self._both_ext("SELECT CAST(999.995 AS NUMERIC(5,2))")

        for ddl in (
            "CREATE TEMP TABLE s103_metrics (id INT PRIMARY KEY, iv INTERVAL, ttz TIME(3) WITH TIME ZONE, num NUMERIC(8,3), flt FLOAT8)",
            "INSERT INTO s103_metrics VALUES "
            "(1, '1 hour 30 mins', '08:00:00.125+00', 10.125, 1.5), "
            "(2, '45 mins', '09:15:00.375+02', 20.375, 2.5)",
        ):
            self._both_simple(ddl)

        q = "SELECT SUM(iv) AS total_iv, MAX(ttz) AS max_ttz, AVG(num)::NUMERIC(8,3) AS avg_num, SUM(flt) AS sum_flt FROM s103_metrics"
        self._both_simple(q)
        self._both_ext(q)

    def test_ast_typmod_preserved_unit_checks(self) -> None:
        lisp_check = (
            '(progn (load "' + str(REPO_ROOT / "load.lisp") + '") '
            '(eval (read-from-string "'
            '(let* ((asql.util:*sql-dialect* :pg) '
            '       (db (asql.exec:open-db \\":memory:\\")) '
            '       (c1 (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value 123.455d0) :type \\"NUMERIC(5,2)\\")) '
            '       (c2 (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value 123.6d0) :type \\"NUMERIC(5)\\")) '
            '       (c3 (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value \\"12:34:56.7895+02:00\\") :type \\"TIME(3) WITH TIME ZONE\\")) '
            '       (cte (asql.sql:make-cte-def :name \\"c\\" :columns (list \\"x\\") '
            '              :query (asql.sql:make-stmt-select :columns (list (asql.sql:make-select-item :expr c1 :alias \\"x\\"))))) '
            '       (cte-env (asql.pgwire::pg-cte-col-scales (list cte) db)) '
            '       (srcs (list (list \\"c\\" \\"c\\" nil)))) '
            '  (assert (= 2 (asql.pgwire::pg-expr-numeric-scale c1 nil db nil))) '
            '  (assert (= 0 (asql.pgwire::pg-expr-numeric-scale c2 nil db nil))) '
            '  (assert (= 2 (asql.pgwire::pg-lookup-col-scale (asql.sql:make-col-expr :name \\"x\\") srcs db cte-env))) '
            '  (assert (equal (list :numeric-cast 5 2) (asql.pgwire::pg-expr-col-fmt c1 nil db nil nil))) '
            '  (assert (equal (list :numeric-cast 5 0) (asql.pgwire::pg-expr-col-fmt c2 nil db nil nil))) '
            '  (assert (equal (list :timetz 3) (asql.pgwire::pg-expr-col-fmt c3 nil db nil nil))) '
            '  (assert (= 1266 (asql.pgwire::pg-expr-oid-hint c3 nil db nil))) '
            '  (princ \\"AST_TYPMOD_OK\\") (terpri))")))'
        )
        proc = subprocess.run(
            [DEFAULT_ARTERIAL, "eval", "-p", lisp_check],
            cwd=str(REPO_ROOT),
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("AST_TYPMOD_OK", proc.stdout)

    def test_temporal_display_formatting_and_oids(self) -> None:
        for ddl in (
            "CREATE TEMP TABLE s103_dt (id INT, f_time TIME, f_timetz TIMETZ, f_timestamptz TIMESTAMPTZ)",
            "INSERT INTO s103_dt VALUES "
            "(0, '10:00', '10:00 BST', '-infinity'), "
            "(1, '10:00:00.500', '10:00:00.50+05:30', '2000-10-19 10:23:54+01'), "
            "(2, 'allballs', '11:00:00Z', 'infinity')",
        ):
            self._both_simple(ddl)

        self._both_simple("SELECT id, f_time, f_timetz, f_timestamptz FROM s103_dt ORDER BY id")
        self._both_simple("SELECT * FROM s103_dt ORDER BY id")
        pg_ext, art_ext = self._both_ext(
            "SELECT id, f_time, f_timetz, f_timestamptz, "
            "first_value(f_time) OVER (ORDER BY id), "
            "last_value(f_timetz) OVER (ORDER BY id ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING) "
            "FROM s103_dt ORDER BY id"
        )
        self.assertEqual(art_ext["col_oids"][1:], pg_ext["col_oids"][1:])
        self.assertEqual(art_ext["col_oids"][1:], [1083, 1266, 1184, 1083, 1266])

    def test_set_local_timezone_and_to_json_parity(self) -> None:
        for ddl in (
            "CREATE TEMP TABLE s103_tz (id INT PRIMARY KEY, ts TIMESTAMPTZ)",
            "INSERT INTO s103_tz VALUES (1, '2026-06-15 12:30:00+00'), (2, '2026-12-20 23:45:00+00')",
        ):
            self._both_simple(ddl)

        # SET LOCAL outside a transaction has no lasting effect
        self._both_simple("SET LOCAL TIME ZONE 'America/New_York'")
        self._both_simple("SELECT id, ts::text, to_json(ts), to_jsonb(ts) FROM s103_tz ORDER BY id")

        # Inside TX: SET LOCAL TIME ZONE -> EDT (-04) / EST (-05), savepoint rollback, and COMMIT revert
        self._both_simple("BEGIN")
        self._both_simple("SET LOCAL TIME ZONE 'America/New_York'")
        _, art_show = self._both_simple("SHOW timezone")
        self.assertEqual(art_show["rows"], [["America/New_York"]])
        self._both_simple("SELECT id, ts::text, to_json(ts), to_jsonb(ts) FROM s103_tz ORDER BY id")
        self._both_ext("SELECT id, ts, ts::text, to_json(ts), to_jsonb(ts) FROM s103_tz ORDER BY id")

        self._both_simple("SAVEPOINT sp_tz")
        self._both_simple("SET LOCAL TIME ZONE 'Asia/Tokyo'")
        self._both_simple("SELECT id, ts::text, to_json(ts) FROM s103_tz ORDER BY id")
        self._both_simple("ROLLBACK TO SAVEPOINT sp_tz")
        self._both_simple("SELECT id, ts::text, to_json(ts) FROM s103_tz ORDER BY id")

        self._both_simple("COMMIT")
        self._both_simple("SELECT id, ts::text, to_json(ts), to_jsonb(ts) FROM s103_tz ORDER BY id")

        # ROLLBACK reverts session-level SET TIME ZONE executed inside a transaction
        self._both_simple("BEGIN")
        self._both_simple("SET TIME ZONE 'America/New_York'")
        self._both_simple("SELECT id, ts::text FROM s103_tz ORDER BY id")
        self._both_simple("ROLLBACK")
        self._both_simple("SELECT id, ts::text FROM s103_tz ORDER BY id")

        # Invalid timezone raises 22023 and ParameterStatus ('S') fires on SET TIME ZONE
        self._both_simple("SET TIME ZONE 'NoSuch/Zone'")
        assert self.art is not None
        self.art._send_msg(b"Q", b"SET TIME ZONE 'America/New_York'\x00")
        seen_tz = []
        while True:
            tag, payload = self.art._recv_msg()
            if tag == b"S":
                k, v, _ = payload.split(b"\x00", 2)
                if k == b"TimeZone":
                    seen_tz.append(v.decode("utf-8"))
            elif tag == b"Z":
                self.art.tx_status = payload.decode("ascii")
                break
        self.assertEqual(seen_tz, ["America/New_York"])
        self.art.simple_query("SET TIME ZONE DEFAULT")
        self.assertEqual(self.art.simple_query("SHOW timezone")["rows"], [["UTC"]])


if __name__ == "__main__":
    unittest.main()
