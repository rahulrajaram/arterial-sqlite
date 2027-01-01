#!/usr/bin/env python3
"""Differential parity tests for Wave 24 S81: window precision, PR #27 notes, and parser unlocks."""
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


def _start_sqlite_server(db_path: str) -> tuple[subprocess.Popen[bytes], int]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_MODE"] = "server"
    env["ASQL_DIALECT"] = "sqlite"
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
    assert proc.stdout is not None
    try:
        while True:
            raw = proc.stdout.readline()
            if not raw:
                err = proc.stderr.read().decode("utf-8", "replace") if proc.stderr else ""
                raise RuntimeError(f"sqlite server exited early: {err}")
            text = raw.decode("utf-8", "replace").strip()
            if text.startswith("READY "):
                return proc, int(text.split()[1])
    except BaseException:
        _stop_server(proc)
        raise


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
class TestPgW24S81ParserWin(unittest.TestCase):
    pg_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    pg_env: dict[str, str] = {}
    pg_port: int = 0
    art_pg_proc: subprocess.Popen[bytes] | None = None
    art_pg_port: int = 0
    art_sq_proc: subprocess.Popen[bytes] | None = None
    art_sq_port: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s81_pg_", dir="/fast/tmp")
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

        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s81_art_", dir="/fast/tmp")
        cls.art_pg_proc, cls.art_pg_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.art_tmpdir.name, "pg.db")
        )
        cls.art_sq_proc, cls.art_sq_port = _start_sqlite_server(
            os.path.join(cls.art_tmpdir.name, "sq.db")
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.art_pg_proc is not None:
            _stop_server(cls.art_pg_proc)
        if cls.art_sq_proc is not None:
            _stop_server(cls.art_sq_proc)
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

    @contextmanager
    def _sq(self):
        sc = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_sq_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield sc
        finally:
            sc.close()

    def _assert_pg_exact(self, sql_list: list[str]) -> None:
        with self._pair() as (pc, ac):
            for sql in sql_list:
                pr = pc.simple_query(sql)
                ar = ac.simple_query(sql)
                self.assertEqual(
                    ar["sqlstate"],
                    pr["sqlstate"],
                    f"sqlstate mismatch for {sql!r}: pg={pr} art={ar}",
                )
                if pr["sqlstate"] is None:
                    self.assertEqual(ar["rows"], pr["rows"], f"row mismatch for {sql!r}")

    def test_pr27_range_inf_and_nonfinite_float_val(self) -> None:
        with self._pair() as (pc, ac):
            for c in (pc, ac):
                c.simple_query("DROP TABLE IF EXISTS s81_num;")
                c.simple_query("CREATE TABLE s81_num (id int, v float8);")
                c.simple_query(
                    "INSERT INTO s81_num VALUES "
                    "(0, '-infinity'), (1, -3), (2, 0), (3, 5), (4, 'infinity'), (5, 'NaN'), (6, NULL);"
                )
            frames = [
                "'inf' preceding and 'inf' following",
                "'inf' preceding and 'inf' preceding",
                "'inf' following and 'inf' following",
                "unbounded preceding and 'inf' preceding",
                "'inf' preceding and current row",
                "current row and 'inf' following",
                "'inf' following and unbounded following",
                "'inf' preceding and 1 preceding",
                "1 preceding and 'inf' preceding",
                "1 following and 'inf' following",
                "'inf' following and 1 following",
            ]
            for order in ("v ASC", "v DESC", "v ASC NULLS FIRST", "v DESC NULLS LAST"):
                for frame in frames:
                    sql = (
                        f"SELECT id, first_value(id) OVER w, last_value(id) OVER w "
                        f"FROM s81_num WINDOW w AS (ORDER BY {order} RANGE BETWEEN {frame}) ORDER BY id"
                    )
                    pr = pc.simple_query(sql)
                    ar = ac.simple_query(sql)
                    self.assertEqual(ar["sqlstate"], pr["sqlstate"], sql)
                    self.assertEqual(ar["rows"], pr["rows"], f"{order} | {frame}")

        # Verify %window-range-val normalizes PG special float strings when sf-p is T
        # and leaves finite floats / strings unchanged when sf-p is NIL (plus non-finite
        # floats when the host Lisp permits constructing them).
        res = _run_lisp(
            "(let ((nonfinite "
            "       (ignore-errors "
            "         (list (asql.exec::%window-range-val (asql.util:u64-bits-to-double #x7ff0000000000000) nil) "
            "               (asql.exec::%window-range-val (asql.util:u64-bits-to-double #xfff0000000000000) nil) "
            "               (asql.exec::%window-range-val (asql.util:u64-bits-to-double #x7ff8000000000000) nil))))) "
            "  (format t \"~S~%\" (list (asql.exec::%window-range-val 1.5d0 nil) "
            "                           (asql.exec::%window-range-val \"Infinity\" nil) "
            "                           (asql.exec::%window-range-val \"Infinity\" t) "
            "                           (asql.exec::%window-range-val \"-Infinity\" t) "
            "                           (asql.exec::%window-range-val \"NaN\" t) "
            "                           (or (null nonfinite) (equal nonfinite '(:pos-inf :neg-inf :nan))))))"
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertIn("(1.5d0 \"Infinity\" :POS-INF :NEG-INF :NAN T)", res.stdout)

    def test_exact_numeric_window_var_and_stddev(self) -> None:
        queries = []
        for fn in ("VAR_POP", "VAR_SAMP", "VARIANCE", "STDDEV_POP", "STDDEV_SAMP", "STDDEV"):
            for cast in ("bigint", "int", "smallint", "numeric"):
                queries.append(
                    f"SELECT {fn}(n::{cast}) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) "
                    f"FROM (VALUES (1, NULL), (2, 600), (3, 470), (4, 170), (5, 430), (6, 300)) r(i, n)"
                )
        # Decimal numeric inputs + edge cases (0 rows, 1 row, zero variance, NaN/Infinity) + float8 stays float8
        queries.extend(
            [
                "SELECT VAR_POP(n::numeric) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING), "
                "STDDEV_POP(n::numeric) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) "
                "FROM (VALUES (1, 1.1), (2, 2.2), (3, 3.3)) r(i, n)",
                "SELECT VAR_SAMP(n::int) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING), "
                "STDDEV_SAMP(n::int) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) "
                "FROM (VALUES (1, 0), (2, 200), (3, 200)) r(i, n)",
                "SELECT VAR_POP(n::numeric) OVER (ORDER BY i), STDDEV_SAMP(n::numeric) OVER (ORDER BY i) "
                "FROM (VALUES (1, 'Infinity'::numeric), (2, 1::numeric), (3, 'NaN'::numeric)) r(i, n)",
                "SELECT VAR_POP(n::float8) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING), "
                "STDDEV_SAMP(n::float8) OVER (ORDER BY i ROWS BETWEEN CURRENT ROW AND UNBOUNDED FOLLOWING) "
                "FROM (VALUES (1, 600), (2, 470), (3, 170), (4, 430), (5, 300)) r(i, n)",
            ]
        )
        self._assert_pg_exact(queries)

    def test_variadic_and_named_args_parity(self) -> None:
        self._assert_pg_exact(
            [
                "SELECT json_build_array(VARIADIC NULL::text[])",
                "SELECT json_build_array(VARIADIC '{}'::text[])",
                "SELECT json_build_array(VARIADIC '{a,b,c}'::text[])",
                "SELECT json_build_array(VARIADIC ARRAY['a', NULL]::text[])",
                "SELECT json_build_array(VARIADIC '{1,2,3,4}'::text[])",
                "SELECT json_build_array(VARIADIC '{1,2,3,4}'::int[])",
                "SELECT json_build_array(VARIADIC '{{1,4},{2,5},{3,6}}'::int[][])",
                "SELECT json_build_object(VARIADIC NULL::text[])",
                "SELECT json_build_object(VARIADIC '{}'::text[])",
                "SELECT json_build_object(VARIADIC '{a,b,c}'::text[])",
                "SELECT json_build_object(VARIADIC ARRAY['a', NULL]::text[])",
                "SELECT json_build_object(VARIADIC ARRAY[NULL, 'a']::text[])",
                "SELECT json_build_object(VARIADIC '{1,2,3,4}'::int[])",
                "SELECT json_build_object(VARIADIC '{{1,4},{2,5},{3,6}}'::int[][])",
                "SELECT jsonb_build_array(VARIADIC NULL::text[])",
                "SELECT jsonb_build_array(VARIADIC '{}'::text[])",
                "SELECT jsonb_build_array(VARIADIC '{1,2,3,4}'::int[])",
                "SELECT jsonb_build_array(VARIADIC '{{1,4},{2,5},{3,6}}'::int[][])",
                "SELECT jsonb_build_object(VARIADIC NULL::text[])",
                "SELECT jsonb_build_object(VARIADIC '{}'::text[])",
                "SELECT jsonb_build_object(VARIADIC '{a,b,c}'::text[])",
                "SELECT jsonb_build_object(VARIADIC ARRAY[NULL, 'a']::text[])",
                "SELECT jsonb_build_object(VARIADIC '{{1,4},{2,5},{3,6}}'::int[][])",
                "SELECT jsonb_set_lax('{\"a\":1,\"b\":2}', '{b}', null, null_value_treatment => 'raise_exception')",
                "SELECT jsonb_set_lax('{\"a\":1,\"b\":2}', '{b}', null, null_value_treatment => 'return_target')",
                "SELECT jsonb_set_lax('{\"a\":1,\"b\":2}', '{b}', null, null_value_treatment => 'delete_key')",
                "SELECT jsonb_set_lax('{\"a\":1,\"b\":2}', '{b}', null, null_value_treatment => 'use_json_null')",
            ]
        )

    def test_jsonb_subscripts_and_parser_unlocks(self) -> None:
        self._assert_pg_exact(
            [
                "SELECT ('123'::jsonb)['a']",
                "SELECT ('123'::jsonb)[0]",
                "SELECT ('123'::jsonb)[NULL]",
                "SELECT ('{\"a\": 1}'::jsonb)['a']",
                "SELECT ('{\"a\": 1}'::jsonb)[0]",
                "SELECT ('[1, \"2\", null]'::jsonb)[0]",
                "SELECT ('[1, \"2\", null]'::jsonb)['1']",
                "SELECT ('[1, \"2\", null]'::jsonb)[1.0]",
                "SELECT ('[1, \"2\", null]'::jsonb)[2]",
                "SELECT ('[1, \"2\", null]'::jsonb)[-2]",
                "SELECT ('{\"a\": [\"a1\", {\"b1\": [\"aaa\", \"bbb\", \"ccc\"]}], \"b\": \"bb\"}'::jsonb)['a'][1]['b1'][2]",
                "SELECT 2008 - EXTRACT(YEAR FROM '2006-10-01'::date)",
                "SELECT any_value(v) FILTER (WHERE v > 2) FROM (VALUES (1), (2), (3)) AS v(v)",
                "SELECT string_agg(x, ',' ORDER BY x DESC) FROM (VALUES ('a'), ('c'), ('b')) t(x)",
            ]
        )
        with self._pair() as (pc, ac):
            setup = [
                "DROP TABLE IF EXISTS s81_sub;",
                "CREATE TEMP TABLE s81_sub (id int, test_json jsonb) WITH (autovacuum_enabled = off);",
                "INSERT INTO s81_sub VALUES (1, '{\"key\": \"value\"}'), (2, '{\"other\": 42}');",
            ]
            for s in setup:
                pc.simple_query(s)
                ac.simple_query(s)
            for q in (
                "TABLE s81_sub",
                "SELECT id FROM s81_sub WHERE test_json['key'] = '\"value\"' ORDER BY id",
                "SELECT x0, x1 FROM s81_sub x(x0, x1) ORDER BY x0",
            ):
                pr = pc.simple_query(q)
                ar = ac.simple_query(q)
                self.assertEqual(ar["sqlstate"], pr["sqlstate"], q)
                self.assertEqual(ar["rows"], pr["rows"], q)

    def test_sqlite_dialect_preserved(self) -> None:
        with self._sq() as sc:
            for sql in (
                "TABLE sqlite_master",
                "SELECT EXTRACT(YEAR FROM '2026-01-01')",
                "SELECT json_build_array(VARIADIC '{1,2}'::int[])",
                "SELECT jsonb_set_lax('{\"a\":1}', '{a}', null, null_value_treatment => 'delete_key')",
            ):
                res = sc.simple_query(sql)
                self.assertIsNotNone(res["sqlstate"], f"Expected SQLite error for {sql}")


if __name__ == "__main__":
    unittest.main()
