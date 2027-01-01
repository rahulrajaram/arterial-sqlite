#!/usr/bin/env python3
"""Differential parity and parser tests for Wave 25 S85: lexer & parser unlocks."""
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
class TestPgW25S85Parser(unittest.TestCase):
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
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s85_pg_", dir="/fast/tmp")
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

        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s85_art_", dir="/fast/tmp")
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

    def test_jsonb_slices_and_array_nested_parity(self) -> None:
        self._assert_pg_exact(
            [
                "SELECT ('{\"a\": 1}'::jsonb)['a':'b']",
                "SELECT ('[1, \"2\", null]'::jsonb)[1:2]",
                "SELECT ('[1, \"2\", null]'::jsonb)[:2]",
                "SELECT ('[1, \"2\", null]'::jsonb)[1:]",
                "SELECT ('[1, \"2\", null]'::jsonb)[:]",
                "SELECT ARRAY[[[113,142],[1,147]]]",
                "SELECT ARRAY[[[[[['hello'],['world']]]]]]",
                "SELECT ARRAY[[],[]]",
                "CREATE TEMP TABLE s85_arr2 (i integer ARRAY[4], f float8[])",
                "INSERT INTO s85_arr2 VALUES (ARRAY[[[113,142],[1,147]]], ARRAY[1.1,1.2,1.3]::float8[])",
                "SELECT i, f FROM s85_arr2",
            ]
        )

    def test_setops_parenthesized_distinct_and_named_colon_args(self) -> None:
        self._assert_pg_exact(
            [
                "SELECT 1 UNION DISTINCT SELECT 1 UNION DISTINCT SELECT 2 ORDER BY 1",
                "SELECT 1 EXCEPT DISTINCT SELECT 2",
                "(SELECT 1) UNION DISTINCT (SELECT 2) ORDER BY 1",
                "WITH RECURSIVE x(n) AS (SELECT 1 UNION (WITH inner_x AS (SELECT 2) SELECT * FROM inner_x)) SELECT n FROM x ORDER BY n",
                "SELECT * FROM ((SELECT 2 AS v) UNION ALL (SELECT 3 AS v)) q ORDER BY v",
                "SELECT jsonb_set_lax('{\"a\":1,\"b\":2}', '{b}', null, null_value_treatment := 'delete_key')",
                "SELECT * FROM rank() OVER (ORDER BY 1)",
            ]
        )

    def test_create_or_replace_view_and_drop_trigger_on_table(self) -> None:
        self._assert_pg_exact(
            [
                "CREATE OR REPLACE VIEW s85_v1 AS SELECT 1 AS x",
                "SELECT x FROM s85_v1",
                "CREATE OR REPLACE TEMP VIEW s85_tv1 (a, b) AS SELECT 10, 20",
                "SELECT a, b FROM s85_tv1",
                "CREATE OR REPLACE VIEW IF NOT EXISTS s85_v_bad AS SELECT 1",
                "CREATE OR REPLACE TABLE s85_t_bad (a int)",
                "DROP VIEW s85_v1 CASCADE",
                "DROP VIEW s85_tv1 RESTRICT",
                "CREATE TABLE s85_trig_t (a int)",
                "DROP TRIGGER IF EXISTS s85_tr ON s85_trig_t",
                "DROP TRIGGER IF EXISTS s85_tr ON s85_trig_t CASCADE",
            ]
        )
        r = _run_lisp(
            '(progn '
            '  (let ((st (asql.sql:parse-sql "CREATE OR REPLACE TEMP VIEW v1(a) AS SELECT 1"))) '
            '    (assert (asql.sql:stmt-create-view-p st)) '
            '    (assert (asql.sql:stmt-create-view-temp st))) '
            '  (let ((db (asql.exec:open-db ":memory:"))) '
            '    (asql.exec:execute-sql db "CREATE TABLE s85_trig_t (a int);") '
            '    (asql.exec:execute-sql db "CREATE TRIGGER s85_tr BEFORE INSERT ON s85_trig_t FOR EACH ROW BEGIN UPDATE s85_trig_t SET a = a; END;") '
            '    (asql.exec:execute-sql db "DROP TRIGGER s85_tr ON s85_trig_t CASCADE;")) '
            '  (princ "VIEW_TRIG_AST_OK") (terpri))',
            dialect="pg",
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("VIEW_TRIG_AST_OK", r.stdout)

    def test_0a000_unlocks_and_syntax_guards(self) -> None:
        with self._pair() as (_pc, ac):
            expect_0a000 = [
                "SELECT a[1:3] FROM (VALUES ('{1,2,3}'::int[])) t(a)",
                "SELECT a[:2] FROM (VALUES ('{1,2,3}'::int[])) t(a)",
                "SELECT a[2:] FROM (VALUES ('{1,2,3}'::int[])) t(a)",
                "SELECT a[:] FROM (VALUES ('{1,2,3}'::int[])) t(a)",
                "SELECT '{\"a\":1}'::jsonb @@ '$.a == 1'",
                "SELECT '{\"a\":1}'::jsonb @? '$.a'",
                "SELECT '{1,2}'::int[] && '{2,3}'::int[]",
                "EXPLAIN (COSTS OFF) SELECT 1",
                "SELECT * FROM t1 JOIN t2 USING (id) AS j",
                "DROP TABLE t1, t2",
                "UPDATE t1 SET j['k'] = '1'",
                "UPDATE t1 SET a[1:2] = '{1,2}'",
                "INSERT INTO t1 (a[1:2]) VALUES ('{1,2}')",
                "SELECT percentile_cont(0.5) WITHIN GROUP (ORDER BY x) FROM t1",
                "ALTER TABLE t1 ADD FOREIGN KEY (a) REFERENCES t2",
                "ALTER TABLE t1 ALTER COLUMN a TYPE bigint",
                "CREATE TRIGGER tr1 AFTER DELETE ON t1 FOR EACH STATEMENT EXECUTE PROCEDURE f()",
                "SELECT * FROM jsonb_each('{\"a\":1}'::jsonb) q",
                "CREATE INDEX jidx ON t1 USING gin (j)",
                "SELECT (jsonb_each('{}'::jsonb)).key",
            ]
            for sql in expect_0a000:
                res = ac.simple_query(sql)
                self.assertEqual(res["sqlstate"], "0A000", f"expected 0A000 for {sql!r}: got {res}")

            # DELETE ... USING is now wired end-to-end to S84's executor (missing table -> 42P01).
            res_du = ac.simple_query("DELETE FROM t1 USING t2 WHERE t1.a = t2.a")
            self.assertEqual(res_du["sqlstate"], "42P01", res_du)

            expect_42601 = [
                "SELECT a[1:2:3] FROM (VALUES ('{1,2,3}'::int[])) t(a)",
                "EXPLAIN (COSTS OFF) SELECT FROM",
                "SELECT * FROM t1 NATURAL JOIN t2 USING (id) AS j",
            ]
            for sql in expect_42601:
                res = ac.simple_query(sql)
                self.assertEqual(res["sqlstate"], "42601", f"expected 42601 for {sql!r}: got {res}")

            # Ensure peek guards don't swallow valid SQL column/alias identifiers.
            res = ac.simple_query("SELECT 1 within")
            self.assertIsNone(res["sqlstate"], res)
            self.assertEqual(res["columns"], ["within"])

            res = ac.simple_query("CREATE TABLE s85_col_t (id int)")
            self.assertIsNone(res["sqlstate"], res)
            res = ac.simple_query('ALTER TABLE s85_col_t ADD "constraint" int')
            self.assertIsNone(res["sqlstate"], res)

    def test_sqlite_dialect_preserved(self) -> None:
        with self._sq() as sc:
            for sql in (
                "SELECT 1 : 2",
                "CREATE OR REPLACE VIEW v1 AS SELECT 1",
                "DROP TRIGGER tr1 ON t1",
                "EXPLAIN (COSTS OFF) SELECT 1",
                "SELECT 1 UNION DISTINCT SELECT 2",
                "(SELECT 1)",
                "SELECT 'a' @@ 'b'",
                "SELECT 1 && 2",
            ):
                res = sc.simple_query(sql)
                self.assertEqual(res["sqlstate"], "42601", f"expected SQLite 42601 for {sql!r}: {res}")

            res = sc.simple_query("EXPLAIN SELECT 1")
            self.assertIsNone(res["sqlstate"], res)
            res = sc.simple_query("EXPLAIN QUERY PLAN SELECT 1")
            self.assertIsNone(res["sqlstate"], res)


if __name__ == "__main__":
    unittest.main()
