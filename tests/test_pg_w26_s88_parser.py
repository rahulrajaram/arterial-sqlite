#!/usr/bin/env python3
"""Parity and regression tests for Wave 26 S88: PG parser 42601->0A000/parse unlocks & PR #28/#29 fixes."""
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
class TestPgW26S88Parser(unittest.TestCase):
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
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s88_pg_", dir="/fast/tmp")
        pgdata = os.path.join(cls.pg_tmpdir.name, "pgdata")
        cls.pg_env = os.environ.copy()
        cls.pg_env["LC_ALL"] = "C"
        if DEFAULT_PG_LIB:
            existing = cls.pg_env.get("LD_LIBRARY_PATH", "")
            cls.pg_env["LD_LIBRARY_PATH"] = (
                f"{DEFAULT_PG_LIB}:{existing}" if existing else DEFAULT_PG_LIB
            )
        subprocess.run(
            [
                os.path.join(DEFAULT_PG_BIN, "initdb"),
                "-D",
                pgdata,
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
        cls.pg_port = pg_oracle._pick_free_port()
        subprocess.run(
            [
                os.path.join(DEFAULT_PG_BIN, "pg_ctl"),
                "-D",
                pgdata,
                "-l",
                os.path.join(cls.pg_tmpdir.name, "pg.log"),
                "-o",
                f"-p {cls.pg_port} -k {cls.pg_tmpdir.name} -h 127.0.0.1",
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
        )
        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s88_art_", dir="/fast/tmp")
        pg_db = os.path.join(cls.art_tmpdir.name, "art_pg.db")
        sq_db = os.path.join(cls.art_tmpdir.name, "art_sq.db")
        cls.art_pg_proc, cls.art_pg_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, pg_db
        )
        cls.art_sq_proc, cls.art_sq_port = _start_sqlite_server(sq_db)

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
                    [os.path.join(DEFAULT_PG_BIN, "pg_ctl"), "-D", pgdata, "stop"],
                    env=cls.pg_env,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                )
            cls.pg_tmpdir.cleanup()

    @contextmanager
    def _pair(self):
        pg_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        art_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield pg_c, art_c
        finally:
            pg_c.close()
            art_c.close()

    @contextmanager
    def _sq(self):
        c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_sq_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield c
        finally:
            c.close()

    def _assert_pg_parity(self, queries: list[str]) -> None:
        with self._pair() as (pg_c, art_c):
            for sql in queries:
                pg_r = pg_c.simple_query(sql)
                art_r = art_c.simple_query(sql)
                self.assertEqual(
                    art_r["sqlstate"],
                    pg_r["sqlstate"],
                    f"sqlstate mismatch for {sql!r}: pg={pg_r} art={art_r}",
                )
                if pg_r["sqlstate"] is None:
                    self.assertEqual(
                        art_r["columns"],
                        pg_r["columns"],
                        f"columns mismatch for {sql!r}: pg={pg_r} art={art_r}",
                    )
                    self.assertEqual(
                        art_r["rows"],
                        pg_r["rows"],
                        f"rows mismatch for {sql!r}: pg={pg_r} art={art_r}",
                    )

    def test_pr28_and_pr29_parser_fixes_parity(self) -> None:
        self._assert_pg_parity(
            [
                # PR #28: single-column parenthesized UPDATE SET
                "CREATE TABLE s88_upd (a int, b int)",
                "INSERT INTO s88_upd VALUES (1, 2)",
                "UPDATE s88_upd SET (a) = ROW(10)",
                "SELECT a, b FROM s88_upd",
                "UPDATE s88_upd SET (a) = (20)",
                "UPDATE s88_upd SET (a) = (1, 2)",
                # PR #28: REFERENCES ... NOT NULL and deferrable combinations
                "CREATE TABLE s88_p (id int PRIMARY KEY)",
                "CREATE TABLE s88_c1 (id int REFERENCES s88_p NOT NULL)",
                "CREATE TABLE s88_c2 (id int REFERENCES s88_p DEFERRABLE NOT NULL)",
                "CREATE TABLE s88_c3 (id int REFERENCES s88_p NOT DEFERRABLE NOT NULL)",
                "CREATE TABLE s88_c4 (id int REFERENCES s88_p MATCH FULL NOT NULL)",
                "INSERT INTO s88_p VALUES (1)",
                "INSERT INTO s88_c1 VALUES (1)",
                "INSERT INTO s88_c1 VALUES (NULL)",
                # PR #29: jsonb_build_array / jsonb_build_object subscripting & jsonb_agg AST
                "SELECT (jsonb_build_array(1, 2))[0] AS val",
                "SELECT (jsonb_build_object('a', 1, 'b', 2))['b'] AS val",
                # PR #29: reject second VARIADIC or named arg after VARIADIC (42601)
                "SELECT json_build_array(VARIADIC ARRAY[1, 2], VARIADIC ARRAY[3])",
                "SELECT jsonb_build_object(VARIADIC ARRAY['k', 'v'], a => 1)",
                # PG empty table () and ABORT rollback and WITH ... FOR UPDATE (0A000)
                "CREATE TABLE s88_empty ()",
                "INSERT INTO s88_empty DEFAULT VALUES",
                "SELECT count(*) FROM s88_empty",
                "BEGIN",
                "INSERT INTO s88_upd VALUES (99, 99)",
                "ABORT",
                "SELECT a, b FROM s88_upd",
                "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM x FOR UPDATE) SELECT * FROM x",
                # PG unreserved KEY in expressions and partial index WHERE
                "CREATE TABLE s88_kv (key int UNIQUE, fruit text)",
                "CREATE UNIQUE INDEX s88_kv_part_idx ON s88_kv(key, fruit) WHERE key < 5",
                "INSERT INTO s88_kv VALUES (1, 'apple')",
                "SELECT key, fruit FROM s88_kv WHERE key < 5",
            ]
        )

        # PR #29: %pg-jsonb-typed-expr-p includes jsonb_agg & jsonb_object_agg
        lisp = r"""
(progn
  (dolist (sql '("SELECT (jsonb_agg(x))[0] FROM t"
                 "SELECT (jsonb_object_agg(k, v))[0] FROM t"))
    (let* ((st (asql.sql:parse-sql sql))
           (expr (asql.sql:select-item-expr (first (asql.sql:stmt-select-columns st)))))
      (assert (asql.sql:func-expr-p expr))
      (assert (string= (asql.sql:func-expr-name expr) "jsonb_extract_path"))))
  (princ "JSONB_AGG_AST_OK")
  (terpri))
"""
        r = _run_lisp(lisp, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("JSONB_AGG_AST_OK", r.stdout)

    def test_w26_s88_0a000_unlocks_and_42601_guards(self) -> None:
        with self._pair() as (_pg_c, art_c):
            expect_0a000 = [
                # INHERITS / PARTITION BY / PARTITION OF / NO INHERIT / NULLS NOT DISTINCT / EXCLUDE
                "CREATE TABLE s88_inh1 (a int) INHERITS (s88_p)",
                "CREATE TABLE s88_inh2 () INHERITS (s88_p)",
                "CREATE TABLE s88_part1 (a int) PARTITION BY RANGE (a)",
                "CREATE TABLE s88_part2 (a int, b text) PARTITION BY HASH (a, (b || 'x'))",
                "CREATE TABLE s88_part_child PARTITION OF s88_part1 FOR VALUES FROM (0) TO (10)",
                "CREATE TABLE s88_noinh1 (a int CHECK (a > 0) NO INHERIT)",
                "CREATE TABLE s88_noinh2 (a int, CHECK (a > 0) NO INHERIT)",
                "CREATE TABLE s88_nulldist (a int UNIQUE NULLS NOT DISTINCT)",
                "CREATE TABLE s88_nulldist2 (a int, UNIQUE NULLS NOT DISTINCT (a))",
                "CREATE TABLE s88_excl (a int, EXCLUDE USING gist (a WITH =))",
                # GENERATED ... AS IDENTITY
                "CREATE TABLE s88_id1 (i int GENERATED ALWAYS AS IDENTITY)",
                "CREATE TABLE s88_id2 (i int GENERATED BY DEFAULT AS IDENTITY)",
                # CREATE / DROP RULE and other PG DDL objects
                "CREATE RULE s88_r AS ON DELETE TO s88_p DO NOTHING",
                "DROP RULE s88_r ON s88_p",
                "CREATE SEQUENCE s88_seq",
                "ALTER SEQUENCE s88_seq RESTART WITH 4",
                "DROP SEQUENCE s88_seq",
                "CREATE SCHEMA s88_sch",
                "DROP SCHEMA s88_sch CASCADE",
                "CREATE DOMAIN s88_dom AS int",
                "ALTER DOMAIN s88_dom ADD CONSTRAINT c CHECK (value > 0)",
                "DROP DOMAIN s88_dom",
                "CREATE CONSTRAINT TRIGGER s88_ct AFTER INSERT ON s88_p FOR EACH ROW EXECUTE FUNCTION f()",
                "CREATE INDEX s88_on_only ON ONLY s88_p (id)",
                "CREATE INDEX s88_opclass ON s88_p (id int4_ops)",
                "CREATE VIEW s88_v AS SELECT * FROM s88_p WITH CASCADED CHECK OPTION",
                "COMMENT ON TABLE s88_p IS 'note'",
                "REINDEX INDEX s88_idx",
                # SET CONSTRAINTS / SET ROLE / RESET SESSION AUTHORIZATION
                "SET CONSTRAINTS ALL DEFERRED",
                "SET CONSTRAINTS s88_c1_id_fkey IMMEDIATE",
                "SET ROLE s88_role",
                "SET SESSION AUTHORIZATION s88_user",
                "RESET SESSION AUTHORIZATION",
                # ALTER TABLE forms
                "ALTER TABLE ONLY s88_p ADD FOREIGN KEY (id) REFERENCES s88_p",
                "ALTER TABLE s88_p ADD EXCLUDE USING gist (id WITH =)",
                "ALTER TABLE s88_p ADD CONSTRAINT c UNIQUE NULLS NOT DISTINCT (id)",
                "ALTER TABLE s88_p ATTACH PARTITION s88_c FOR VALUES IN (1)",
                "ALTER TABLE s88_p DETACH PARTITION s88_c",
                "ALTER TABLE s88_p ENABLE ROW LEVEL SECURITY",
                "ALTER TABLE s88_p SET (toast_tuple_target = 4080)",
                "ALTER INDEX s88_idx ATTACH PARTITION s88_idx2",
                # EXPLAIN / DROP TABLE multi / WITH DML & MERGE
                "EXPLAIN (COSTS OFF) SELECT 1",
                "DROP TABLE s88_a, s88_b CASCADE",
                "WITH cte AS (SELECT 1) MERGE INTO s88_p USING cte ON false WHEN NOT MATCHED THEN DO NOTHING",
                "WITH RECURSIVE x(n) AS (WITH sub AS (SELECT 1) DELETE FROM s88_p RETURNING id) SELECT * FROM x",
                # INSERT AS alias / ON CONFLICT ON CONSTRAINT / expr / opclass / UPDATE ROW(*)
                "INSERT INTO s88_p AS p VALUES (1)",
                "INSERT INTO s88_p VALUES (1) ON CONFLICT ON CONSTRAINT s88_pk DO NOTHING",
                "INSERT INTO s88_p VALUES (1) ON CONFLICT (abs(id)) DO NOTHING",
                "INSERT INTO s88_p VALUES (1) ON CONFLICT (id int4_ops) DO NOTHING",
                "UPDATE s88_upd SET (a, b) = ROW(v.*) FROM (VALUES (1, 2)) AS v(x, y)",
                # Strings: SIMILAR TO, SUBSTRING SIMILAR, OVERLAY
                "SELECT 'abc' SIMILAR TO 'a%'",
                "SELECT 'abc' NOT SIMILAR TO 'b%' ESCAPE '#'",
                "SELECT SUBSTRING('abcdef' SIMILAR 'a#\"(b_d)#\"%' ESCAPE '#')",
                "SELECT OVERLAY('abcdef' PLACING 'xy' FROM 2 FOR 2)",
            ]
            for sql in expect_0a000:
                res = art_c.simple_query(sql)
                self.assertEqual(
                    res["sqlstate"],
                    "0A000",
                    f"expected 0A000 for {sql!r}: got {res}",
                )

            expect_42601 = [
                "CREATE BOGUS foo",
                "DROP BOGUS foo",
                "ALTER BOGUS foo",
                "SET CONSTRAINTS ALL BOGUS",
                "CREATE TABLE s88_bad_part (a int) PARTITION BY BOGUS (a)",
                "CREATE TABLE s88_bad_part2 (a int) PARTITION BY RANGE ()",
                "SELECT SUBSTRING('abc' SIMILAR 'a')",
                "SELECT json_build_array(VARIADIC ARRAY[1], 2)",
            ]
            for sql in expect_42601:
                res = art_c.simple_query(sql)
                self.assertEqual(
                    res["sqlstate"],
                    "42601",
                    f"expected 42601 for {sql!r}: got {res}",
                )

            # Column named 'exclude' or alias named 'similar' must still parse cleanly
            r1 = art_c.simple_query("CREATE TABLE s88_excl_col (exclude int)")
            self.assertIsNone(r1["sqlstate"], r1)
            r2 = art_c.simple_query("SELECT 1 AS similar")
            self.assertIsNone(r2["sqlstate"], r2)
            self.assertEqual(r2["columns"], ["similar"])

    def test_sqlite_dialect_preserved(self) -> None:
        with self._sq() as sc:
            for sql in (
                "CREATE TABLE sq_empty ()",
                "ABORT",
                "SELECT 'a' SIMILAR TO 'a'",
                "SELECT SUBSTRING('a' SIMILAR 'a' ESCAPE '#')",
                "SELECT OVERLAY('abc' PLACING 'x' FROM 1)",
                "CREATE RULE r1 AS ON DELETE TO t DO NOTHING",
                "DROP RULE r1 ON t",
                "SET CONSTRAINTS ALL DEFERRED",
                "COMMENT ON TABLE t IS 'x'",
                "REINDEX INDEX idx",
                "SELECT key FROM t",
            ):
                res = sc.simple_query(sql)
                self.assertEqual(
                    res["sqlstate"],
                    "42601",
                    f"expected SQLite 42601 for {sql!r}: got {res}",
                )

            # SQLite valid statements still work
            self.assertIsNone(sc.simple_query("CREATE TABLE sq_t (a int, b int GENERATED ALWAYS AS (a + 1) STORED)")["sqlstate"])
            self.assertIsNone(sc.simple_query("INSERT INTO sq_t (a) VALUES (5)")["sqlstate"])
            r = sc.simple_query("SELECT a, b FROM sq_t")
            self.assertIsNone(r["sqlstate"], r)
            self.assertEqual(r["rows"], [["5", "6"]])
            r_sim = sc.simple_query("SELECT 1 similar")
            self.assertIsNone(r_sim["sqlstate"], r_sim)
            self.assertEqual(r_sim["columns"], ["similar"])


if __name__ == "__main__":
    unittest.main()
