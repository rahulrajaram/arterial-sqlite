#!/usr/bin/env python3
"""Parity and AST tests for Wave 28 S102:
1. Preserve typmods on NUMERIC/DECIMAL/TIMETZ casts & TIME(p) WITH TIME ZONE.
2. Parse IS [NOT] UNKNOWN in PG mode (S9 s9_13).
3. PR #31: SET LOCAL/SESSION SESSION AUTHORIZATION -> 0A000.
4. Keep *pg-enable-next-ast* default NIL.
5. PR #30: Safe lookahead for parenthesized FROM ((SELECT 1) AS x) vs joins.
"""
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
class TestPgW28S102Parser(unittest.TestCase):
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
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s102_pg_", dir="/fast/tmp")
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
                f"-p {cls.pg_port} -k {cls.pg_tmpdir.name} -h {pg_oracle.PG_DEFAULT_HOST}",
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s102_art_", dir="/fast/tmp")
        cls.art_pg_proc, cls.art_pg_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.art_tmpdir.name, "art_pg.db")
        )
        cls.art_sq_proc, cls.art_sq_port = _start_sqlite_server(
            os.path.join(cls.art_tmpdir.name, "art_sq.db")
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

    def _assert_pg_parity(self, queries: list[str], *, check_columns: bool = True) -> None:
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
                    if check_columns:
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

    def test_load_zero_warnings_and_default_flag_nil(self) -> None:
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        r = subprocess.run(
            [
                DEFAULT_ARTERIAL,
                "eval",
                "-p",
                f'(load "{REPO_ROOT / "load.lisp"}") '
                '(assert (null asql.sql:*pg-enable-next-ast*)) '
                '(princ "FLAG_NIL_OK") (terpri)',
            ],
            env=env,
            text=True,
            capture_output=True,
            timeout=30,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("FLAG_NIL_OK", r.stdout)
        combined = r.stdout + r.stderr
        self.assertNotIn("warning", combined.lower(), f"unexpected load.lisp warning: {combined}")

    def test_typmod_cast_preservation_and_pg17_parity(self) -> None:
        lisp = r"""
(progn
  (dolist (pair '(("CAST(123.455 AS NUMERIC(5,2))" . "NUMERIC(5,2)")
                  ("123.455::NUMERIC(5, 2)" . "NUMERIC(5,2)")
                  ("CAST(15.25 AS DECIMAL(8,3))" . "DECIMAL(8,3)")
                  ("CAST(1234 AS NUMERIC(5, -2))" . "NUMERIC(5,-2)")
                  ("CAST(123.6 AS NUMERIC(5))" . "NUMERIC(5)")
                  ("CAST('12:34:56.7895+02:00' AS TIME(3) WITH TIME ZONE)" . "TIMETZ(3)")
                  ("'12:34:56.7885+02:00'::TIMETZ(3)" . "TIMETZ(3)")
                  ("TIME(3) WITH TIME ZONE '12:34:56.7895+02:00'" . "TIMETZ(3)")
                  ("'{12.345}'::NUMERIC(5,2)[]" . "NUMERIC(5,2)[]")
                  ("'{12:34:56.7895+02:00}'::TIME(3) WITH TIME ZONE[]" . "TIMETZ(3)[]")
                  ("CAST('hi' AS VARCHAR(20))" . "VARCHAR")
                  ("CAST('2026-01-01' AS TIMESTAMP(6) WITH TIME ZONE)" . "TIMESTAMPTZ")))
    (let* ((st (asql.sql:parse-sql (format nil "SELECT ~A" (car pair))))
           (ex (asql.sql:select-item-expr (first (asql.sql:stmt-select-columns st)))))
      (assert (asql.sql:cast-expr-p ex))
      (assert (string= (asql.sql:cast-expr-type ex) (cdr pair)))))
  (princ "TYPMOD_AST_OK")
  (terpri))
"""
        r = _run_lisp(lisp, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("TYPMOD_AST_OK", r.stdout)

        self._assert_pg_parity(
            [
                "SELECT CAST(123.455 AS NUMERIC(5,2)), CAST(-123.455 AS NUMERIC(5,2)), CAST(15.25 AS NUMERIC(8,3))",
                "SELECT 123.455::NUMERIC(5,2), (-123.455)::DECIMAL(5,2), 15.25::NUMERIC(8,3)",
                "SELECT CAST(999.995 AS NUMERIC(5,2))",
                "SELECT CAST(1234 AS NUMERIC(5, -2)), CAST(123.6 AS NUMERIC(5)), CAST(123.6 AS NUMERIC(5, 0))",
                "SELECT NUMERIC(5,-2) '1234'",
                "SELECT CAST('12:34:56.7895+02:00' AS TIME(3) WITH TIME ZONE), '12:34:56.7885+02:00'::TIMETZ(3)",
                "SELECT '23:59:59.9999+02:00'::TIME(3) WITH TIME ZONE, '12:34:56.7895+02:00'::TIME(0) WITH TIME ZONE",
                "SELECT TIME(3) WITH TIME ZONE '12:34:56.7895+02:00'",
                "SELECT '{12.34}'::NUMERIC(5,2)[], '{12:34:56.7895+02:00}'::TIME(3) WITH TIME ZONE[]",
                "SELECT '2026-01-01 00:00:00+00'::TIMESTAMP(3) WITH TIME ZONE, '12:00:00'::TIME(3), 'abc'::VARCHAR(10)",
            ]
        )

    def test_is_unknown_3vl_parity_against_pg17(self) -> None:
        self._assert_pg_parity(
            [
                "SELECT NULL::boolean IS UNKNOWN, TRUE IS UNKNOWN, FALSE IS UNKNOWN",
                "SELECT NULL::boolean IS NOT UNKNOWN, TRUE IS NOT UNKNOWN, FALSE IS NOT UNKNOWN",
                "SELECT NULL IS UNKNOWN, NULL IS NOT UNKNOWN, (1 = NULL) IS UNKNOWN, (1 = 1) IS UNKNOWN, (1 = 2) IS NOT UNKNOWN",
                "SELECT (1 = 1) IS UNKNOWN AND true, (1 = NULL) IS UNKNOWN OR false",
                "CREATE TEMP TABLE s102_a (id int); INSERT INTO s102_a VALUES (1), (2), (7)",
                "CREATE TEMP TABLE s102_c (id int); INSERT INTO s102_c VALUES (2), (7)",
                (
                    "SELECT a.id, "
                    "((a.id NOT IN (SELECT CASE WHEN c.id = 7 THEN NULL ELSE c.id END FROM s102_c c)) IS UNKNOWN) AS not_in_unknown "
                    "FROM s102_a a ORDER BY a.id"
                ),
                "CREATE TEMP TABLE s102_u (unknown int); INSERT INTO s102_u VALUES (42), (NULL)",
                "SELECT unknown, (unknown IS NULL) AS is_n FROM s102_u ORDER BY unknown NULLS LAST",
            ]
        )

    def test_pr31_set_local_and_session_authorization_0a000(self) -> None:
        with self._pair() as (_pg_c, art_c):
            for sql in (
                "SET SESSION AUTHORIZATION postgres",
                "SET LOCAL SESSION AUTHORIZATION postgres",
                "SET SESSION SESSION AUTHORIZATION postgres",
                "SET LOCAL SESSION AUTHORIZATION DEFAULT",
                "SET LOCAL ROLE postgres",
                "SET SESSION ROLE postgres",
            ):
                r = art_c.simple_query(sql)
                self.assertEqual(r["sqlstate"], "0A000", (sql, r))

        self._assert_pg_parity(
            [
                "BEGIN",
                "SET LOCAL TIME ZONE 'UTC'",
                "SET SESSION CHARACTERISTICS AS TRANSACTION READ ONLY",
                "ROLLBACK",
                "SET SESSION CHARACTERISTICS AS TRANSACTION READ WRITE",
            ]
        )

    def test_pr30_parenthesized_from_lookahead_parity(self) -> None:
        self._assert_pg_parity(
            [
                "SELECT * FROM ((SELECT 1) AS x)",
                "SELECT * FROM ((SELECT 1) x)",
                "SELECT * FROM ((SELECT 1)) AS x",
                "SELECT * FROM ((SELECT 1) AS x JOIN (SELECT 2) AS y ON true)",
                "SELECT * FROM ((SELECT 1) x JOIN (SELECT 2) y ON true)",
                "SELECT * FROM ((SELECT 2 AS v) UNION ALL (SELECT 3 AS v)) q ORDER BY v",
                "SELECT * FROM (((SELECT 1) UNION (SELECT 2)) ORDER BY 1) AS q",
                "SELECT * FROM (((SELECT 1) UNION (SELECT 2)) AS q JOIN (SELECT 3) AS r ON true)",
                "SELECT * FROM ((SELECT 1) AS x, (SELECT 2) AS y)",
                "CREATE TEMP TABLE s102_t1 (a int); INSERT INTO s102_t1 VALUES (1)",
                "SELECT * FROM (s102_t1)",
            ]
        )

    def test_sqlite_dialect_preserved(self) -> None:
        r = _run_lisp(
            r"""
(progn
  (let ((e (asql.sql:parse-expr-string "CAST('3.5' AS NUMERIC(5,2))")))
    (assert (asql.sql:binary-expr-p e))
    (assert (eq (asql.sql:binary-expr-op e) :add)))
  (let ((e2 (asql.sql:parse-expr-string "1 IS unknown")))
    (assert (asql.sql:is-distinct-expr-p e2))
    (assert (asql.sql:col-expr-p (asql.sql:is-distinct-expr-right e2)))
    (assert (string= (asql.sql:col-expr-name (asql.sql:is-distinct-expr-right e2)) "unknown")))
  (princ "SQLITE_PRESERVED_OK")
  (terpri))
""",
            dialect="sqlite",
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("SQLITE_PRESERVED_OK", r.stdout)

        with self._sq() as sc:
            self.assertIsNone(sc.simple_query("CREATE TABLE sq_t (a int)")["sqlstate"])
            self.assertIsNone(sc.simple_query("INSERT INTO sq_t VALUES (9)")["sqlstate"])
            r_sq = sc.simple_query("SELECT * FROM (sq_t)")
            self.assertIsNone(r_sq["sqlstate"], r_sq)
            self.assertEqual(r_sq["rows"], [["9"]])


if __name__ == "__main__":
    unittest.main()
