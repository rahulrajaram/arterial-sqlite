#!/usr/bin/env python3
"""Parity and regression tests for Wave 23 S73 parser & DDL unlocks."""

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
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""
DEFAULT_PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)
DEFAULT_PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _q(
    client: pg_oracle.PgWireClient, sql: str
) -> tuple[list[str] | None, list[list[str | None]], str | None, str | None]:
    res = client.simple_query(sql)
    if res["sqlstate"]:
        return None, [], res["sqlstate"], res.get("error_message")
    return res["columns"], res["rows"], None, None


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


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL)
    and pathlib.Path(DEFAULT_ARTERIAL).is_file()
    and os.path.isdir(DEFAULT_PG_BIN),
    "arterial binary or PostgreSQL 17 binaries unavailable",
)
class TestPgW23S73ParserDdl(unittest.TestCase):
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
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s73_pg_", dir="/fast/tmp")
        pgdata = os.path.join(cls.pg_tmpdir.name, "pgdata")
        cls.pg_env = os.environ.copy()
        if os.path.isdir(DEFAULT_PG_LIB):
            cls.pg_env["LD_LIBRARY_PATH"] = (
                DEFAULT_PG_LIB + ":" + cls.pg_env.get("LD_LIBRARY_PATH", "")
            )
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

        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s73_art_", dir="/fast/tmp")
        pg_db = os.path.join(cls.art_tmpdir.name, "pg.db")
        sq_db = os.path.join(cls.art_tmpdir.name, "sq.db")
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

    def _assert_pg_parity(self, sql_list: list[str]) -> None:
        with self._pair() as (pg_c, art_c):
            for sql in sql_list:
                pg_cols, pg_rows, pg_err, pg_msg = _q(pg_c, sql)
                art_cols, art_rows, art_err, art_msg = _q(art_c, sql)
                self.assertEqual(
                    art_err,
                    pg_err,
                    f"sqlstate mismatch for {sql!r}: pg=({pg_err},{pg_msg}) art=({art_err},{art_msg})",
                )
                if pg_err is None:
                    self.assertEqual(art_cols, pg_cols, f"columns mismatch for {sql!r}")
                    self.assertEqual(art_rows, pg_rows, f"rows mismatch for {sql!r}")

    def test_substring_from_for_parity_and_sqlite_preserved(self) -> None:
        self._assert_pg_parity(
            [
                "SELECT SUBSTRING('1234567890' FROM 3)",
                "SELECT SUBSTRING('1234567890' FROM 4 FOR 3)",
                "SELECT SUBSTRING('string' FROM 2 FOR 2147483646)",
                "SELECT SUBSTRING('string' FROM -10 FOR 2147483646)",
                "SELECT SUBSTRING('string' FROM -10 FOR -2147483646)",
                "SELECT SUBSTRING('abcdef' FROM -2 FOR 4)",
                "SELECT SUBSTRING('1234567890'::bytea FROM 3)",
                "SELECT SUBSTRING('1234567890'::bytea FROM 4 FOR 3)",
                "SELECT SUBSTRING('string'::bytea FROM -10 FOR 2147483646)",
                "SELECT SUBSTRING('string'::bytea FROM -10 FOR -2147483646)",
            ]
        )
        with self._sq() as sq:
            _, rows, err, msg = _q(sq, "SELECT substr('hello', 2, 3), substring('hello', 2, 3)")
            self.assertIsNone(err, msg)
            self.assertEqual(rows, [["ell", "ell"]])
            _, _, err_from, _ = _q(sq, "SELECT SUBSTRING('hello' FROM 2 FOR 3)")
            self.assertEqual(err_from, "42601")

    def test_typed_literals_ast_and_pg_parity(self) -> None:
        self._assert_pg_parity(
            [
                "SELECT date '2014-05-28'",
                "SELECT timestamp '2014-05-28 12:22:35.614298'",
                "SELECT timestamptz '2014-05-28 12:22:35.614298+00'",
                "SELECT time '12:34:56'",
                "SELECT text 'text' || ' and unknown'",
                "SELECT char(20) 'characters' || ' and text'",
                "SELECT text 'text' || char(20) ' and characters'",
                "SELECT text 'text' || varchar ' and varchar'",
                "SELECT int4 '42' + 1",
                "SELECT bool 'true'",
                "SELECT double precision '1.5'",
                "SELECT json '{\"a\":1}'",
                "SELECT jsonb '{\"b\":2}'",
            ]
        )
        lisp = r"""
(progn
  (dolist (pair '(("date '2014-05-28'" . "DATE")
                  ("timestamp '2014-05-28 12:22:35.614298'" . "TIMESTAMP")
                  ("timestamptz '2014-05-28 12:22:35-04'" . "TIMESTAMPTZ")
                  ("timestamp with time zone '2014-05-28 12:22:35-04'" . "TIMESTAMPTZ")
                  ("timestamp(6) without time zone '2014-05-28 12:22:35'" . "TIMESTAMP")
                  ("time '12:34:56'" . "TIME")
                  ("timetz '12:34:56+02'" . "TIMETZ")
                  ("time(3) with time zone '12:34:56+02'" . "TIMETZ")
                  ("interval '1 day'" . "INTERVAL")
                  ("text 'abc'" . "TEXT")
                  ("char(20) 'abc'" . "TEXT")
                  ("varchar(10) 'abc'" . "VARCHAR")
                  ("character varying(10) 'abc'" . "CHARACTER VARYING")
                  ("double precision '1.5'" . "DOUBLE PRECISION")
                  ("name 'col'" . "NAME")))
    (let ((e (asql.sql:parse-expr-string (car pair))))
      (assert (asql.sql:cast-expr-p e) () "not cast-expr: ~S -> ~S" (car pair) e)
      (assert (string= (asql.sql:cast-expr-type e) (cdr pair))
              () "type mismatch for ~S: got ~S want ~S"
              (car pair) (asql.sql:cast-expr-type e) (cdr pair))))
  ;; Function call form is NOT hijacked when no trailing string literal follows.
  (let ((f1 (asql.sql:parse-expr-string "date('2020-01-01')"))
        (f2 (asql.sql:parse-expr-string "char(65)")))
    (assert (asql.sql:func-expr-p f1))
    (assert (asql.sql:func-expr-p f2)))
  (princ "TYPED_LIT_AST_OK")
  (terpri))
"""
        r = _run_lisp(lisp, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("TYPED_LIT_AST_OK", r.stdout)

        with self._sq() as sq:
            _, _, err, _ = _q(sq, "SELECT date '2020-01-01'")
            self.assertEqual(err, "42601")

    def test_serial_rename_column_preserves_progress_across_rollback(self) -> None:
        lisp = r"""
(let ((db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE rt (id SERIAL PRIMARY KEY, v TEXT);")
  (asql.exec:execute-sql db "INSERT INTO rt (v) VALUES ('one');")
  ;; 1. Consume id=2, RENAME COLUMN id TO id2, then ROLLBACK -> next INSERT must get 3.
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "INSERT INTO rt (v) VALUES ('two');")
  (asql.exec:execute-sql db "ALTER TABLE rt RENAME COLUMN id TO id2;")
  (asql.exec:execute-sql db "ROLLBACK;")
  (asql.exec:execute-sql db "INSERT INTO rt (v) VALUES ('three');")
  (let ((rows (asql.exec:result-rows
               (asql.exec:execute-sql db "SELECT id, v FROM rt ORDER BY id;"))))
    (unless (equal rows '((1 "one") (3 "three")))
      (error "ROLLBACK after RENAME COLUMN lost serial progress: ~S" rows)))

  ;; 2. Nested SAVEPOINT + INSERT + RENAME COLUMN + ROLLBACK TO sp.
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "INSERT INTO rt (v) VALUES ('four');")
  (asql.exec:execute-sql db "SAVEPOINT sp;")
  (asql.exec:execute-sql db "INSERT INTO rt (v) VALUES ('five');")
  (asql.exec:execute-sql db "ALTER TABLE rt RENAME COLUMN id TO id_sp;")
  (asql.exec:execute-sql db "ROLLBACK TO sp;")
  (asql.exec:execute-sql db "INSERT INTO rt (v) VALUES ('six');")
  (asql.exec:execute-sql db "COMMIT;")
  (let ((rows (asql.exec:result-rows
               (asql.exec:execute-sql db "SELECT id, v FROM rt ORDER BY id;"))))
    (unless (equal rows '((1 "one") (3 "three") (4 "four") (6 "six")))
      (error "ROLLBACK TO after RENAME COLUMN lost serial progress: ~S" rows)))

  ;; 3. RENAME old->old2 + ADD new col named old + simulate counter on new col + ROLLBACK must not leak.
  (asql.exec:execute-sql db "CREATE TABLE rt2 (pk INT PRIMARY KEY, id SERIAL, v TEXT);")
  (asql.exec:execute-sql db "INSERT INTO rt2 (pk, v) VALUES (1, 'first');")
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "INSERT INTO rt2 (pk, v) VALUES (2, 'second');")
  (asql.exec:execute-sql db "ALTER TABLE rt2 RENAME COLUMN id TO id_old;")
  (asql.exec:execute-sql db "ALTER TABLE rt2 ADD COLUMN id INTEGER;")
  (let ((tbl (asql.exec::find-table db "rt2")))
    (push (cons "id" 99) (asql.exec::asql-table-serial-seqs tbl)))
  (asql.exec:execute-sql db "ROLLBACK;")
  (asql.exec:execute-sql db "INSERT INTO rt2 (pk, v) VALUES (4, 'after');")
  (let ((rows (asql.exec:result-rows
               (asql.exec:execute-sql db "SELECT pk, id, v FROM rt2 ORDER BY pk;"))))
    (unless (equal rows '((1 1 "first") (4 3 "after")))
      (error "RENAME+ADD+ROLLBACK corrupted serial progress: ~S" rows)))

  ;; 4. Committed RENAME COLUMN keeps counter under new name and clears retired state.
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "ALTER TABLE rt2 RENAME COLUMN id TO id_final;")
  (asql.exec:execute-sql db "COMMIT;")
  (asql.exec:execute-sql db "INSERT INTO rt2 (pk, v) VALUES (5, 'committed');")
  (let* ((tbl (asql.exec::find-table db "rt2"))
         (rows (asql.exec:result-rows
                (asql.exec:execute-sql db "SELECT pk, id_final, v FROM rt2 ORDER BY pk;"))))
    (unless (equal rows '((1 1 "first") (4 3 "after") (5 4 "committed")))
      (error "committed RENAME COLUMN failed to continue serial: ~S" rows))
    (when (or (asql.exec::asql-table-serial-seqs-retired tbl)
              (asql.exec::asql-table-serial-col-gens tbl))
      (error "retired serial state leaked past COMMIT")))
  (princ "SERIAL_RENAME_RB_OK")
  (terpri))
"""
        r = _run_lisp(lisp, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("SERIAL_RENAME_RB_OK", r.stdout)

        # Also verify detached pgwire session rollback propagates serial progress across RENAME.
        with self._pair() as (_pg_c, c1):
            _, _, err, msg = _q(c1, "CREATE TABLE s73_ser (id SERIAL PRIMARY KEY, v TEXT);")
            self.assertIsNone(err, msg)
            _, _, err, msg = _q(c1, "INSERT INTO s73_ser (v) VALUES ('one');")
            self.assertIsNone(err, msg)
            for stmt in (
                "BEGIN;",
                "INSERT INTO s73_ser (v) VALUES ('two');",
                "ALTER TABLE s73_ser RENAME COLUMN id TO id2;",
                "ROLLBACK;",
            ):
                _, _, err, msg = _q(c1, stmt)
                self.assertIsNone(err, f"{stmt}: {msg}")
            c2 = pg_oracle.PgWireClient(
                pg_oracle.PG_DEFAULT_HOST,
                self.art_pg_port,
                user=pg_oracle.PG_DEFAULT_USER,
                database=pg_oracle.PG_DEFAULT_DB,
            )
            try:
                _, _, err, msg = _q(c2, "INSERT INTO s73_ser (v) VALUES ('three');")
                self.assertIsNone(err, msg)
                _, rows, err, msg = _q(c2, "SELECT id, v FROM s73_ser ORDER BY id;")
                self.assertIsNone(err, msg)
                self.assertEqual(rows, [["1", "one"], ["3", "three"]])
            finally:
                c2.close()

    def test_ddl_set_timezone_drop_deferrable_and_match(self) -> None:
        self._assert_pg_parity(
            [
                "BEGIN",
                "SET LOCAL TIME ZONE 10.5",
                "SET LOCAL TIME ZONE -8",
                "SET TIME ZONE DEFAULT",
                "COMMIT",
                "CREATE TABLE s73_uniq_def (i int UNIQUE DEFERRABLE, t text)",
                "INSERT INTO s73_uniq_def VALUES (0, 'one'), (1, 'two')",
                "UPDATE s73_uniq_def SET i = i + 1",
                "SELECT i, t FROM s73_uniq_def ORDER BY i",
                "DROP TABLE s73_uniq_def RESTRICT",
                "CREATE TABLE s73_uniq_tbl (i int, UNIQUE (i) DEFERRABLE INITIALLY IMMEDIATE)",
                "DROP TABLE s73_uniq_tbl CASCADE",
                "CREATE TABLE s73_pknn (id int PRIMARY KEY NOT NULL, x int UNIQUE NOT NULL)",
                "DROP TABLE s73_pknn",
            ]
        )
        # INITIALLY DEFERRED on UNIQUE must refuse with 0A000 (not silent immediate).
        with self._pair() as (_pg_c, art_c):
            _, _, err, _ = _q(
                art_c,
                "CREATE TABLE s73_bad_def (i int UNIQUE DEFERRABLE INITIALLY DEFERRED)",
            )
            self.assertEqual(err, "0A000")

        # Verify parse-fk-match-type helper and MATCH FULL/SIMPLE/PARTIAL/error handling.
        lisp = r"""
(progn
  (let ((st1 (asql.sql:parse-sql "CREATE TABLE c1 (a INT REFERENCES p(a) MATCH FULL)"))
        (st2 (asql.sql:parse-sql "CREATE TABLE c2 (a INT REFERENCES p(a) MATCH SIMPLE)"))
        (st3 (asql.sql:parse-sql "CREATE TABLE c3 (a INT REFERENCES p(a) MATCH PARTIAL)")))
    (assert (asql.sql:stmt-create-table-p st1))
    (assert (asql.sql:stmt-create-table-p st2))
    (assert (asql.sql:stmt-create-table-p st3)))
  (let ((failed nil))
    (handler-case
        (asql.sql:parse-sql "CREATE TABLE c4 (a INT REFERENCES p(a) MATCH BOGUS)")
      (asql.util:sql-syntax-error () (setq failed t)))
    (assert failed))
  (princ "FK_MATCH_PARSE_OK")
  (terpri))
"""
        r = _run_lisp(lisp, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("FK_MATCH_PARSE_OK", r.stdout)

    def test_update_multi_column_set_parity(self) -> None:
        setup = [
            "CREATE TABLE s73_upd (a int DEFAULT 99, b int, c text)",
            "INSERT INTO s73_upd VALUES (10, 20, 'foo'), (11, 21, 'bar')",
        ]
        self._assert_pg_parity(
            setup
            + [
                "UPDATE s73_upd SET (c, b, a) = ('bugle', b + 11, DEFAULT) WHERE c = 'foo'",
                "SELECT a, b, c FROM s73_upd ORDER BY a, b",
                "UPDATE s73_upd SET (c, b) = ROW('car', a + b), a = a + 1 WHERE a = 11",
                "SELECT a, b, c FROM s73_upd ORDER BY a, b",
                "UPDATE s73_upd SET (c, b) = ('dup', 1), b = 2 WHERE a = 12",
                "UPDATE s73_upd SET (a, b) = (1)",
                "UPDATE s73_upd SET (a, b) = ROW(1)",
            ]
        )


if __name__ == "__main__":
    unittest.main()
