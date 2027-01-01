#!/usr/bin/env python3
"""Tests for Slice S61: PG DEFAULT in INSERT/UPDATE, RETURNING subquery validation,
PG SERIAL defaults, and correlated EXISTS SELECT-list validation (42703)."""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from contextlib import contextmanager

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _start_server(db_path: str, dialect: str) -> tuple[subprocess.Popen[bytes], int]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_MODE"] = "server"
    env["ASQL_DIALECT"] = dialect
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
    deadline = time.monotonic() + 30.0
    assert proc.stdout is not None and proc.stderr is not None
    while time.monotonic() < deadline:
        line = proc.stdout.readline()
        if not line:
            err = proc.stderr.read().decode("utf-8", "replace")
            raise RuntimeError(f"arterial server exited early: {err}")
        text = line.decode("utf-8", "replace").strip()
        if text.startswith("READY "):
            return proc, int(text.split()[1])
    proc.terminate()
    raise RuntimeError("timed out waiting for arterial server READY")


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


def _q(
    client: pg_oracle.PgWireClient, sql: str
) -> tuple[list[str] | None, list[list[str | None]], str | None]:
    res = client.simple_query(sql)
    if res["sqlstate"]:
        return None, [], res["sqlstate"]
    return res["columns"], res["rows"], None


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable",
)
class TestPgReturningDefault(unittest.TestCase):
    pg_proc: subprocess.Popen[bytes] | None = None
    pg_port: int = 0
    sq_proc: subprocess.Popen[bytes] | None = None
    sq_port: int = 0
    tmpdir: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        cls.tmpdir = tempfile.mkdtemp(prefix="asql-s61-")
        cls.pg_proc, cls.pg_port = _start_server(
            os.path.join(cls.tmpdir, "pg.db"), "pg"
        )
        cls.sq_proc, cls.sq_port = _start_server(
            os.path.join(cls.tmpdir, "sq.db"), "sqlite"
        )

    @classmethod
    def tearDownClass(cls) -> None:
        for proc in (cls.pg_proc, cls.sq_proc):
            if proc is not None:
                _stop_server(proc)
        cls.pg_proc = None
        cls.sq_proc = None
        if cls.tmpdir:
            shutil.rmtree(cls.tmpdir, ignore_errors=True)
            cls.tmpdir = ""

    @contextmanager
    def _pg(self):
        c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield c
        finally:
            c.close()

    @contextmanager
    def _sq(self):
        c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.sq_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield c
        finally:
            c.close()

    def test_insert_values_default_literal_expr_serial_null(self) -> None:
        with self._pg() as c:
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE s61_ins ("
                "id serial, "
                "label text, "
                "n int DEFAULT 42, "
                "tag text DEFAULT upper('def')"
                ");",
            )
            self.assertIsNone(err)

            cols, rows, err = _q(
                c,
                "INSERT INTO s61_ins (id, label, n, tag) VALUES "
                "(DEFAULT, DEFAULT, DEFAULT, DEFAULT), "
                "(DEFAULT, 'More', 11, DEFAULT), "
                "(100, upper('more'), 7+9, 'custom') "
                "RETURNING *, id + n AS sum;",
            )
            self.assertIsNone(err)
            self.assertEqual(cols, ["id", "label", "n", "tag", "sum"])
            self.assertEqual(
                rows,
                [
                    ["1", None, "42", "DEF", "43"],
                    ["2", "More", "11", "DEF", "13"],
                    ["100", "MORE", "16", "custom", "116"],
                ],
            )

            # Explicit id=100 must not advance the serial sequence past 2.
            cols, rows, err = _q(
                c,
                "INSERT INTO s61_ins (label, n) VALUES ('after', DEFAULT) "
                "RETURNING id, label, n, tag;",
            )
            self.assertIsNone(err)
            self.assertEqual(cols, ["id", "label", "n", "tag"])
            self.assertEqual(rows, [["3", "after", "42", "DEF"]])

            # SERIAL implies NOT NULL in PG mode: explicit NULL must fail 23502.
            _, _, err = _q(c, "INSERT INTO s61_ins (id, label) VALUES (NULL, 'bad');")
            self.assertEqual(err, "23502")

            # DEFAULT VALUES also advances serial and applies defaults.
            cols, rows, err = _q(c, "INSERT INTO s61_ins DEFAULT VALUES RETURNING *;")
            self.assertIsNone(err)
            self.assertEqual(rows, [["4", None, "42", "DEF"]])

            # Multiple independent SERIAL columns in one table.
            _, _, err = _q(c, "CREATE TEMP TABLE s61_two_ser (a serial, b serial, v text);")
            self.assertIsNone(err)
            _, rows, err = _q(
                c,
                "INSERT INTO s61_two_ser (a, v) VALUES (50, 'x'), (DEFAULT, 'y') "
                "RETURNING a, b, v;",
            )
            self.assertIsNone(err)
            self.assertEqual(rows, [["50", "1", "x"], ["1", "2", "y"]])

            # DEFAULT inside an expression is rejected with 42601.
            _, _, err = _q(c, "INSERT INTO s61_ins (n) VALUES (DEFAULT + 1);")
            self.assertEqual(err, "42601")

    def test_update_set_default_and_returning_star_and_labels(self) -> None:
        with self._pg() as c:
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE s61_foo (f1 serial, f2 text, f3 int default 42);",
            )
            self.assertIsNone(err)
            cols, rows, err = _q(
                c,
                "INSERT INTO s61_foo (f2, f3) VALUES "
                "('test', DEFAULT), ('More', 11), (upper('more'), 7+9) "
                "RETURNING *, f1+f3 AS sum;",
            )
            self.assertIsNone(err)
            self.assertEqual(cols, ["f1", "f2", "f3", "sum"])
            self.assertEqual(
                rows,
                [
                    ["1", "test", "42", "43"],
                    ["2", "More", "11", "13"],
                    ["3", "MORE", "16", "19"],
                ],
            )

            # UPDATE SET col = DEFAULT with RETURNING foo.* and computed expr.
            cols, rows, err = _q(
                c,
                "UPDATE s61_foo SET f2 = lower(f2), f3 = DEFAULT "
                "RETURNING s61_foo.*, f1+f3 AS sum13;",
            )
            self.assertIsNone(err)
            self.assertEqual(cols, ["f1", "f2", "f3", "sum13"])
            self.assertEqual(
                rows,
                [
                    ["1", "test", "42", "43"],
                    ["2", "more", "42", "44"],
                    ["3", "more", "42", "45"],
                ],
            )

            # DELETE RETURNING with lowercase function label.
            cols, rows, err = _q(
                c,
                "DELETE FROM s61_foo WHERE f1 > 2 RETURNING f3, f2, f1, least(f1,f3);",
            )
            self.assertIsNone(err)
            self.assertEqual(cols, ["f3", "f2", "f1", "least"])
            self.assertEqual(rows, [["42", "more", "3", "3"]])

            # UPDATE SET serial_col = DEFAULT advances sequence; no-default col -> NULL.
            cols, rows, err = _q(
                c,
                "UPDATE s61_foo SET f1 = DEFAULT, f2 = DEFAULT WHERE f1 = 1 "
                "RETURNING f1, f2, f3;",
            )
            self.assertIsNone(err)
            self.assertEqual(rows, [["4", None, "42"]])

            # DEFAULT in expression or parens in UPDATE SET -> 42601.
            _, _, err = _q(c, "UPDATE s61_foo SET f3 = DEFAULT + 1;")
            self.assertEqual(err, "42601")
            _, _, err = _q(c, "UPDATE s61_foo SET f3 = (DEFAULT);")
            self.assertEqual(err, "42601")

            # UPDATE SET col = DEFAULT on NOT NULL column with no default -> 23502.
            _, _, err = _q(c, "CREATE TEMP TABLE s61_nn (id int, req int NOT NULL);")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO s61_nn VALUES (1, 9);")
            self.assertIsNone(err)
            _, _, err = _q(c, "UPDATE s61_nn SET req = DEFAULT WHERE id = 1;")
            self.assertEqual(err, "23502")

            # ON CONFLICT DO UPDATE SET col = DEFAULT.
            _, _, err = _q(
                c, "CREATE TEMP TABLE s61_up (k int PRIMARY KEY, v int DEFAULT 77);"
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO s61_up VALUES (1, 5);")
            self.assertIsNone(err)
            cols, rows, err = _q(
                c,
                "INSERT INTO s61_up VALUES (1, 99) "
                "ON CONFLICT (k) DO UPDATE SET v = DEFAULT RETURNING k, v;",
            )
            self.assertIsNone(err)
            self.assertEqual(rows, [["1", "77"]])

    def test_returning_subquery_validation_on_zero_rows(self) -> None:
        with self._pg() as c:
            _, _, err = _q(
                c, "CREATE TEMP TABLE s61_r (f1 int, f2 text, f3 int default 42);"
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO s61_r VALUES (1, 'keep', 10);")
            self.assertIsNone(err)

            # 0 affected rows: missing table in IN / EXISTS / scalar / ANY subqueries -> 42P01.
            for sql in (
                "INSERT INTO s61_r SELECT f1+10, f2, f3+99 FROM s61_r WHERE f1 > 100 "
                "RETURNING *, f1+112 IN (SELECT q1 FROM no_such_int8) AS subplan, "
                "EXISTS(SELECT * FROM no_such_int4) AS initplan;",
                "UPDATE s61_r SET f3 = f3 * 2 WHERE f1 > 10 "
                "RETURNING *, f1+112 IN (SELECT q1 FROM no_such_int8) AS subplan, "
                "EXISTS(SELECT * FROM no_such_int4) AS initplan;",
                "DELETE FROM s61_r WHERE f1 > 10 "
                "RETURNING *, f1+112 IN (SELECT q1 FROM no_such_int8) AS subplan, "
                "EXISTS(SELECT * FROM no_such_int4) AS initplan;",
                "DELETE FROM s61_r WHERE f1 > 10 "
                "RETURNING (SELECT x FROM no_such_scalar);",
                "UPDATE s61_r SET f3 = 1 WHERE f1 > 10 "
                "RETURNING f1 = ANY (SELECT x FROM no_such_any);",
                "UPDATE s61_r SET f3 = 1 WHERE f1 > 10 "
                "RETURNING coalesce((SELECT x FROM no_such_nested), 0);",
            ):
                with self.subTest(sql=sql):
                    _, _, err = _q(c, sql)
                    self.assertEqual(err, "42P01")

            # Missing column in RETURNING subquery on 0 affected rows -> 42703.
            _, _, err = _q(c, "CREATE TEMP TABLE s61_ref (id int);")
            self.assertIsNone(err)
            _, _, err = _q(
                c,
                "UPDATE s61_r SET f3 = 1 WHERE f1 > 10 "
                "RETURNING EXISTS(SELECT r.badcol FROM s61_ref r WHERE r.id = s61_r.f1);",
            )
            self.assertEqual(err, "42703")

            # Validation must happen BEFORE mutation even when rows would match.
            _, _, err = _q(
                c,
                "INSERT INTO s61_r VALUES (2, 'bad', 20) "
                "RETURNING EXISTS(SELECT * FROM no_such_tbl);",
            )
            self.assertEqual(err, "42P01")
            _, _, err = _q(
                c,
                "UPDATE s61_r SET f3 = 999 WHERE f1 = 1 "
                "RETURNING EXISTS(SELECT * FROM no_such_tbl);",
            )
            self.assertEqual(err, "42P01")
            _, _, err = _q(
                c,
                "DELETE FROM s61_r WHERE f1 = 1 "
                "RETURNING EXISTS(SELECT * FROM no_such_tbl);",
            )
            self.assertEqual(err, "42P01")

            _, rows, err = _q(c, "SELECT f1, f2, f3 FROM s61_r;")
            self.assertIsNone(err)
            self.assertEqual(rows, [["1", "keep", "10"]])

    def test_corr_exists_select_list_validation(self) -> None:
        with self._pg() as c:
            for stmt in (
                "CREATE TEMP TABLE s61_a (id int);",
                "CREATE TEMP TABLE s61_s (id int, val text);",
                "INSERT INTO s61_a VALUES (1), (2);",
                "INSERT INTO s61_s VALUES (1, 'ok');",
            ):
                _, _, err = _q(c, stmt)
                self.assertIsNone(err)

            # Invalid column refs inside single-table correlated EXISTS -> 42703.
            for sql in (
                "SELECT a.id FROM s61_a a WHERE EXISTS (SELECT s.nonexistent FROM s61_s s WHERE s.id = a.id);",
                "SELECT a.id FROM s61_a a WHERE EXISTS (SELECT nonexistent FROM s61_s s WHERE s.id = a.id);",
                "SELECT a.id FROM s61_a a WHERE EXISTS (SELECT s.nonexistent + 1 FROM s61_s s WHERE s.id = a.id);",
                "SELECT a.id FROM s61_a a WHERE EXISTS (SELECT s61_s.id FROM s61_s s WHERE s.id = a.id);",
            ):
                with self.subTest(sql=sql):
                    _, _, err = _q(c, sql)
                    self.assertEqual(err, "42703")

            # Valid single-table correlated EXISTS queries continue to work.
            for sql in (
                "SELECT a.id FROM s61_a a WHERE EXISTS (SELECT 1 FROM s61_s s WHERE s.id = a.id);",
                "SELECT a.id FROM s61_a a WHERE EXISTS (SELECT * FROM s61_s s WHERE s.id = a.id);",
                "SELECT a.id FROM s61_a a WHERE EXISTS (SELECT s.* FROM s61_s s WHERE s.id = a.id);",
                "SELECT a.id FROM s61_a a WHERE EXISTS (SELECT s.id FROM s61_s s WHERE s.id = a.id);",
                "SELECT a.id FROM s61_a a WHERE EXISTS (SELECT a.id FROM s61_s s WHERE s.id = a.id);",
            ):
                with self.subTest(sql=sql):
                    _, rows, err = _q(c, sql)
                    self.assertIsNone(err)
                    self.assertEqual(rows, [["1"]])

    def test_sqlite_dialect_rejects_default_in_values_and_set(self) -> None:
        with self._sq() as c:
            _, _, err = _q(c, "CREATE TABLE sq_t (a INT, b INT DEFAULT 42);")
            self.assertIsNone(err)

            _, _, err = _q(c, "INSERT INTO sq_t (a, b) VALUES (1, DEFAULT);")
            self.assertEqual(err, "42601")

            _, _, err = _q(c, "INSERT INTO sq_t (a) VALUES (1);")
            self.assertIsNone(err)

            _, _, err = _q(c, "UPDATE sq_t SET b = DEFAULT;")
            self.assertEqual(err, "42601")

            # SQLite's own DEFAULT VALUES remains intact.
            _, _, err = _q(c, "INSERT INTO sq_t DEFAULT VALUES;")
            self.assertIsNone(err)

            _, rows, err = _q(c, "SELECT a, b FROM sq_t ORDER BY a;")
            self.assertIsNone(err)
            self.assertEqual(rows, [[None, "42"], ["1", "42"]])


if __name__ == "__main__":
    unittest.main()
