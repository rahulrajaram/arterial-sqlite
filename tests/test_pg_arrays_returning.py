#!/usr/bin/env python3
"""Tests for Slice S59: PG arrays, ANY/ALL/SOME (array), array DDL checks, and RETURNING names."""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import time
import unittest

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


from contextlib import contextmanager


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
class TestPgArraysAndReturning(unittest.TestCase):
    pg_proc: subprocess.Popen[bytes] | None = None
    pg_port: int = 0
    sq_proc: subprocess.Popen[bytes] | None = None
    sq_port: int = 0
    tmpdir: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        cls.tmpdir = tempfile.mkdtemp(prefix="asql-s59-")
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

    def test_array_constructors_and_subqueries(self) -> None:
        with self._pg() as c:
            cols, rows, err = _q(c, "SELECT ARRAY[1,NULL,3]")
            self.assertIsNone(err)
            self.assertEqual(cols, ["array"])
            self.assertEqual(rows, [["{1,NULL,3}"]])

            cols, rows, err = _q(c, "SELECT ARRAY[ARRAY['hello'],ARRAY['world']]")
            self.assertIsNone(err)
            self.assertEqual(cols, ["array"])
            self.assertEqual(rows, [["{{hello},{world}}"]])

            cols, rows, err = _q(
                c,
                """SELECT ARRAY['{a}', 'b', 'NULL', NULL, '', 'a,b', 'a"b', 'a\\b']""",
            )
            self.assertIsNone(err)
            self.assertEqual(rows, [['{"{a}",b,"NULL",NULL,"","a,b","a\\"b","a\\\\b"}']])

            cols, rows, err = _q(c, "SELECT ARRAY[]::text[]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["{}"]])

            _, _, err = _q(c, "SELECT ARRAY[]")
            self.assertEqual(err, "42P18")

            _, _, err = _q(c, "CREATE TEMP TABLE arr_f (f2 float8)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO arr_f VALUES (1.26),(1.15),(1.32),(1.30)")
            self.assertIsNone(err)
            cols, rows, err = _q(c, "SELECT ARRAY(SELECT f2 FROM arr_f ORDER BY f2)")
            self.assertIsNone(err)
            self.assertEqual(cols, ["array"])
            self.assertEqual(rows, [["{1.15,1.26,1.3,1.32}"]])

            cols, rows, err = _q(c, "SELECT ARRAY(SELECT 1 WHERE false)")
            self.assertIsNone(err)
            self.assertEqual(rows, [["{}"]])

            cols, rows, err = _q(
                c, "SELECT ARRAY(SELECT ARRAY[i, i/2] FROM generate_series(1,3) i)"
            )
            self.assertIsNone(err)
            self.assertEqual(rows, [["{{1,0},{2,1},{3,1}}"]])

            _, _, err = _q(c, "SELECT ARRAY(SELECT 1, 2)")
            self.assertEqual(err, "42601")

    def test_array_concat(self) -> None:
        cases = [
            ("SELECT ARRAY[1,2] || 3", [["{1,2,3}"]]),
            ("SELECT 0 || ARRAY[1,2]", [["{0,1,2}"]]),
            ("SELECT ARRAY[1,2] || ARRAY[3,4]", [["{1,2,3,4}"]]),
            ("SELECT ARRAY[0,0] || ARRAY[1,1] || ARRAY[2,2]", [["{0,0,1,1,2,2}"]]),
            ("SELECT 0 || ARRAY[1,2] || 3", [["{0,1,2,3}"]]),
            ("SELECT ARRAY[1.1] || ARRAY[2,3,4]", [["{1.1,2,3,4}"]]),
            ("SELECT ARRAY[1,2] || NULL::int", [["{1,2,NULL}"]]),
            ("SELECT NULL::int || ARRAY[1,2]", [["{NULL,1,2}"]]),
            ("SELECT ARRAY[1,2] || NULL::int[]", [["{1,2}"]]),
            ("SELECT ARRAY[1,2] || '{}'::int[]", [["{1,2}"]]),
            ("SELECT '{}'::int[] || 1", [["{1}"]]),
        ]
        with self._pg() as c:
            for sql, expected in cases:
                with self.subTest(sql=sql):
                    _, rows, err = _q(c, sql)
                    self.assertIsNone(err)
                    self.assertEqual(rows, expected)

    def test_array_1d_casts_and_malformed_literals(self) -> None:
        valid = [
            ("SELECT '{1,null,3}'::int[]", [["{1,NULL,3}"]]),
            ("SELECT '{}'::text[]", [["{}"]]),
            ("SELECT ARRAY[1,2,3]::text[]::int[]::float8[]", [["{1,2,3}"]]),
            ("SELECT '{null,n\\ull,\"null\"}'::text[]", [['{NULL,"null","null"}']]),
            ("SELECT '{ ab\\c , \"ab\\\"c\" }'::text[]", [['{abc,"ab\\"c"}']]),
        ]
        invalid = [
            "SELECT '{\"a\"b}'::text[]",
            "SELECT '{a\"b\"}'::text[]",
            "SELECT '{\"a\"\"b\"}'::text[]",
            "SELECT '{}}'::text[]",
            "SELECT '{ }}'::text[]",
            "SELECT '}{'::text[]",
            "SELECT '{foo,,bar}'::text[]",
            "SELECT '{1,}'::text[]",
            "SELECT '{1,abc}'::int[]",
        ]
        with self._pg() as c:
            for sql, expected in valid:
                with self.subTest(sql=sql):
                    _, rows, err = _q(c, sql)
                    self.assertIsNone(err)
                    self.assertEqual(rows, expected)
            for sql in invalid:
                with self.subTest(sql=sql):
                    _, _, err = _q(c, sql)
                    self.assertEqual(err, "22P02")

    def test_scalar_op_any_all_array(self) -> None:
        cases = [
            ("SELECT 33 = ANY ('{1,2,3}')", [["f"]]),
            ("SELECT 33 = ANY ('{1,2,33}')", [["t"]]),
            ("SELECT 33 = SOME ('{1,2,33}')", [["t"]]),
            ("SELECT 33 = ALL ('{1,2,33}')", [["f"]]),
            ("SELECT 33 >= ALL ('{1,2,33}')", [["t"]]),
            ("SELECT NULL::int >= ALL ('{1,2,33}')", [[None]]),
            ("SELECT NULL::int >= ALL ('{}')", [["t"]]),
            ("SELECT NULL::int >= ANY ('{}')", [["f"]]),
            ("SELECT 33.4 = ANY (ARRAY[1,2,3])", [["f"]]),
            ("SELECT 33.4 > ALL (ARRAY[1,2,3])", [["t"]]),
            ("SELECT 33 = ANY (NULL::int[])", [[None]]),
            ("SELECT 33 = ANY (NULL)", [[None]]),
            ("SELECT NULL::int = ANY ('{1,2,3}')", [[None]]),
            ("SELECT 33 = ANY ('{1,null,3}')", [[None]]),
            ("SELECT 33 = ANY ('{1,null,33}')", [["t"]]),
            ("SELECT 33 = ALL (NULL::int[])", [[None]]),
            ("SELECT NULL::int = ALL ('{1,2,3}')", [[None]]),
            ("SELECT 33 = ALL ('{1,null,3}')", [["f"]]),
            ("SELECT 33 = ALL ('{33,null,33}')", [[None]]),
            (
                "SELECT -1 != ALL(ARRAY(SELECT NULLIF(g.i, 900) FROM generate_series(1,1000) g(i)))",
                [[None]],
            ),
            ("SELECT 'foo' LIKE ANY (ARRAY['%a', '%o'])", [["t"]]),
            ("SELECT 'foo' LIKE ANY (ARRAY['%a', '%b'])", [["f"]]),
            ("SELECT 'foo' LIKE ALL (ARRAY['f%', '%o'])", [["t"]]),
            ("SELECT 'foo' LIKE ALL (ARRAY['f%', '%b'])", [["f"]]),
            ("SELECT 'foo' NOT LIKE ANY (ARRAY['%a', '%b'])", [["t"]]),
            ("SELECT 'foo' NOT LIKE ALL (ARRAY['%a', '%o'])", [["f"]]),
            ("SELECT 'foo' ILIKE ANY (ARRAY['%A', '%O'])", [["t"]]),
            ("SELECT 'foo' ILIKE ALL (ARRAY['F%', '%O'])", [["t"]]),
            ("SELECT 'a' ~ ANY ('{b,a}')", [["t"]]),
            ("SELECT 'a' ~ ALL ('{a,ab}')", [["f"]]),
            ("SELECT 'a' !~ ALL ('{b,c}')", [["t"]]),
            ("SELECT 'a' ~* ANY ('{B,A}')", [["t"]]),
        ]
        errors = [
            ("SELECT 33 * ANY ('{1,2,3}')", "42809"),
            ("SELECT 33 * ANY (44)", "42809"),
            ("SELECT 33 = ANY (44)", "42809"),
            ("SELECT 33 * ANY (ARRAY[1,2,3])", "42809"),
            ("SELECT 33 * ANY (NULL::int[])", "42809"),
            ("SELECT 33 * ANY (NULL)", "42809"),
            ("SELECT 33 * ANY ('not_an_array')", "42809"),
            ("SELECT 33 = ANY ('not_an_array')", "22P02"),
        ]
        with self._pg() as c:
            for sql, expected in cases:
                with self.subTest(sql=sql):
                    cols, rows, err = _q(c, sql)
                    self.assertIsNone(err)
                    self.assertEqual(cols, ["?column?"])
                    self.assertEqual(rows, expected)
            for sql, expected_err in errors:
                with self.subTest(sql=sql):
                    _, _, err = _q(c, sql)
                    self.assertEqual(err, expected_err)

    def test_array_comparison_and_ddl_type_checks(self) -> None:
        with self._pg() as c:
            _, _, err = _q(c, "CREATE TEMP TABLE arr_tbl (f1 int[])")
            self.assertIsNone(err)
            for v in ("{1,2,3}", "{1,2}", "{2,3,4}", "{1,5,3}", "{1,2,10}"):
                _, _, err = _q(c, f"INSERT INTO arr_tbl VALUES ('{v}')")
                self.assertIsNone(err)

            _, rows, err = _q(
                c, "SELECT f1 FROM arr_tbl WHERE f1 > '{1,2,3}' AND f1 <= '{1,5,3}'"
            )
            self.assertIsNone(err)
            self.assertEqual(sorted(rows), [["{1,2,10}"], ["{1,5,3}"]])

            _, rows, err = _q(
                c, "SELECT f1 FROM arr_tbl WHERE f1 >= '{1,2,3}' AND f1 < '{1,5,3}'"
            )
            self.assertIsNone(err)
            self.assertEqual(sorted(rows), [["{1,2,10}"], ["{1,2,3}"]])

            _, rows, err = _q(c, "SELECT '{1,NULL}'::int[] > '{1,2}'::int[]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["t"]])

            _, rows, err = _q(c, "SELECT '{1,NULL}'::int[] = '{1,NULL}'::int[]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["t"]])

            # Unknown array element type fails with 42704 and relation is not created.
            _, _, err = _q(c, "CREATE TEMP TABLE t1 (f1 int8_tbl[])")
            self.assertEqual(err, "42704")
            _, _, err = _q(c, "SELECT * FROM t1")
            self.assertEqual(err, "42P01")

            # Existing table composite array type is allowed.
            _, _, err = _q(c, "CREATE TABLE parent_t (id int)")
            self.assertIsNone(err)
            _, _, err = _q(c, "CREATE TABLE child_t (refs parent_t[])")
            self.assertIsNone(err)

    def test_returning_func_column_name_and_sqlite_preservation(self) -> None:
        with self._pg() as c:
            _, _, err = _q(c, "CREATE TEMP TABLE foo (f1 int, f2 text, f3 int)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO foo VALUES (3, 'more', 42)")
            self.assertIsNone(err)
            cols, rows, err = _q(
                c, "DELETE FROM foo WHERE f1 > 2 RETURNING f3, f2, f1, least(f1,f3)"
            )
            self.assertIsNone(err)
            self.assertEqual(cols, ["f3", "f2", "f1", "least"])
            self.assertEqual(rows, [["42", "more", "3", "3"]])

        with self._sq() as c:
            _, rows, err = _q(c, "SELECT '{1,2}' || '3'")
            self.assertIsNone(err)
            self.assertEqual(rows, [["{1,2}3"]])

            _, _, err = _q(c, "CREATE TABLE sq_ret (f1 int, f3 int)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO sq_ret VALUES (3, 42)")
            self.assertIsNone(err)
            cols, rows, err = _q(
                c, "DELETE FROM sq_ret WHERE f1 > 2 RETURNING f1, f3, min(f1, f3)"
            )
            self.assertIsNone(err)
            self.assertEqual(cols, ["f1", "f3", "min(f1, f3)"])
            self.assertEqual(rows, [["3", "42", "3"]])


if __name__ == "__main__":
    unittest.main()
