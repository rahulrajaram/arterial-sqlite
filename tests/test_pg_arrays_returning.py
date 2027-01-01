#!/usr/bin/env python3
"""Tests for Slice S59: PG arrays, ANY/ALL/SOME (array), array DDL checks, and RETURNING names."""

from __future__ import annotations

import os
import pathlib
import selectors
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
    os.set_blocking(proc.stdout.fileno(), False)
    os.set_blocking(proc.stderr.fileno(), False)
    sel = selectors.DefaultSelector()
    sel.register(proc.stdout, selectors.EVENT_READ, "stdout")
    sel.register(proc.stderr, selectors.EVENT_READ, "stderr")
    stdout_buf = bytearray()
    stderr_buf = bytearray()
    try:
        while time.monotonic() < deadline:
            remaining = max(0.0, deadline - time.monotonic())
            events = sel.select(timeout=min(remaining, 0.25))
            if not events:
                if proc.poll() is not None:
                    break
                continue
            for key, _ in events:
                fd = key.fileobj.fileno()
                while True:
                    try:
                        chunk = os.read(fd, 4096)
                    except BlockingIOError:
                        break
                    if not chunk:
                        sel.unregister(key.fileobj)
                        break
                    if key.data == "stderr":
                        stderr_buf.extend(chunk)
                    else:
                        stdout_buf.extend(chunk)
            while b"\n" in stdout_buf:
                nl = stdout_buf.index(b"\n")
                line = bytes(stdout_buf[:nl])
                del stdout_buf[: nl + 1]
                text = line.decode("utf-8", "replace").strip()
                if text.startswith("READY "):
                    return proc, int(text.split()[1])
            if not sel.get_map():
                break
        # Drain any remaining stderr before stopping
        while True:
            try:
                chunk = os.read(proc.stderr.fileno(), 4096)
            except (BlockingIOError, OSError):
                break
            if not chunk:
                break
            stderr_buf.extend(chunk)
        err = stderr_buf.decode("utf-8", "replace")
        early = proc.poll() is not None
        _stop_server(proc)
        if early:
            raise RuntimeError(f"arterial server exited early: {err}")
        raise RuntimeError(f"timed out waiting for arterial server READY: {err}")
    except BaseException:
        _stop_server(proc)
        raise
    finally:
        sel.close()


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
        cls.pg_proc = None
        cls.sq_proc = None
        cls.tmpdir = tempfile.mkdtemp(prefix="asql-s59-")
        try:
            cls.pg_proc, cls.pg_port = _start_server(
                os.path.join(cls.tmpdir, "pg.db"), "pg"
            )
            cls.sq_proc, cls.sq_port = _start_server(
                os.path.join(cls.tmpdir, "sq.db"), "sqlite"
            )
        except BaseException:
            cls.tearDownClass()
            raise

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

            # P1-10: non-SELECT subquery ASTs inside ARRAY(...)
            cols, rows, err = _q(c, "SELECT ARRAY(SELECT 1 UNION ALL SELECT 2)")
            self.assertIsNone(err)
            self.assertEqual(cols, ["array"])
            self.assertEqual(rows, [["{1,2}"]])

            cols, rows, err = _q(
                c, "SELECT ARRAY(WITH q AS (SELECT 1 AS x) SELECT x FROM q)"
            )
            self.assertIsNone(err)
            self.assertEqual(cols, ["array"])
            self.assertEqual(rows, [["{1}"]])

            cols, rows, err = _q(c, "SELECT ARRAY(VALUES (1), (2))")
            self.assertIsNone(err)
            self.assertEqual(cols, ["array"])
            self.assertEqual(rows, [["{1,2}"]])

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
            # P1-08: NULL/unknown literal rules for array concat
            ("SELECT ARRAY[1] || NULL", [["{1}"]]),
            ("SELECT NULL || ARRAY[1]", [["{1}"]]),
            ("SELECT NULL::int[] || NULL::int[]", [[None]]),
            ("SELECT ARRAY[1] || '{2,3}'", [["{1,2,3}"]]),
            ("SELECT '{2,3}' || ARRAY[1]", [["{2,3,1}"]]),
        ]
        errors = [
            ("SELECT ARRAY[1] || '2'", "22P02"),
            ("SELECT '2' || ARRAY[1]", "22P02"),
        ]
        with self._pg() as c:
            for sql, expected in cases:
                with self.subTest(sql=sql):
                    _, rows, err = _q(c, sql)
                    self.assertIsNone(err)
                    self.assertEqual(rows, expected)
            for sql, expected_err in errors:
                with self.subTest(sql=sql):
                    _, _, err = _q(c, sql)
                    self.assertEqual(err, expected_err)

    def test_array_1d_casts_and_malformed_literals(self) -> None:
        valid = [
            ("SELECT '{1,null,3}'::int[]", [["{1,NULL,3}"]]),
            ("SELECT '{}'::text[]", [["{}"]]),
            ("SELECT ARRAY[1,2,3]::text[]::int[]::float8[]", [["{1,2,3}"]]),
            ("SELECT '{null,n\\ull,\"null\"}'::text[]", [['{NULL,"null","null"}']]),
            ("SELECT '{ ab\\c , \"ab\\\"c\" }'::text[]", [['{abc,"ab\\"c"}']]),
            # P1-12: non-finite float8[] formatting and comparison
            ("SELECT '{Infinity,-Infinity,NaN}'::float8[]", [["{Infinity,-Infinity,NaN}"]]),
            (
                "SELECT '{Infinity,-Infinity,NaN}'::float8[] = '{Infinity,-Infinity,NaN}'::float8[]",
                [["t"]],
            ),
            ("SELECT '{NaN}'::float8[] > '{Infinity}'::float8[]", [["t"]]),
            # P1-09: exact numeric[] formatting and comparison beyond IEEE-754 double precision
            ("SELECT '{1.20}'::numeric[]", [["{1.20}"]]),
            (
                "SELECT '{9007199254740993}'::numeric[] = '{9007199254740992}'::numeric[]",
                [["f"]],
            ),
            ("SELECT '{1.00}'::numeric[] = '{1.0}'::numeric[]", [["t"]]),
            ("SELECT '{1e20}'::numeric[] = '{100000000000000000000}'::numeric[]", [["t"]]),
            # P1-11: explicit [lb:ub]= bounds preserved and compared
            ("SELECT '[0:1]={1,2}'::int[]", [["[0:1]={1,2}"]]),
            ("SELECT '[1:2]={1,2}'::int[]", [["{1,2}"]]),
            ("SELECT '[0:1]={1,2}'::int[] = '{1,2}'::int[]", [["f"]]),
            ("SELECT '[0:1]={1,2}'::int[] = '[0:1]={1,2}'::int[]", [["t"]]),
            ("SELECT '[0:1]={1,2}'::int[] = '[1:2]={1,2}'::int[]", [["f"]]),
            ("SELECT '[1:2]={1,2}'::int[] = '{1,2}'::int[]", [["t"]]),
            ("SELECT '[0:1]={1,2}'::int[] < '{1,2}'::int[]", [["t"]]),
            ("SELECT '[2:3]={1,2}'::int[] > '{1,2}'::int[]", [["t"]]),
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
        bound_errors = [
            ("SELECT '[1:0]={}'::int[]", "2202E"),
            ("SELECT '[2147483646:2147483647]={1,2}'::int[]", "54000"),
            ("SELECT '[21474836488:21474836489]={1,2}'::int[]", "54000"),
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
            for sql, expected_err in bound_errors:
                with self.subTest(sql=sql):
                    _, _, err = _q(c, sql)
                    self.assertEqual(err, expected_err)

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
            # P1-07: bigint, float8, and bool ANY/ALL scalar coercion
            ("SELECT 2147483648::bigint = ANY ('{2147483648}'::bigint[])", [["t"]]),
            ("SELECT 1 = ANY ('{1.5,1}'::float8[])", [["t"]]),
            ("SELECT true = ANY (ARRAY[true,false])", [["t"]]),
            ("SELECT false = ANY (ARRAY[true,false])", [["t"]]),
            ("SELECT true = ANY ('{t,f}'::bool[])", [["t"]]),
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
            # P1-06: typed non-array scalar expressions raise 42809
            ("SELECT 1 = ANY ('{1}'::text)", "42809"),
            ("SELECT 1 = ANY (NULL::int)", "42809"),
            ("SELECT 'a' = ANY ('{a}'::text)", "42809"),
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

            # P1-05: inferred element types on ARRAY[...] constructors
            _, rows, err = _q(c, "SELECT ARRAY[2] < ARRAY[10]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["t"]])

            _, rows, err = _q(c, "SELECT ARRAY[10] > ARRAY[2]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["t"]])

            _, rows, err = _q(c, "SELECT ARRAY[2]::text[] < ARRAY[10]::text[]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["f"]])

            _, rows, err = _q(c, "SELECT ARRAY[1,2] < ARRAY[1,10]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["t"]])

            _, rows, err = _q(c, "SELECT ARRAY[2] = ARRAY[2.0]")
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

            # P2-06: RETURNING ARRAY[1] defaults to column name `array'
            cols, rows, err = _q(c, "INSERT INTO foo VALUES (4, 'arr', 9) RETURNING ARRAY[1]")
            self.assertIsNone(err)
            self.assertEqual(cols, ["array"])
            self.assertEqual(rows, [["{1}"]])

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
