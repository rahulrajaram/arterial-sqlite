#!/usr/bin/env python3
"""Tests for S65 PR #25 inline notes and b::text column label parity."""

from __future__ import annotations

from contextlib import contextmanager
import os
import pathlib
import selectors
import shutil
import socket
import struct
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


def _q(
    client: pg_oracle.PgWireClient, sql: str
) -> tuple[list[str] | None, list[list[str | None]], str | None, str | None]:
    res = client.simple_query(sql)
    if res["sqlstate"]:
        return None, [], res["sqlstate"], res.get("error_message")
    return res["columns"], res["rows"], None, None


def _describe_stmt_cols(port: int, sql: str) -> list[str]:
    client = pg_oracle.PgWireClient(
        pg_oracle.PG_DEFAULT_HOST,
        port,
        user=pg_oracle.PG_DEFAULT_USER,
        database=pg_oracle.PG_DEFAULT_DB,
    )
    try:
        name_bytes = b"s65_desc\x00"
        parse_payload = name_bytes + sql.encode("utf-8") + b"\x00" + struct.pack("!H", 0)
        client._send_msg(b"P", parse_payload)
        client._send_msg(b"D", b"S" + name_bytes)
        client._send_msg(b"S", b"")
        cols: list[str] = []
        while True:
            tag, payload = client._recv_msg()
            if tag == b"T":
                cols = pg_oracle._parse_row_description(payload)
            elif tag == b"E":
                fields = pg_oracle._parse_error_fields(payload)
                raise AssertionError(f"Describe failed: {fields}")
            elif tag == b"Z":
                break
        return cols
    finally:
        client.close()


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable",
)
class TestPgS65Pr25Notes(unittest.TestCase):
    pg_proc: subprocess.Popen[bytes] | None = None
    pg_port: int = 0
    sq_proc: subprocess.Popen[bytes] | None = None
    sq_port: int = 0
    tmpdir: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        cls.pg_proc = None
        cls.sq_proc = None
        cls.tmpdir = tempfile.mkdtemp(prefix="asql-s65-")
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

    def test_exp_and_ln_factorial_sign_checks(self) -> None:
        with self._pg() as c:
            _, _, err, msg = _q(c, "SELECT exp(-1000.0::float8)")
            self.assertEqual(err, "22003")
            self.assertIn("underflow", (msg or "").lower())

            _, _, err, msg = _q(c, "SELECT exp(1000.0::float8)")
            self.assertEqual(err, "22003")
            self.assertIn("overflow", (msg or "").lower())

            _, _, err, msg = _q(c, "SELECT ln(-1.0::float8)")
            self.assertEqual(err, "2201E")
            self.assertIn("negative", (msg or "").lower())

            _, _, err, msg = _q(c, "SELECT ln(0)")
            self.assertEqual(err, "2201E")
            self.assertIn("zero", (msg or "").lower())

        env = os.environ.copy()
        env.pop("ASQL_MODE", None)
        env["ASQL_ROOT"] = str(REPO_ROOT)
        env["ASQL_DIALECT"] = "pg"
        form = f"""
(load "{REPO_ROOT / 'load.lisp'}")
(let ((asql.util:*sql-dialect* :postgres)
      (f200 (asql.exec::%extra-pg-factorial '(200))))
  (dolist (case-spec
           (list (list "exp-neg" (lambda () (asql.exec::%extra-pg-exp (list (- f200)))) "22003" "underflow")
                 (list "exp-pos" (lambda () (asql.exec::%extra-pg-exp (list f200))) "22003" "overflow")
                 (list "ln-neg" (lambda () (asql.exec::%extra-pg-ln (list (- f200)))) "2201E" "negative")))
    (handler-case
        (progn (funcall (second case-spec))
               (error "expected error for ~A" (first case-spec)))
      (asql.util:sql-runtime-error (e)
        (assert (string= (asql.util:asql-error-code e) (third case-spec)))
        (assert (search (fourth case-spec) (string-downcase (asql.util:asql-error-message e)))))))
  (princ "FACTORIAL_EXP_LN_OK")
  (terpri))
"""
        res = subprocess.run(
            [DEFAULT_ARTERIAL, "eval", "-p", form],
            text=True,
            capture_output=True,
            cwd=str(REPO_ROOT),
            env=env,
            timeout=30,
        )
        self.assertEqual(res.returncode, 0, f"stdout={res.stdout}\nstderr={res.stderr}")
        self.assertIn("FACTORIAL_EXP_LN_OK", res.stdout)

    def test_ddl_array_whitespace_schema_and_temp_tables(self) -> None:
        with self._pg() as c:
            _, _, err, _ = _q(c, "CREATE TABLE s65_bad_ws (a int8_tbl[ ])")
            self.assertEqual(err, "42704")

            _, _, err, _ = _q(c, "CREATE TABLE s65_ok_ws (a int4[ ])")
            self.assertIsNone(err)

            _, _, err, _ = _q(c, "CREATE TABLE s65_pgcat (a pg_catalog.int4[], b pg_catalog.varchar(5)[])")
            self.assertIsNone(err)

            _, _, err, _ = _q(c, "CREATE TABLE s65_pgcat_bad (a pg_catalog.int8_tbl[])")
            self.assertEqual(err, "42704")

            _, _, err, _ = _q(c, "CREATE TABLE s65_bad_schema (a foo.int4[])")
            self.assertEqual(err, "42704")

            _, _, err, _ = _q(c, "CREATE TEMP TABLE s65_tmp_el (x int)")
            self.assertIsNone(err)

            _, _, err, _ = _q(c, "CREATE TABLE s65_uses_tmp1 (a s65_tmp_el[])")
            self.assertIsNone(err)

            _, _, err, _ = _q(c, "CREATE TABLE s65_uses_tmp2 (a pg_temp.s65_tmp_el[])")
            self.assertIsNone(err)

    def test_array_unary_plus_bounds_empty_and_quoted_braces(self) -> None:
        with self._pg() as c:
            _, rows, err, _ = _q(c, "SELECT ARRAY[+10] < ARRAY[+9]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["f"]])

            _, rows, err, _ = _q(c, "SELECT ARRAY[+2] < ARRAY[+10]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["t"]])

            for bad_lit in (
                "SELECT '[5]={1}'::int[]",
                "SELECT '[ 1 : 2 ]={1,2}'::int[]",
                "SELECT '[1:3]={}'::int[]",
                "SELECT '[1:1]={}'::int[]",
            ):
                with self.subTest(sql=bad_lit):
                    _, _, err, _ = _q(c, bad_lit)
                    self.assertEqual(err, "22P02")

            _, _, err, _ = _q(c, "SELECT '[1:0]={}'::int[]")
            self.assertEqual(err, "2202E")

            _, rows, err, _ = _q(c, "SELECT '[1:2] = {1,2}'::int[]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["{1,2}"]])

            _, rows, err, _ = _q(c, "SELECT ARRAY['a {b}'] < ARRAY['a']")
            self.assertIsNone(err)
            self.assertEqual(rows, [["f"]])

            _, rows, err, _ = _q(c, "SELECT '{\"a {b}\"}'::text[] < '{\"a\"}'::text[]")
            self.assertIsNone(err)
            self.assertEqual(rows, [["f"]])

    def test_quoted_array_ident_and_nested_empty_array(self) -> None:
        with self._pg() as c:
            _, _, err, _ = _q(c, 'CREATE TABLE s65_qarr ("array" int[])')
            self.assertIsNone(err)
            _, _, err, _ = _q(c, "INSERT INTO s65_qarr VALUES ('{10, 20}')")
            self.assertIsNone(err)
            _, rows, err, _ = _q(c, 'SELECT "array"[1] FROM s65_qarr')
            self.assertIsNone(err)
            self.assertNotEqual(rows, [["{1}"]])
            _, _, err, _ = _q(c, 'SELECT "no_such_array"[1] FROM s65_qarr')
            self.assertEqual(err, "42703")

            _, _, err, _ = _q(c, "SELECT ARRAY[ARRAY[]]")
            self.assertEqual(err, "42P18")

            _, _, err, _ = _q(c, "SELECT ARRAY[ARRAY[1,2], ARRAY[]]")
            self.assertEqual(err, "42P18")

    def test_array_concat_preserves_lower_bounds(self) -> None:
        cases = [
            ("SELECT '[0:1]={1,2}'::int[] || '{3,4}'::int[]", [["[0:3]={1,2,3,4}"]]),
            ("SELECT '{1,2}'::int[] || '[0:1]={3,4}'::int[]", [["{1,2,3,4}"]]),
            ("SELECT '[5:6]={1,2}'::int[] || 3", [["[5:7]={1,2,3}"]]),
            ("SELECT 0 || '[5:6]={1,2}'::int[]", [["[5:7]={0,1,2}"]]),
            ("SELECT '[0:1]={1,2}'::int[] || '{}'::int[]", [["[0:1]={1,2}"]]),
            ("SELECT '{}'::int[] || '[0:1]={1,2}'::int[]", [["[0:1]={1,2}"]]),
            ("SELECT '[0:1]={1,2}'::int[] || NULL::int[]", [["[0:1]={1,2}"]]),
            ("SELECT NULL::int[] || '[0:1]={1,2}'::int[]", [["[0:1]={1,2}"]]),
            ("SELECT '[-2:-1]={1,2}'::int[] || '[5:6]={3,4}'::int[]", [["[-2:1]={1,2,3,4}"]]),
            ("SELECT '[1:2]={1,2}'::int[] || '{3,4}'::int[]", [["{1,2,3,4}"]]),
        ]
        with self._pg() as c:
            for sql, expected in cases:
                with self.subTest(sql=sql):
                    _, rows, err, _ = _q(c, sql)
                    self.assertIsNone(err)
                    self.assertEqual(rows, expected)

    def test_like_ilike_regex_any_all_subquery(self) -> None:
        cases = [
            ("SELECT 'foo' LIKE ANY (SELECT '%o%')", [["t"]]),
            ("SELECT 'foo' LIKE ALL (SELECT '%o%')", [["t"]]),
            ("SELECT 'foo' ILIKE ANY (SELECT '%O%')", [["t"]]),
            ("SELECT 'foo' NOT LIKE ANY (SELECT '%x%')", [["t"]]),
            ("SELECT 'foo' NOT ILIKE ALL (SELECT '%X%')", [["t"]]),
            ("SELECT 'foo' LIKE ANY (VALUES ('%x%'), ('%o%'))", [["t"]]),
            ("SELECT 'foo' LIKE ANY (SELECT pat FROM (VALUES ('%x%'), (NULL)) v(pat))", [[None]]),
            ("SELECT 'foo' LIKE ANY (SELECT pat FROM (VALUES ('%x%')) v(pat) WHERE false)", [["f"]]),
            ("SELECT 'foo' LIKE ALL (SELECT pat FROM (VALUES ('%x%')) v(pat) WHERE false)", [["t"]]),
            ("SELECT 'foo' ~ ANY (SELECT 'o')", [["t"]]),
            ("SELECT 'foo' LIKE ANY ((SELECT ARRAY['%x%', '%o%']))", [["t"]]),
        ]
        with self._pg() as c:
            for sql, expected in cases:
                with self.subTest(sql=sql):
                    cols, rows, err, _ = _q(c, sql)
                    self.assertIsNone(err)
                    self.assertEqual(cols, ["?column?"])
                    self.assertEqual(rows, expected)
            _, _, err, _ = _q(c, "SELECT 'foo' LIKE ANY (SELECT '%o%', '%a%')")
            self.assertEqual(err, "42601")

    def test_cast_column_labels_and_describe(self) -> None:
        with self._pg() as c:
            _, _, err, _ = _q(c, "CREATE TABLE s65_b (b bool, n int)")
            self.assertIsNone(err)
            _, _, err, _ = _q(c, "INSERT INTO s65_b VALUES (true, 1)")
            self.assertIsNone(err)

            cases = [
                ("SELECT b::text FROM s65_b", ["b"], [["true"]]),
                ("SELECT t.b::text FROM s65_b t", ["b"], [["true"]]),
                ("SELECT CAST(b AS text) FROM s65_b", ["b"], [["true"]]),
                ("SELECT (b::int)::text FROM s65_b", ["b"], [["1"]]),
                ("SELECT (n + 1)::text FROM s65_b", ["text"], [["2"]]),
                ("SELECT length('hi')::text", ["length"], [["2"]]),
                ("SELECT 1::text", ["text"], [["1"]]),
            ]
            for sql, exp_cols, exp_rows in cases:
                with self.subTest(sql=sql):
                    cols, rows, err, _ = _q(c, sql)
                    self.assertIsNone(err)
                    self.assertEqual(cols, exp_cols)
                    self.assertEqual(rows, exp_rows)
                    self.assertEqual(_describe_stmt_cols(self.pg_port, sql), exp_cols)

    def test_sqlite_correlated_exists_case_mismatch(self) -> None:
        with self._sq() as c:
            _, _, err, _ = _q(c, "CREATE TABLE s65_a (id INT)")
            self.assertIsNone(err)
            _, _, err, _ = _q(c, "CREATE TABLE s65_s (id INT)")
            self.assertIsNone(err)
            _, _, err, _ = _q(c, "INSERT INTO s65_a VALUES (1), (2)")
            self.assertIsNone(err)
            _, _, err, _ = _q(c, "INSERT INTO s65_s VALUES (1)")
            self.assertIsNone(err)
            _, rows, err, _ = _q(
                c,
                'SELECT a.id FROM s65_a a WHERE EXISTS (SELECT s."ID" FROM s65_s s WHERE s.id = a.id)',
            )
            self.assertIsNone(err)
            self.assertEqual(rows, [["1"]])


if __name__ == "__main__":
    unittest.main()
