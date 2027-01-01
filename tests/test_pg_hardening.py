#!/usr/bin/env python3
"""Regression tests for PG hardening fixes (PR #8, PR #9, PR #14)."""
import os
import resource
import shutil
import signal
import subprocess
import tempfile
import time
import unittest

from tests.test_pgwire_wave2 import (
    OID_BOOL,
    OID_INT8,
    OID_TEXT,
    _PgConn,
    _arterial_bin,
    _parse_messages,
)


def _start_server(repo: str, tmpdir: str, db_name: str, dialect: str | None = "pg"):
    db_path = os.path.join(tmpdir, db_name)
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "server"
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = "127.0.0.1"
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = "1"
    if dialect is None:
        env.pop("ASQL_DIALECT", None)
    else:
        env["ASQL_DIALECT"] = dialect

    def _preexec():
        soft, hard = resource.getrlimit(resource.RLIMIT_NOFILE)
        target = min(65536, hard)
        if soft < target:
            resource.setrlimit(resource.RLIMIT_NOFILE, (target, hard))

    proc = subprocess.Popen(
        [_arterial_bin(), "run", os.path.join(repo, "load.lisp")],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        preexec_fn=_preexec,
    )
    deadline = time.monotonic() + 60.0
    port = None
    while time.monotonic() < deadline:
        line = proc.stdout.readline()
        if not line:
            stderr = proc.stderr.read().decode("utf-8", errors="replace")
            raise RuntimeError(f"server exited early: rc={proc.poll()} stderr={stderr}")
        text = line.decode("utf-8", errors="replace").strip()
        if text.startswith("READY "):
            port = int(text.split()[1])
            break
    if port is None:
        proc.kill()
        raise RuntimeError("server did not emit READY <port>")
    return proc, port


def _stop_server(proc):
    if proc.poll() is None:
        proc.send_signal(signal.SIGTERM)
        try:
            proc.wait(timeout=15)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=5)


class TestPgHardening(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.tmpdir = tempfile.mkdtemp(prefix="asql_s25_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls.pg_proc, cls.pg_port = _start_server(cls.repo, cls.tmpdir, "pg_hard.db", dialect="pg")
        cls.sq_proc, cls.sq_port = _start_server(cls.repo, cls.tmpdir, "sq_hard.db", dialect="sqlite")

    @classmethod
    def tearDownClass(cls):
        _stop_server(cls.pg_proc)
        _stop_server(cls.sq_proc)
        shutil.rmtree(cls.tmpdir, ignore_errors=True)

    def test_bool_literals_pg_mode(self):
        c = _PgConn("127.0.0.1", self.pg_port)
        try:
            for sql, expected in (
                ("SELECT TRUE", b"t"),
                ("SELECT FALSE", b"f"),
                ("SELECT true AS flag", b"t"),
                ("SELECT (false)", b"f"),
                ("SELECT NOT TRUE", b"f"),
                ("SELECT NOT FALSE", b"t"),
                ("SELECT 1 = 1", b"t"),
            ):
                with self.subTest(sql=sql):
                    cols, rows, err = _parse_messages(c.simple_query(sql))
                    self.assertIsNone(err)
                    self.assertEqual(cols[0]["type_oid"], OID_BOOL)
                    self.assertEqual(cols[0]["typlen"], 1)
                    self.assertEqual(rows, [[expected]])

            # Extended query path
            cols, rows, err = _parse_messages(
                c.extended_query("SELECT TRUE, FALSE, 1, 0, 'true'", [], [], [], [0, 0, 0, 0, 0])
            )
            self.assertIsNone(err)
            self.assertEqual(
                [col["type_oid"] for col in cols],
                [OID_BOOL, OID_BOOL, OID_INT8, OID_INT8, OID_TEXT],
            )
            self.assertEqual(rows, [[b"t", b"f", b"1", b"0", b"true"]])
        finally:
            c.close()

    def test_bool_column_values_pg_mode(self):
        c = _PgConn("127.0.0.1", self.pg_port)
        try:
            _, _, err = _parse_messages(c.simple_query("CREATE TABLE bool_tbl (id INT, flag BOOLEAN)"))
            self.assertIsNone(err)
            _, _, err = _parse_messages(
                c.simple_query("INSERT INTO bool_tbl VALUES (1, TRUE), (2, FALSE), (3, NULL)")
            )
            self.assertIsNone(err)
            cols, rows, err = _parse_messages(c.simple_query("SELECT id, flag FROM bool_tbl ORDER BY id"))
            self.assertIsNone(err)
            self.assertEqual([col["type_oid"] for col in cols], [OID_INT8, OID_BOOL])
            self.assertEqual(rows, [[b"1", b"t"], [b"2", b"f"], [b"3", None]])
        finally:
            c.close()

    def test_bool_literals_sqlite_mode_preserved(self):
        c = _PgConn("127.0.0.1", self.sq_port)
        try:
            for sql, expected in (
                ("SELECT TRUE", b"1"),
                ("SELECT FALSE", b"0"),
                ("SELECT NOT TRUE", b"0"),
                ("SELECT 1 = 1", b"1"),
            ):
                with self.subTest(sql=sql):
                    cols, rows, err = _parse_messages(c.simple_query(sql))
                    self.assertIsNone(err)
                    self.assertEqual(cols[0]["type_oid"], OID_INT8)
                    self.assertEqual(rows, [[expected]])
        finally:
            c.close()

    def test_array_to_string_null_delimiter(self):
        c = _PgConn("127.0.0.1", self.pg_port)
        try:
            cols, rows, err = _parse_messages(c.simple_query("SELECT array_to_string('{a,b}', NULL)"))
            self.assertIsNone(err)
            self.assertEqual(rows, [[None]])

            cols, rows, err = _parse_messages(c.simple_query("SELECT array_to_string('{a,b}', NULL, 'x')"))
            self.assertIsNone(err)
            self.assertEqual(rows, [[None]])
        finally:
            c.close()

    def test_array_to_string_quoting_and_nulls(self):
        c = _PgConn("127.0.0.1", self.pg_port)
        try:
            cases = (
                ("SELECT array_to_string('{}', ',')", b""),
                ("SELECT array_to_string('{a,b,c}', ',')", b"a,b,c"),
                ("""SELECT array_to_string('{"a,b",c}', '|')""", b"a,b|c"),
                (r"""SELECT array_to_string('{"a\"b","c\\d"}', '|')""", b'a"b|c\\d'),
                ("SELECT array_to_string('{a,NULL,b}', ',')", b"a,b"),
                ("SELECT array_to_string('{a,null,b}', ',', '*')", b"a,*,b"),
                ("""SELECT array_to_string('{a,Null,"NULL",b}', ',', '?')""", b"a,?,NULL,b"),
                ("SELECT array_to_string('{a,,b}', '|')", b"a||b"),
            )
            for sql, expected in cases:
                with self.subTest(sql=sql):
                    _, rows, err = _parse_messages(c.simple_query(sql))
                    self.assertIsNone(err)
                    self.assertEqual(rows, [[expected]])
        finally:
            c.close()

    def test_mixed_int_real_mod_large_int(self):
        c = _PgConn("127.0.0.1", self.pg_port)
        try:
            _, rows, err = _parse_messages(c.simple_query("SELECT 9007199254740993 % 2.0"))
            self.assertIsNone(err)
            self.assertEqual(rows, [[b"1.0"]])

            _, rows, err = _parse_messages(c.simple_query("SELECT 9007199254740993 % 0.5"))
            self.assertIsNone(err)
            self.assertEqual(rows, [[b"0.0"]])

            _, rows, err = _parse_messages(c.simple_query("SELECT 9007199254740993 % 0.0"))
            self.assertIsNotNone(err)
            self.assertIn(b"22012", err)
        finally:
            c.close()


if __name__ == "__main__":
    unittest.main()
