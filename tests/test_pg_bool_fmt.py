#!/usr/bin/env python3
"""Slice S15: PostgreSQL boolean t/f text formatting and OID 16 over pgwire."""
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
    _PgConn,
    _arterial_bin,
    _parse_messages,
)


class TestPgBoolFmt(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.tmpdir = tempfile.mkdtemp(prefix="asql_s15_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls.db_path = os.path.join(cls.tmpdir, "bool_fmt.db")

        env = os.environ.copy()
        env["ASQL_ROOT"] = cls.repo
        env["ASQL_MODE"] = "server"
        env["ASQL_DB"] = cls.db_path
        env["ASQL_HOST"] = "127.0.0.1"
        env["ASQL_PORT"] = "0"
        env["ASQL_WORKERS"] = "1"

        def _preexec():
            soft, hard = resource.getrlimit(resource.RLIMIT_NOFILE)
            target = min(65536, hard)
            if soft < target:
                resource.setrlimit(resource.RLIMIT_NOFILE, (target, hard))

        cls.proc = subprocess.Popen(
            [_arterial_bin(), "run", os.path.join(cls.repo, "load.lisp")],
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            preexec_fn=_preexec,
        )
        deadline = time.monotonic() + 60.0
        cls.port = None
        while time.monotonic() < deadline:
            line = cls.proc.stdout.readline()
            if not line:
                stderr = cls.proc.stderr.read().decode("utf-8", errors="replace")
                raise RuntimeError(f"server exited early: rc={cls.proc.poll()} stderr={stderr}")
            text = line.decode("utf-8", errors="replace").strip()
            if text.startswith("READY "):
                cls.port = int(text.split()[1])
                break
        if cls.port is None:
            raise RuntimeError("server did not emit READY <port>")

    @classmethod
    def tearDownClass(cls):
        if cls.proc.poll() is None:
            cls.proc.send_signal(signal.SIGTERM)
            try:
                cls.proc.wait(timeout=15)
            except subprocess.TimeoutExpired:
                cls.proc.kill()
                cls.proc.wait(timeout=5)
        shutil.rmtree(cls.tmpdir, ignore_errors=True)

    def test_like_and_ilike_simple_query(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            cols, rows, err = _parse_messages(c.simple_query("SELECT 'Abc' LIKE 'abc'"))
            self.assertIsNone(err)
            self.assertEqual(cols[0]["type_oid"], OID_BOOL)
            self.assertEqual(cols[0]["typlen"], 1)
            self.assertEqual(rows, [[b"f"]])

            cols, rows, err = _parse_messages(c.simple_query("SELECT 'Abc' ILIKE 'abc'"))
            self.assertIsNone(err)
            self.assertEqual(cols[0]["type_oid"], OID_BOOL)
            self.assertEqual(cols[0]["typlen"], 1)
            self.assertEqual(rows, [[b"t"]])
        finally:
            c.close()

    def test_comparisons_and_integer_not_coerced(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            cols, rows, err = _parse_messages(c.simple_query("SELECT 1 = 1"))
            self.assertIsNone(err)
            self.assertEqual(cols[0]["type_oid"], OID_BOOL)
            self.assertEqual(rows, [[b"t"]])

            cols, rows, err = _parse_messages(c.simple_query("SELECT 1 = 2"))
            self.assertIsNone(err)
            self.assertEqual(cols[0]["type_oid"], OID_BOOL)
            self.assertEqual(rows, [[b"f"]])

            cols, rows, err = _parse_messages(c.simple_query("SELECT 42"))
            self.assertIsNone(err)
            self.assertEqual(cols[0]["type_oid"], OID_INT8)
            self.assertEqual(rows, [[b"42"]])
        finally:
            c.close()

    def test_boolean_null_and_extended_query(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            cols, rows, err = _parse_messages(c.simple_query("SELECT NULL = 1"))
            self.assertIsNone(err)
            self.assertEqual(cols[0]["type_oid"], OID_BOOL)
            self.assertEqual(rows, [[None]])

            msgs = c.extended_query("SELECT 'Abc' LIKE 'abc', 'Abc' ILIKE 'abc'", [], [], [], [0, 0])
            cols, rows, err = _parse_messages(msgs)
            self.assertIsNone(err)
            self.assertEqual([col["type_oid"] for col in cols], [OID_BOOL, OID_BOOL])
            self.assertEqual(rows, [[b"f", b"t"]])
        finally:
            c.close()


if __name__ == "__main__":
    unittest.main()
