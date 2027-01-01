#!/usr/bin/env python3
"""Slice S22: pgwire Describe 'S' column name parity for CAST expressions."""
import os
import resource
import shutil
import signal
import struct
import subprocess
import tempfile
import time
import unittest

from tests.test_pgwire_wave2 import (
    _PgConn,
    _arterial_bin,
    _parse_messages,
)


def _describe_stmt(conn: _PgConn, sql: str, stmt_name: str = ""):
    name_bytes = stmt_name.encode("utf-8") + b"\x00"
    parse_p = name_bytes + sql.encode("utf-8") + b"\x00" + struct.pack("!H", 0)
    conn.send_msg(b"P", parse_p)
    conn.send_msg(b"D", b"S" + name_bytes)
    conn.send_msg(b"S", b"")
    return conn.read_until_ready()


class TestPgwireCastNames(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.tmpdir = tempfile.mkdtemp(prefix="asql_s22_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls.db_path = os.path.join(cls.tmpdir, "cast_names.db")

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

    def test_describe_statement_cast_integer_and_bigint_match_simple_query(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            cases = [
                ("SELECT CAST(2.5 AS INTEGER)", "int4"),
                ("SELECT CAST(1 AS BIGINT)", "int8"),
            ]
            for sql, expected in cases:
                with self.subTest(sql=sql):
                    sq_cols, _, sq_err = _parse_messages(c.simple_query(sql))
                    self.assertIsNone(sq_err)
                    self.assertEqual([col["name"] for col in sq_cols], [expected])

                    desc_cols, _, desc_err = _parse_messages(_describe_stmt(c, sql))
                    self.assertIsNone(desc_err)
                    self.assertEqual([col["name"] for col in desc_cols], [expected])
                    self.assertEqual(
                        [col["name"] for col in desc_cols],
                        [col["name"] for col in sq_cols],
                    )
        finally:
            c.close()

    def test_describe_statement_cast_alias_and_non_cast_columns(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            sql = "SELECT CAST(2.5 AS INTEGER), CAST(1 AS BIGINT), CAST(3 AS INTEGER) AS custom_col, 42, $1"
            desc_cols, _, desc_err = _parse_messages(_describe_stmt(c, sql, stmt_name="s_mixed"))
            self.assertIsNone(desc_err)
            self.assertEqual(
                [col["name"] for col in desc_cols],
                ["int4", "int8", "custom_col", "?column?", "?column?"],
            )
        finally:
            c.close()


if __name__ == "__main__":
    unittest.main()
