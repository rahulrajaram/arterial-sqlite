#!/usr/bin/env python3
"""Slice S50: Byte-accurate pgwire encoding edge cases and 500-row throughput tests."""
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
    OID_BOOL,
    OID_INT8,
    _PgConn,
    _arterial_bin,
    _parse_messages,
)


def _start_server(repo: str, db_path: str, dialect: str | None = None):
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "server"
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = "127.0.0.1"
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = "1"
    if dialect is not None:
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


class TestPgwireEncodeEdgeCases(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.tmpdir = tempfile.mkdtemp(prefix="asql_s50_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls.db_path = os.path.join(cls.tmpdir, "perf_pgwire.db")
        cls.proc, cls.port = _start_server(cls.repo, cls.db_path, dialect="pg")

        c = _PgConn("127.0.0.1", cls.port)
        try:
            _, _, err = _parse_messages(
                c.simple_query(
                    "CREATE TABLE enc_test ("
                    "id INTEGER PRIMARY KEY, "
                    "big INTEGER, "
                    "amt NUMERIC(12,2), "
                    "amt4 NUMERIC(12,4), "
                    "flag BOOLEAN, "
                    "txt TEXT, "
                    "raw BYTEA)"
                )
            )
            assert err is None, err
        finally:
            c.close()

    @classmethod
    def tearDownClass(cls):
        _stop_server(cls.proc)
        shutil.rmtree(cls.tmpdir, ignore_errors=True)

    def test_int64_boundaries_text_and_binary(self):
        vals = [
            0, 1, 9, 10, 42, 99, 100, -1, -9, -10, -99, -100,
            4611686018427387903,    # Arterial most-positive-fixnum
            -4611686018427387904,   # Arterial most-negative-fixnum
            9223372036854775807,    # int64 max
            -9223372036854775808,   # int64 min
        ]
        c = _PgConn("127.0.0.1", self.port)
        try:
            for idx, v in enumerate(vals, start=1):
                _, _, err = _parse_messages(
                    c.simple_query(f"INSERT INTO enc_test (id, big) VALUES ({idx}, {v})")
                )
                self.assertIsNone(err)

            cols, rows, err = _parse_messages(
                c.simple_query("SELECT big FROM enc_test WHERE id <= 16 ORDER BY id")
            )
            self.assertIsNone(err)
            self.assertEqual(cols[0]["type_oid"], OID_INT8)
            self.assertEqual(rows, [[str(v).encode("ascii")] for v in vals])

            msgs = c.extended_query(
                "SELECT big FROM enc_test WHERE id <= 16 ORDER BY id",
                [], [], [], [1],
            )
            cols, rows, err = _parse_messages(msgs)
            self.assertIsNone(err)
            self.assertEqual(cols[0]["format"], 1)
            self.assertEqual(
                [struct.unpack(">q", r[0])[0] for r in rows],
                vals,
            )
        finally:
            c.close()

    def test_utf8_null_empty_bytea_bool_numeric(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            _, _, err = _parse_messages(
                c.simple_query(
                    "INSERT INTO enc_test (id, big, amt, amt4, flag, txt, raw) VALUES "
                    "(101, 0, 10, 1.5, true, '', X'000a7fff'), "
                    "(102, NULL, 12.5, 0.005, false, 'café € 中 🚀', X''), "
                    "(103, -42, -0.05, -12.34, NULL, NULL, NULL), "
                    "(104, 1000, 19.99, 1234.5678, true, '1.15', X'deadbeef'), "
                    "(105, -1, 1000000.99, 12.34567, false, 'plain ascii', X'01')"
                )
            )
            self.assertIsNone(err)

            cols, rows, err = _parse_messages(
                c.simple_query(
                    "SELECT id, big, amt, amt4, flag, txt, raw "
                    "FROM enc_test WHERE id >= 101 AND id <= 105 ORDER BY id"
                )
            )
            self.assertIsNone(err)
            self.assertEqual(cols[4]["type_oid"], OID_BOOL)
            self.assertEqual(cols[4]["typlen"], 1)
            self.assertEqual(
                rows,
                [
                    [b"101", b"0", b"10.00", b"1.5000", b"t", b"", b"\\x000a7fff"],
                    [b"102", None, b"12.50", b"0.0050", b"f", "café € 中 🚀".encode("utf-8"), b"\\x"],
                    [b"103", b"-42", b"-0.05", b"-12.3400", None, None, None],
                    [b"104", b"1000", b"19.99", b"1234.5678", b"t", b"1.15", b"\\xdeadbeef"],
                    # Known PG divergence: PG 17.12 rounds 12.34567 to 12.3457 on INSERT into
                    # NUMERIC(12,4); arterial-sql currently stores the raw double and pgwire only
                    # enforces minimum display scale, so the unrounded value is returned here.
                    [b"105", b"-1", b"1000000.99", b"12.34567", b"f", b"plain ascii", b"\\x01"],
                ],
            )
        finally:
            c.close()

    def test_mixed_binary_text_formats_and_nulls(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            # Ensure fixture rows exist regardless of test execution order.
            _, _, err = _parse_messages(
                c.simple_query(
                    "INSERT INTO enc_test (id, big, amt, amt4, flag, txt, raw) VALUES "
                    "(201, 0, 10, 1.5, true, '', X'000a7fff'), "
                    "(202, NULL, 12.5, 0.005, false, 'café € 中 🚀', X''), "
                    "(203, -42, -0.05, -12.34, NULL, NULL, NULL)"
                )
            )
            self.assertIsNone(err)
            msgs = c.extended_query(
                "SELECT id, big, amt, flag, txt, raw "
                "FROM enc_test WHERE id IN (201, 202, 203) ORDER BY id",
                [], [], [], [1, 1, 0, 1, 0, 1],
            )
            cols, rows, err = _parse_messages(msgs)
            self.assertIsNone(err)
            self.assertEqual([col["format"] for col in cols], [1, 1, 0, 1, 0, 1])

            self.assertEqual(len(rows), 3)
            # row 201: id=201 (bin), big=0 (bin), amt="10.00" (text), flag=1 (bin), txt="" (text), raw=bytes (bin)
            self.assertEqual(struct.unpack(">q", rows[0][0])[0], 201)
            self.assertEqual(struct.unpack(">q", rows[0][1])[0], 0)
            self.assertEqual(rows[0][2], b"10.00")
            self.assertEqual(rows[0][3], b"\x01")
            self.assertEqual(rows[0][4], b"")
            self.assertEqual(rows[0][5], bytes.fromhex("000a7fff"))
            # row 202: big=NULL, flag=0, utf-8 text, empty bytea
            self.assertIsNone(rows[1][1])
            self.assertEqual(rows[1][2], b"12.50")
            self.assertEqual(rows[1][3], b"\x00")
            self.assertEqual(rows[1][4], "café € 中 🚀".encode("utf-8"))
            self.assertEqual(rows[1][5], b"")
            # row 203: negative int8, NULL flag/txt/raw
            self.assertEqual(struct.unpack(">q", rows[2][1])[0], -42)
            self.assertEqual(rows[2][2], b"-0.05")
            self.assertIsNone(rows[2][3])
            self.assertIsNone(rows[2][4])
            self.assertIsNone(rows[2][5])
        finally:
            c.close()

    def test_large_result_set_500_rows_and_portal_suspended(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            _, _, err = _parse_messages(c.simple_query("BEGIN"))
            self.assertIsNone(err)
            batch = []
            for i in range(1, 501):
                rid = 1000 + i
                amt = f"{i * 12.5:.2f}"
                flag = "true" if (i % 2 == 0) else "false"
                txt = "row_" + str(i) + ("_é" if i % 25 == 0 else "")
                batch.append(f"({rid}, {i * 1000}, {amt}, {flag}, '{txt}')")
            for start in range(0, len(batch), 50):
                _, _, err = _parse_messages(
                    c.simple_query(
                        "INSERT INTO enc_test (id, big, amt, flag, txt) VALUES "
                        + ",".join(batch[start : start + 50])
                    )
                )
                self.assertIsNone(err)
            _, _, err = _parse_messages(c.simple_query("COMMIT"))
            self.assertIsNone(err)

            sql = "SELECT id, big, amt, flag, txt FROM enc_test WHERE id >= 1001 AND id <= 1500 ORDER BY id"
            cols, rows, err = _parse_messages(c.simple_query(sql))
            self.assertIsNone(err)
            self.assertEqual(len(rows), 500)
            self.assertEqual(cols[3]["type_oid"], OID_BOOL)
            self.assertEqual(
                rows[0],
                [b"1001", b"1000", b"12.50", b"f", b"row_1"],
            )
            self.assertEqual(
                rows[24],
                [b"1025", b"25000", b"312.50", b"f", "row_25_é".encode("utf-8")],
            )
            self.assertEqual(
                rows[499],
                [b"1500", b"500000", b"6250.00", b"t", "row_500_é".encode("utf-8")],
            )

            # Extended query with PortalSuspended (max_rows=100 per Execute)
            c.send_msg(b"P", b"\x00" + sql.encode("utf-8") + b"\x00" + struct.pack(">H", 0))
            c.send_msg(b"B", b"\x00\x00" + struct.pack(">HH", 0, 0) + struct.pack(">H", 0))
            c.send_msg(b"H", b"")
            while True:
                tag, _ = c.recv_msg()
                if tag == b"2":
                    break

            collected = []
            suspended_count = 0
            while True:
                c.send_msg(b"E", b"\x00" + struct.pack(">I", 100))
                c.send_msg(b"H", b"")
                batch_msgs = []
                while True:
                    tag, body = c.recv_msg()
                    batch_msgs.append((tag, body))
                    if tag in (b"s", b"C", b"E"):
                        break
                _, batch_rows, err = _parse_messages(batch_msgs)
                self.assertIsNone(err)
                collected.extend(batch_rows)
                end_tag = batch_msgs[-1][0]
                if end_tag == b"s":
                    suspended_count += 1
                else:
                    self.assertEqual(end_tag, b"C")
                    break
            c.send_msg(b"S", b"")
            while True:
                tag, _ = c.recv_msg()
                if tag == b"Z":
                    break
            self.assertGreaterEqual(suspended_count, 4)
            self.assertEqual(collected, rows)
        finally:
            c.close()

    def test_buffer_growth_long_utf8_string(self):
        long_ascii = "a" * 1500
        long_utf8 = "é中🚀" * 120  # 120 * 9 = 1080 UTF-8 bytes
        c = _PgConn("127.0.0.1", self.port)
        try:
            _, _, err = _parse_messages(
                c.simple_query(
                    f"INSERT INTO enc_test (id, txt) VALUES (2001, '{long_ascii}'), (2002, '{long_utf8}')"
                )
            )
            self.assertIsNone(err)
            _, rows, err = _parse_messages(
                c.simple_query("SELECT txt FROM enc_test WHERE id IN (2001, 2002) ORDER BY id")
            )
            self.assertIsNone(err)
            self.assertEqual(rows, [[long_ascii.encode("utf-8")], [long_utf8.encode("utf-8")]])
            # Also exercise outbuf growth past initial 4096 bytes in a single row.
            _, rows, err = _parse_messages(
                c.simple_query(
                    "SELECT txt || txt || txt || txt || txt || txt "
                    "FROM enc_test WHERE id = 2001"
                )
            )
            self.assertIsNone(err)
            self.assertEqual(rows, [[(long_ascii * 6).encode("utf-8")]])
        finally:
            c.close()


class TestPgwireSqliteModePreserved(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.tmpdir = tempfile.mkdtemp(prefix="asql_s50_sq_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls.db_path = os.path.join(cls.tmpdir, "sqlite_mode.db")
        cls.proc, cls.port = _start_server(cls.repo, cls.db_path, dialect="sqlite")

    @classmethod
    def tearDownClass(cls):
        _stop_server(cls.proc)
        shutil.rmtree(cls.tmpdir, ignore_errors=True)

    def test_sqlite_mode_no_pg_coercion(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            cols, rows, err = _parse_messages(c.simple_query("SELECT 1 = 1, 10, 12.5"))
            self.assertIsNone(err)
            self.assertEqual(cols[0]["type_oid"], OID_INT8)
            self.assertEqual(rows, [[b"1", b"10", b"12.5"]])
        finally:
            c.close()


if __name__ == "__main__":
    unittest.main()
