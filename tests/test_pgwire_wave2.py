#!/usr/bin/env python3
"""Wave 2 pgwire tests: CancelRequest, binary format codec, real RowDescription OIDs."""
import os
import resource
import shutil
import signal
import socket
import struct
import subprocess
import tempfile
import time
import unittest


PG_PROTOCOL_V3 = 0x00030000
PG_CANCEL_REQUEST = 0x04D2162E  # 80877102
PG_SSL_REQUEST = 0x04D2162F     # 80877103

OID_BOOL = 16
OID_BYTEA = 17
OID_INT8 = 20
OID_INT2 = 21
OID_INT4 = 23
OID_TEXT = 25
OID_FLOAT4 = 700
OID_FLOAT8 = 701


def _arterial_bin() -> str:
    env_bin = os.environ.get("ARTERIAL_BIN")
    if env_bin:
        return env_bin
    found = shutil.which("arterial")
    if found:
        return found
    raise RuntimeError("arterial binary not found (set ARTERIAL_BIN or add arterial to PATH)")


def _recv_exact(sock: socket.socket, n: int) -> bytes:
    buf = bytearray()
    while len(buf) < n:
        chunk = sock.recv(n - len(buf))
        if not chunk:
            raise ConnectionError(f"EOF after {len(buf)}/{n} bytes")
        buf.extend(chunk)
    return bytes(buf)


def _recv_all_until_close(sock: socket.socket, limit: int = 4096) -> bytes:
    buf = bytearray()
    while len(buf) < limit:
        try:
            chunk = sock.recv(limit - len(buf))
        except socket.timeout:
            break
        if not chunk:
            break
        buf.extend(chunk)
    return bytes(buf)


class _PgConn:
    def __init__(self, host: str, port: int, timeout: float = 10.0):
        self.sock = socket.create_connection((host, port), timeout=timeout)
        self.sock.settimeout(timeout)
        self.pid = 0
        self.secret = 0
        self.tx_status = None
        self._startup()

    def _startup(self):
        self.sock.sendall(struct.pack("!II", 8, PG_SSL_REQUEST))
        if _recv_exact(self.sock, 1) != b"N":
            raise AssertionError("expected SSL deny 'N'")

        body = bytearray(struct.pack("!I", PG_PROTOCOL_V3))
        for k, v in (("user", "postgres"), ("database", "arterial")):
            body.extend(k.encode("utf-8") + b"\x00" + v.encode("utf-8") + b"\x00")
        body.append(0)
        self.sock.sendall(struct.pack("!I", len(body) + 4) + bytes(body))

        while True:
            tag, payload = self.recv_msg()
            if tag == b"K":
                self.pid, self.secret = struct.unpack("!II", payload)
            elif tag == b"Z":
                self.tx_status = payload.decode("ascii")
                break
            elif tag == b"E":
                raise RuntimeError(f"startup error: {payload!r}")

    def recv_msg(self):
        hdr = _recv_exact(self.sock, 5)
        tag = hdr[:1]
        length = struct.unpack("!I", hdr[1:5])[0]
        if length < 4:
            raise AssertionError(f"invalid server message length {length}")
        payload = _recv_exact(self.sock, length - 4)
        return tag, payload

    def send_msg(self, tag: bytes, payload: bytes):
        self.sock.sendall(tag + struct.pack("!I", len(payload) + 4) + payload)

    def read_until_ready(self):
        msgs = []
        while True:
            tag, payload = self.recv_msg()
            msgs.append((tag, payload))
            if tag == b"Z":
                self.tx_status = payload.decode("ascii")
                return msgs

    def simple_query(self, sql: str):
        self.send_msg(b"Q", sql.encode("utf-8") + b"\x00")
        return self.read_until_ready()

    def extended_query(self, sql: str, param_oids, param_formats, param_values, result_formats):
        parse_p = b"\x00" + sql.encode("utf-8") + b"\x00" + struct.pack("!H", len(param_oids))
        for oid in param_oids:
            parse_p += struct.pack("!I", oid)

        bind_p = b"\x00\x00" + struct.pack("!H", len(param_formats))
        for fmt in param_formats:
            bind_p += struct.pack("!H", fmt)
        bind_p += struct.pack("!H", len(param_values))
        for raw in param_values:
            if raw is None:
                bind_p += struct.pack("!i", -1)
            else:
                bind_p += struct.pack("!i", len(raw)) + raw
        bind_p += struct.pack("!H", len(result_formats))
        for fmt in result_formats:
            bind_p += struct.pack("!H", fmt)

        self.send_msg(b"P", parse_p)
        self.send_msg(b"B", bind_p)
        self.send_msg(b"D", b"P\x00")
        self.send_msg(b"E", b"\x00" + struct.pack("!I", 0))
        self.send_msg(b"S", b"")
        return self.read_until_ready()

    def close(self):
        try:
            self.send_msg(b"X", b"")
        except OSError:
            pass
        try:
            self.sock.close()
        except OSError:
            pass


def _parse_messages(msgs):
    """Parse RowDescription metadata and raw DataRow payloads."""
    cols = []
    rows = []
    err = None
    for tag, p in msgs:
        if tag == b"T":
            ncols = struct.unpack("!H", p[:2])[0]
            off = 2
            cols = []
            for _ in range(ncols):
                end = p.index(b"\x00", off)
                name = p[off:end].decode("utf-8")
                off = end + 1
                tbl_oid, attnum, type_oid, typlen, typmod, fmt = struct.unpack("!IhIhih", p[off : off + 18])
                off += 18
                cols.append({
                    "name": name,
                    "table_oid": tbl_oid,
                    "attnum": attnum,
                    "type_oid": type_oid,
                    "typlen": typlen,
                    "typmod": typmod,
                    "format": fmt,
                })
        elif tag == b"D":
            ncols = struct.unpack("!H", p[:2])[0]
            off = 2
            row = []
            for _ in range(ncols):
                fl = struct.unpack("!i", p[off : off + 4])[0]
                off += 4
                if fl == -1:
                    row.append(None)
                else:
                    row.append(p[off : off + fl])
                    off += fl
            rows.append(row)
        elif tag == b"E":
            err = p
    return cols, rows, err


class TestPgwireWave2(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.tmpdir = tempfile.mkdtemp(prefix="asql_w2_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls.db_path = os.path.join(cls.tmpdir, "wave2.db")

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

    def _send_cancel(self, pid: int, secret: int) -> bytes:
        with socket.create_connection(("127.0.0.1", self.port), timeout=5.0) as s:
            s.settimeout(2.0)
            s.sendall(struct.pack("!IIII", 16, PG_CANCEL_REQUEST, pid, secret))
            return _recv_all_until_close(s)

    def test_cancel_request_matching_and_non_matching(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            self.assertGreater(c.pid, 0)
            reply_match = self._send_cancel(c.pid, c.secret)
            self.assertNotIn(b"0A000", reply_match)
            self.assertEqual(reply_match, b"")

            reply_miss = self._send_cancel(c.pid + 99999, 123456)
            self.assertNotIn(b"0A000", reply_miss)
            self.assertEqual(reply_miss, b"")

            # Existing and new connections stay healthy after CancelRequest.
            _, rows, err = _parse_messages(c.simple_query("SELECT 7"))
            self.assertIsNone(err)
            self.assertEqual(rows, [[b"7"]])
        finally:
            c.close()

        c2 = _PgConn("127.0.0.1", self.port)
        try:
            _, rows, err = _parse_messages(c2.simple_query("SELECT 99"))
            self.assertIsNone(err)
            self.assertEqual(rows, [[b"99"]])
        finally:
            c2.close()

    def test_binary_roundtrip_all_core_oids(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            cases = [
                ("bool_true", OID_BOOL, 1, b"\x01", b"\x01"),
                ("bool_false", OID_BOOL, 1, b"\x00", b"\x00"),
                ("int2_pos", OID_INT2, 2, struct.pack("!h", 12345), struct.pack("!h", 12345)),
                ("int2_neg", OID_INT2, 2, struct.pack("!h", -32768), struct.pack("!h", -32768)),
                ("int4_pos", OID_INT4, 4, struct.pack("!i", 2000000000), struct.pack("!i", 2000000000)),
                ("int4_neg", OID_INT4, 4, struct.pack("!i", -2147483648), struct.pack("!i", -2147483648)),
                ("int8_pos", OID_INT8, 8, struct.pack("!q", 9000000000000000000), struct.pack("!q", 9000000000000000000)),
                ("int8_neg", OID_INT8, 8, struct.pack("!q", -9223372036854775808), struct.pack("!q", -9223372036854775808)),
                ("float4", OID_FLOAT4, 4, struct.pack("!f", 3.5), struct.pack("!f", 3.5)),
                ("float8", OID_FLOAT8, 8, struct.pack("!d", -1234.567890123), struct.pack("!d", -1234.567890123)),
                ("text_utf8", OID_TEXT, -1, "héllo-λ".encode("utf-8"), "héllo-λ".encode("utf-8")),
                ("bytea_raw", OID_BYTEA, -1, b"\x00\x01\x7f\x80\xfe\xff", b"\x00\x01\x7f\x80\xfe\xff"),
            ]
            for label, oid, expected_len, param_raw, expected_raw in cases:
                with self.subTest(label=label):
                    msgs = c.extended_query(
                        "SELECT $1",
                        [oid],
                        [1],
                        [param_raw],
                        [1],
                    )
                    cols, rows, err = _parse_messages(msgs)
                    self.assertIsNone(err, msg=f"{label}: unexpected error {err!r}")
                    self.assertEqual(cols[0]["type_oid"], oid, msg=label)
                    self.assertEqual(cols[0]["typlen"], expected_len, msg=label)
                    self.assertEqual(cols[0]["format"], 1, msg=label)
                    self.assertEqual(rows, [[expected_raw]], msg=label)
        finally:
            c.close()

    def test_row_description_real_oids_and_mixed_formats(self):
        c = _PgConn("127.0.0.1", self.port)
        try:
            _, _, err = _parse_messages(
                c.simple_query("CREATE TABLE w2_types (i INTEGER, f REAL, t TEXT, b BLOB)")
            )
            self.assertIsNone(err)
            _, _, err = _parse_messages(
                c.simple_query("INSERT INTO w2_types (i, f, t, b) VALUES (42, 2.25, 'ok', X'DEADBEEF')")
            )
            self.assertIsNone(err)

            # Simple query emits accurate non-25 OIDs for int, float, blob.
            cols, rows, err = _parse_messages(
                c.simple_query("SELECT i, f, t, b FROM w2_types")
            )
            self.assertIsNone(err)
            self.assertEqual([col["type_oid"] for col in cols], [OID_INT8, OID_FLOAT8, OID_TEXT, OID_BYTEA])
            self.assertEqual([col["typlen"] for col in cols], [8, 8, -1, -1])
            self.assertEqual([col["format"] for col in cols], [0, 0, 0, 0])
            self.assertEqual(rows, [[b"42", b"2.25", b"ok", b"\\xdeadbeef"]])

            # Extended query with mixed result formats [0, 1, 0, 1].
            msgs = c.extended_query(
                "SELECT i, f, t, b FROM w2_types",
                [],
                [],
                [],
                [0, 1, 0, 1],
            )
            cols2, rows2, err2 = _parse_messages(msgs)
            self.assertIsNone(err2)
            self.assertEqual([col["type_oid"] for col in cols2], [OID_INT8, OID_FLOAT8, OID_TEXT, OID_BYTEA])
            self.assertEqual([col["format"] for col in cols2], [0, 1, 0, 1])
            self.assertEqual(len(rows2), 1)
            self.assertEqual(rows2[0][0], b"42")
            self.assertEqual(struct.unpack("!d", rows2[0][1])[0], 2.25)
            self.assertEqual(rows2[0][2], b"ok")
            self.assertEqual(rows2[0][3], b"\xde\xad\xbe\xef")

            # Binary result with NULL value encodes length -1.
            msgs3 = c.extended_query("SELECT $1", [OID_INT4], [1], [None], [1])
            cols3, rows3, err3 = _parse_messages(msgs3)
            self.assertIsNone(err3)
            self.assertEqual(cols3[0]["type_oid"], OID_INT4)
            self.assertEqual(cols3[0]["typlen"], 4)
            self.assertEqual(rows3, [[None]])
        finally:
            c.close()


if __name__ == "__main__":
    unittest.main()
