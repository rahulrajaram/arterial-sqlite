#!/usr/bin/env python3
"""Tests for PostgreSQL wire protocol LISTEN/NOTIFY and COPY (text mode)."""

import os
import shutil
import socket
import struct
import subprocess
import tempfile
import time
import unittest


def _find_arterial_bin() -> str:
    env_bin = os.environ.get("ARTERIAL_BIN")
    if env_bin:
        return env_bin
    found = shutil.which("arterial")
    if found:
        return found
    raise FileNotFoundError(
        "arterial binary not found; set ARTERIAL_BIN or add arterial to PATH"
    )


def _recv_exact(sock: socket.socket, n: int) -> bytes:
    buf = bytearray()
    while len(buf) < n:
        chunk = sock.recv(n - len(buf))
        if not chunk:
            raise ConnectionError(f"EOF after {len(buf)}/{n} bytes")
        buf.extend(chunk)
    return bytes(buf)


def _parse_error_fields(payload: bytes) -> dict:
    fields = {}
    i = 0
    while i < len(payload):
        code = payload[i : i + 1]
        if code == b"\x00":
            break
        end = payload.index(b"\x00", i + 1)
        fields[code.decode("ascii")] = payload[i + 1 : end].decode("utf-8")
        i = end + 1
    return fields


def _parse_notification(payload: bytes):
    pid = struct.unpack("!I", payload[:4])[0]
    rest = payload[4:]
    chan_end = rest.index(b"\x00")
    channel = rest[:chan_end].decode("utf-8")
    pay_rest = rest[chan_end + 1 :]
    pay_end = pay_rest.index(b"\x00")
    body = pay_rest[:pay_end].decode("utf-8")
    return pid, channel, body


def _parse_rows(msgs):
    cols = []
    rows = []
    tags = []
    err = None
    for tag, p in msgs:
        if tag == b"T":
            ncols = struct.unpack("!H", p[:2])[0]
            off = 2
            cols = []
            for _ in range(ncols):
                end = p.index(b"\x00", off)
                cols.append(p[off:end].decode("utf-8"))
                off = end + 1 + 18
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
                    row.append(p[off : off + fl].decode("utf-8"))
                    off += fl
            rows.append(row)
        elif tag == b"C":
            tags.append(p.rstrip(b"\x00").decode("utf-8"))
        elif tag == b"E":
            err = _parse_error_fields(p)
    return cols, rows, tags, err


class PgConn:
    def __init__(self, host: str, port: int, timeout: float = 10.0):
        self.sock = socket.create_connection((host, port), timeout=timeout)
        self.sock.settimeout(timeout)
        self.tx_status = None
        self.pid = None
        self._startup()

    def _startup(self):
        body = bytearray(struct.pack("!I", 196608))
        for k, v in [("user", "postgres"), ("database", "arterial")]:
            body.extend(k.encode("utf-8") + b"\x00" + v.encode("utf-8") + b"\x00")
        body.append(0)
        self.sock.sendall(struct.pack("!I", len(body) + 4) + bytes(body))
        while True:
            tag, payload = self.recv_msg()
            if tag == b"K":
                self.pid = struct.unpack("!I", payload[:4])[0]
            elif tag == b"Z":
                self.tx_status = payload.decode("ascii")
                break
            elif tag == b"E":
                raise RuntimeError(f"startup error: {payload!r}")

    def recv_msg(self):
        hdr = _recv_exact(self.sock, 5)
        tag = hdr[:1]
        length = struct.unpack("!I", hdr[1:5])[0]
        assert length >= 4, f"invalid server message length {length}"
        return tag, _recv_exact(self.sock, length - 4)

    def send_msg(self, tag: bytes, payload: bytes):
        self.sock.sendall(tag + struct.pack("!I", len(payload) + 4) + payload)

    def send_query(self, sql: str):
        self.send_msg(b"Q", sql.encode("utf-8") + b"\x00")

    def read_until_ready(self):
        msgs = []
        while True:
            tag, payload = self.recv_msg()
            msgs.append((tag, payload))
            if tag == b"Z":
                self.tx_status = payload.decode("ascii")
                return msgs

    def simple_query(self, sql: str):
        self.send_query(sql)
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


def _start_server(repo: str, db_path: str):
    arterial_bin = _find_arterial_bin()
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "server"
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = "127.0.0.1"
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = "1"
    env["ASQL_DIALECT"] = "pg"
    proc = subprocess.Popen(
        [arterial_bin, "run", os.path.join(repo, "load.lisp")],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )
    port = None
    deadline = time.monotonic() + 60.0
    while time.monotonic() < deadline:
        line = proc.stdout.readline()
        if not line:
            if proc.poll() is not None:
                err = proc.stderr.read()
                raise RuntimeError(f"server exited early ({proc.returncode}): {err}")
            continue
        text = line.strip()
        if text.startswith("READY "):
            port = int(text.split()[1])
            break
    if port is None:
        proc.terminate()
        raise RuntimeError("timed out waiting for READY <port>")
    return proc, port


class TestPgCopyNotify(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.tmpdir = tempfile.TemporaryDirectory()
        cls.db_path = os.path.join(cls.tmpdir.name, "test.db")
        cls.proc, cls.port = _start_server(cls.repo, cls.db_path)

    @classmethod
    def tearDownClass(cls):
        if cls.proc.poll() is None:
            cls.proc.terminate()
            try:
                cls.proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls.proc.kill()
        cls.tmpdir.cleanup()

    def test_listen_notify_unlisten(self):
        conn = PgConn("127.0.0.1", self.port)
        try:
            msgs = conn.simple_query("LISTEN foo")
            _, _, tags, err = _parse_rows(msgs)
            self.assertIsNone(err)
            self.assertEqual(tags, ["LISTEN"])

            msgs = conn.simple_query("NOTIFY foo, 'hello'")
            _, _, tags, err = _parse_rows(msgs)
            self.assertIsNone(err)
            self.assertEqual(tags, ["NOTIFY"])
            notifs = [_parse_notification(p) for t, p in msgs if t == b"A"]
            self.assertEqual(len(notifs), 1)
            pid, chan, body = notifs[0]
            self.assertEqual(pid, conn.pid)
            self.assertEqual(chan, "foo")
            self.assertEqual(body, "hello")

            # Case-insensitive channel name and empty payload default
            msgs = conn.simple_query("NOTIFY FOO")
            notifs = [_parse_notification(p) for t, p in msgs if t == b"A"]
            self.assertEqual(len(notifs), 1)
            self.assertEqual(notifs[0][1], "foo")
            self.assertEqual(notifs[0][2], "")

            # UNLISTEN stops further notifications
            msgs = conn.simple_query("UNLISTEN foo")
            _, _, tags, err = _parse_rows(msgs)
            self.assertIsNone(err)
            self.assertEqual(tags, ["UNLISTEN"])

            msgs = conn.simple_query("NOTIFY foo, 'after-unlisten'")
            _, _, tags, err = _parse_rows(msgs)
            self.assertIsNone(err)
            self.assertEqual(tags, ["NOTIFY"])
            notifs = [p for t, p in msgs if t == b"A"]
            self.assertEqual(notifs, [])

            # UNLISTEN * clears multiple channels
            conn.simple_query("LISTEN a")
            conn.simple_query("LISTEN b")
            msgs = conn.simple_query("UNLISTEN *")
            _, _, tags, err = _parse_rows(msgs)
            self.assertIsNone(err)
            self.assertEqual(tags, ["UNLISTEN"])
            msgs = conn.simple_query("NOTIFY a, 'x'")
            self.assertEqual([p for t, p in msgs if t == b"A"], [])
            msgs = conn.simple_query("NOTIFY b, 'y'")
            self.assertEqual([p for t, p in msgs if t == b"A"], [])
        finally:
            conn.close()

    def test_copy_from_stdin_and_to_stdout(self):
        conn = PgConn("127.0.0.1", self.port)
        try:
            _, _, _, err = _parse_rows(
                conn.simple_query(
                    "CREATE TABLE copy_items (id INT, name TEXT, note TEXT)"
                )
            )
            self.assertIsNone(err)

            # COPY FROM STDIN (multiple rows including \N NULL and escaped chars)
            conn.send_query("COPY copy_items FROM STDIN")
            tag, payload = conn.recv_msg()
            self.assertEqual(tag, b"G")  # CopyInResponse
            overall_fmt, ncols = struct.unpack("!BH", payload[:3])
            self.assertEqual(overall_fmt, 0)
            self.assertEqual(ncols, 3)
            self.assertEqual(struct.unpack("!HHH", payload[3:9]), (0, 0, 0))

            data_lines = [
                b"1\talpha\tfirst\n",
                b"2\t\\N\tsecond\n",
                b"3\tgamma\\t1\tline1\\nline2\n",
            ]
            # Send first two lines together, third separately
            conn.send_msg(b"d", data_lines[0] + data_lines[1])
            conn.send_msg(b"d", data_lines[2])
            conn.send_msg(b"c", b"")

            msgs = conn.read_until_ready()
            _, _, tags, err = _parse_rows(msgs)
            self.assertIsNone(err)
            self.assertEqual(tags, ["COPY 3"])

            # Verify stored rows via SELECT
            _, rows, _, err = _parse_rows(
                conn.simple_query("SELECT id, name, note FROM copy_items ORDER BY id")
            )
            self.assertIsNone(err)
            self.assertEqual(
                rows,
                [
                    ["1", "alpha", "first"],
                    ["2", None, "second"],
                    ["3", "gamma\t1", "line1\nline2"],
                ],
            )

            # COPY TO STDOUT streams rows back identically
            msgs = conn.simple_query("COPY copy_items TO STDOUT")
            self.assertEqual(msgs[0][0], b"H")  # CopyOutResponse
            out_fmt, out_ncols = struct.unpack("!BH", msgs[0][1][:3])
            self.assertEqual(out_fmt, 0)
            self.assertEqual(out_ncols, 3)
            self.assertEqual(struct.unpack("!HHH", msgs[0][1][3:9]), (0, 0, 0))

            copy_data = [p for t, p in msgs if t == b"d"]
            self.assertEqual(copy_data, data_lines)
            self.assertTrue(any(t == b"c" for t, _ in msgs))
            _, _, tags, err = _parse_rows(msgs)
            self.assertIsNone(err)
            self.assertEqual(tags, ["COPY 3"])

            # Explicit column list round-trip
            conn.send_query("COPY copy_items (id, note) FROM STDIN")
            tag, payload = conn.recv_msg()
            self.assertEqual(tag, b"G")
            _, col_ncols = struct.unpack("!BH", payload[:3])
            self.assertEqual(col_ncols, 2)
            conn.send_msg(b"d", b"4\t\\N\n")
            conn.send_msg(b"c", b"")
            msgs = conn.read_until_ready()
            _, _, tags, err = _parse_rows(msgs)
            self.assertIsNone(err)
            self.assertEqual(tags, ["COPY 1"])

            msgs = conn.simple_query("COPY copy_items (id, name, note) TO STDOUT")
            copy_data = [p for t, p in msgs if t == b"d"]
            self.assertEqual(copy_data, data_lines + [b"4\t\\N\t\\N\n"])
        finally:
            conn.close()

    def test_copy_fail_aborts_cleanly(self):
        conn = PgConn("127.0.0.1", self.port)
        try:
            _, _, _, err = _parse_rows(
                conn.simple_query("CREATE TABLE copy_fail_tbl (id INT, val TEXT)")
            )
            self.assertIsNone(err)

            conn.send_query("COPY copy_fail_tbl FROM STDIN")
            tag, _ = conn.recv_msg()
            self.assertEqual(tag, b"G")
            conn.send_msg(b"d", b"1\taborted\n")
            conn.send_msg(b"f", b"client cancelled copy\x00")

            msgs = conn.read_until_ready()
            _, _, _, err = _parse_rows(msgs)
            self.assertIsNotNone(err)
            self.assertEqual(err.get("C"), "57014")
            self.assertIn("client cancelled copy", err.get("M", ""))
            self.assertEqual(conn.tx_status, "I")

            # Table must remain empty and session must stay usable
            _, rows, _, err = _parse_rows(
                conn.simple_query("SELECT id, val FROM copy_fail_tbl")
            )
            self.assertIsNone(err)
            self.assertEqual(rows, [])
        finally:
            conn.close()


if __name__ == "__main__":
    unittest.main()
