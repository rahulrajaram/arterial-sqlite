#!/usr/bin/env python3
"""Tests for async cross-session LISTEN/NOTIFY delivery over epoll (ASQL_USE_URING=0)."""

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


def _parse_notification(payload: bytes):
    pid = struct.unpack("!I", payload[:4])[0]
    rest = payload[4:]
    chan_end = rest.index(b"\x00")
    channel = rest[:chan_end].decode("utf-8")
    pay_rest = rest[chan_end + 1 :]
    pay_end = pay_rest.index(b"\x00")
    body = pay_rest[:pay_end].decode("utf-8")
    return pid, channel, body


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

    def recv_msg(self, timeout=None):
        old = self.sock.gettimeout()
        if timeout is not None:
            self.sock.settimeout(timeout)
        try:
            hdr = _recv_exact(self.sock, 5)
            tag = hdr[:1]
            length = struct.unpack("!I", hdr[1:5])[0]
            assert length >= 4, f"invalid server message length {length}"
            return tag, _recv_exact(self.sock, length - 4)
        finally:
            if timeout is not None:
                self.sock.settimeout(old)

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


def _start_epoll_server(repo: str, db_path: str):
    arterial_bin = _find_arterial_bin()
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "server"
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = "127.0.0.1"
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = "1"
    env["ASQL_DIALECT"] = "pg"
    env["ASQL_USE_URING"] = "0"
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


class TestPgNotifyCrossSession(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.tmpdir = tempfile.TemporaryDirectory()
        cls.db_path = os.path.join(cls.tmpdir.name, "notify_cross.db")
        cls.proc, cls.port = _start_epoll_server(cls.repo, cls.db_path)

    @classmethod
    def tearDownClass(cls):
        if cls.proc.poll() is None:
            cls.proc.terminate()
            try:
                cls.proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls.proc.kill()
        cls.tmpdir.cleanup()

    def test_idle_listener_receives_async_notify(self):
        listener = PgConn("127.0.0.1", self.port)
        notifier = PgConn("127.0.0.1", self.port)
        try:
            msgs = listener.simple_query("LISTEN updates")
            self.assertEqual([t for t, _ in msgs], [b"C", b"Z"])

            # Listener sends no further queries; notifier fires on its own session.
            nmsgs = notifier.simple_query("NOTIFY updates, 'ping'")
            self.assertEqual([t for t, _ in nmsgs], [b"C", b"Z"])

            tag, payload = listener.recv_msg(timeout=3.0)
            self.assertEqual(tag, b"A")
            pid, channel, body = _parse_notification(payload)
            self.assertEqual(pid, notifier.pid)
            self.assertEqual(channel, "updates")
            self.assertEqual(body, "ping")
        finally:
            listener.close()
            notifier.close()

    def test_multiple_idle_listeners_receive_async_notify(self):
        l1 = PgConn("127.0.0.1", self.port)
        l2 = PgConn("127.0.0.1", self.port)
        notifier = PgConn("127.0.0.1", self.port)
        try:
            l1.simple_query("LISTEN broadcast")
            l2.simple_query("LISTEN broadcast")

            notifier.simple_query("NOTIFY broadcast, 'hello'")

            for listener in (l1, l2):
                tag, payload = listener.recv_msg(timeout=3.0)
                self.assertEqual(tag, b"A")
                pid, channel, body = _parse_notification(payload)
                self.assertEqual(pid, notifier.pid)
                self.assertEqual(channel, "broadcast")
                self.assertEqual(body, "hello")
        finally:
            l1.close()
            l2.close()
            notifier.close()


if __name__ == "__main__":
    unittest.main()
