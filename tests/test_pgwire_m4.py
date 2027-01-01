#!/usr/bin/env python3
"""M4 sealed oracle: concurrent PostgreSQL v3 wire protocol (pgwire) server tests.

Covers:
  - SSLRequest ('N') & StartupMessage (trust auth, ParameterStatus, BackendKeyData, ReadyForQuery)
  - Simple query protocol ('Q'): DDL, DML, SELECT, NULLs, UTF-8, multi-stmt, empty query, errors
  - Extended query protocol ('P','B','D','E','S','C','H'): params ($1..$n, NULLs), named stmts, pipelining
  - Partial reads (1-byte drip) and large result sets (500 rows)
  - Malformed packets (oversize length, unknown tag, truncated frame) -> server stays alive
  - Concurrent readers/writers (16 threads x 25 ops) & transaction isolation state
  - FD leak check (/proc/<pid>/fd) across 100 connections
  - Graceful SIGTERM shutdown
  - Optional real psql / psycopg checks when installed (explicitly logged if absent)
"""
import argparse
import concurrent.futures
import os
import resource
import shutil
import signal
import socket
import struct
import subprocess
import sys
import tempfile
import time

sys.path.insert(0, os.path.dirname(__file__))
from sqllogictest import DEFAULT_ARTERIAL


def _recv_exact(sock: socket.socket, n: int) -> bytes:
    buf = bytearray()
    while len(buf) < n:
        chunk = sock.recv(n - len(buf))
        if not chunk:
            raise ConnectionError(f"EOF after {len(buf)}/{n} bytes")
        buf.extend(chunk)
    return bytes(buf)


class PgConn:
    def __init__(
        self,
        host: str,
        port: int,
        user: str = "postgres",
        db: str = "arterial",
        timeout: float = 10.0,
        application_name: str = None,
        options: str = None,
        send_gssenc: bool = False,
    ):
        self.sock = socket.create_connection((host, port), timeout=timeout)
        self.sock.settimeout(timeout)
        self.params = {}
        self.tx_status = None
        self._startup(user, db, application_name=application_name, options=options, send_gssenc=send_gssenc)

    def _startup(self, user: str, db: str, application_name: str = None, options: str = None, send_gssenc: bool = False):
        if send_gssenc:
            # Test GSSENCRequest (80877104 = 0x04d21630) -> 'N'
            self.sock.sendall(struct.pack("!II", 8, 80877104))
            gss_reply = _recv_exact(self.sock, 1)
            assert gss_reply == b"N", f"expected GSSENC deny 'N', got {gss_reply!r}"

        # Test SSLRequest -> 'N'
        self.sock.sendall(struct.pack("!II", 8, 80877103))
        ssl_reply = _recv_exact(self.sock, 1)
        assert ssl_reply == b"N", f"expected SSL deny 'N', got {ssl_reply!r}"

        # Send StartupMessage v3.0 (196608)
        body = bytearray(struct.pack("!I", 196608))
        pairs = [("user", user), ("database", db)]
        if application_name is not None:
            pairs.append(("application_name", application_name))
        if options is not None:
            pairs.append(("options", options))
        for k, v in pairs:
            body.extend(k.encode("utf-8") + b"\x00" + v.encode("utf-8") + b"\x00")
        body.append(0)
        msg = struct.pack("!I", len(body) + 4) + bytes(body)
        self.sock.sendall(msg)

        saw_auth_ok = False
        while True:
            tag, payload = self.recv_msg()
            if tag == b"R":
                code = struct.unpack("!I", payload[:4])[0]
                assert code == 0, f"expected AuthenticationOk (0), got {code}"
                saw_auth_ok = True
            elif tag == b"S":
                k, v, _ = payload.split(b"\x00", 2)
                self.params[k.decode()] = v.decode()
            elif tag == b"K":
                assert len(payload) == 8
            elif tag == b"Z":
                self.tx_status = payload.decode("ascii")
                break
            elif tag == b"E":
                raise RuntimeError(f"startup error: {payload!r}")
        assert saw_auth_ok, "missing AuthenticationOk"
        assert self.tx_status == "I", f"expected ReadyForQuery 'I', got {self.tx_status!r}"

    def recv_msg(self):
        hdr = _recv_exact(self.sock, 5)
        tag = hdr[:1]
        length = struct.unpack("!I", hdr[1:5])[0]
        assert length >= 4, f"invalid server message length {length}"
        payload = _recv_exact(self.sock, length - 4)
        return tag, payload

    def send_msg(self, tag: bytes, payload: bytes, drip: bool = False):
        frame = tag + struct.pack("!I", len(payload) + 4) + payload
        if drip:
            for i in range(len(frame)):
                self.sock.sendall(frame[i : i + 1])
        else:
            self.sock.sendall(frame)

    def simple_query(self, sql: str, drip: bool = False):
        self.send_msg(b"Q", sql.encode("utf-8") + b"\x00", drip=drip)
        return self._read_until_ready()

    def _read_until_ready(self):
        msgs = []
        while True:
            tag, payload = self.recv_msg()
            msgs.append((tag, payload))
            if tag == b"Z":
                self.tx_status = payload.decode("ascii")
                return msgs

    def close(self):
        try:
            self.send_msg(b"X", b"")
        except OSError:
            pass
        try:
            self.sock.close()
        except OSError:
            pass


def _parse_rows(msgs):
    cols = []
    rows = []
    err = None
    tags = []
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
            err = p
    return cols, rows, tags, err


def _count_fds(pid: int) -> int:
    return len(os.listdir(f"/proc/{pid}/fd"))


def start_server(repo: str, db_path: str, workers: int = 2):
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "server"
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = "127.0.0.1"
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = str(workers)

    def _preexec():
        soft, hard = resource.getrlimit(resource.RLIMIT_NOFILE)
        target = min(65536, hard)
        if soft < target:
            resource.setrlimit(resource.RLIMIT_NOFILE, (target, hard))

    proc = subprocess.Popen(
        [DEFAULT_ARTERIAL, "run", os.path.join(repo, "load.lisp")],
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
    assert port is not None, "server did not emit READY <port>"
    return proc, port


def run_tests(repo: str, tmpdir: str):
    db_path = os.path.join(tmpdir, "pgwire.db")
    proc, port = start_server(repo, db_path, workers=2)
    optional_skips = []
    try:
        # 1. Simple query protocol + UTF-8 + NULL + empty + multi-stmt + drip read.
        c = PgConn("127.0.0.1", port)
        try:
            assert "server_version" in c.params
            _, _, tags, err = _parse_rows(c.simple_query("CREATE TABLE items (id INTEGER PRIMARY KEY, name TEXT, qty INTEGER)"))
            assert err is None and any(t.startswith("CREATE") for t in tags), (tags, err)
            _, _, _, err = _parse_rows(c.simple_query("INSERT INTO items (id, name, qty) VALUES (1, 'λ-widget', 10), (2, NULL, 20)"))
            assert err is None
            cols, rows, tags, err = _parse_rows(c.simple_query("SELECT id, name, qty FROM items ORDER BY id ASC", drip=True))
            assert err is None and cols == ["id", "name", "qty"]
            assert rows == [["1", "λ-widget", "10"], ["2", None, "20"]], rows
            # Empty query
            msgs = c.simple_query("")
            assert any(t == b"I" for t, _ in msgs), f"expected EmptyQueryResponse, got {msgs}"
            # Error recovery keeps session alive
            _, _, _, err = _parse_rows(c.simple_query("SELECT * FROM does_not_exist"))
            assert err is not None and c.tx_status == "I"
            _, rows, _, err = _parse_rows(c.simple_query("SELECT 42"))
            assert err is None and rows == [["42"]]
        finally:
            c.close()
        print("  [PASS] simple_query_and_drip")

        # 2. Extended query protocol (P/B/D/E/S/C) + pipelining in one sendall.
        c = PgConn("127.0.0.1", port)
        try:
            parse_p = b"stmt1\x00SELECT id, name, qty FROM items WHERE id = $1\x00" + struct.pack("!H", 0)
            bind_p = b"\x00stmt1\x00" + struct.pack("!HH", 0, 1) + struct.pack("!i", 1) + b"1" + struct.pack("!H", 0)
            desc_p = b"P\x00"
            exec_p = b"\x00" + struct.pack("!I", 0)
            close_p = b"Sstmt1\x00"
            # Send entire pipeline in a single TCP write.
            pipeline = (
                b"P" + struct.pack("!I", len(parse_p) + 4) + parse_p
                + b"B" + struct.pack("!I", len(bind_p) + 4) + bind_p
                + b"D" + struct.pack("!I", len(desc_p) + 4) + desc_p
                + b"E" + struct.pack("!I", len(exec_p) + 4) + exec_p
                + b"C" + struct.pack("!I", len(close_p) + 4) + close_p
                + b"S" + struct.pack("!I", 4)
            )
            c.sock.sendall(pipeline)
            msgs = c._read_until_ready()
            msg_tags = [t for t, _ in msgs]
            assert b"1" in msg_tags and b"2" in msg_tags and b"3" in msg_tags, msg_tags
            _, rows, _, err = _parse_rows(msgs)
            assert err is None and rows == [["1", "λ-widget", "10"]], (rows, err)

            # NULL parameter bind
            parse2 = b"\x00INSERT INTO items (id, name, qty) VALUES ($1, $2, $3)\x00" + struct.pack("!H", 0)
            bind2 = (
                b"\x00\x00" + struct.pack("!HH", 0, 3)
                + struct.pack("!i", 1) + b"3"
                + struct.pack("!i", -1)
                + struct.pack("!i", 2) + b"30"
                + struct.pack("!H", 0)
            )
            c.send_msg(b"P", parse2)
            c.send_msg(b"B", bind2)
            c.send_msg(b"E", b"\x00" + struct.pack("!I", 0))
            c.send_msg(b"S", b"")
            msgs2 = c._read_until_ready()
            _, _, _, err2 = _parse_rows(msgs2)
            assert err2 is None, err2
        finally:
            c.close()
        print("  [PASS] extended_query_and_pipeline")

        # 3. Large result set (500 rows).
        c = PgConn("127.0.0.1", port)
        try:
            assert _parse_rows(c.simple_query("CREATE TABLE big (id INTEGER PRIMARY KEY, pad TEXT)"))[3] is None
            assert _parse_rows(c.simple_query("BEGIN"))[3] is None
            for i in range(1, 501):
                assert _parse_rows(c.simple_query(f"INSERT INTO big (id, pad) VALUES ({i}, 'payload-{i:04d}-abcdefghij')"))[3] is None
            assert _parse_rows(c.simple_query("COMMIT"))[3] is None
            _, rows, _, err = _parse_rows(c.simple_query("SELECT id, pad FROM big ORDER BY id ASC"))
            assert err is None and len(rows) == 500 and rows[0][0] == "1" and rows[499][0] == "500"
        finally:
            c.close()
        print("  [PASS] large_result_set_500")

        # 4. Malformed packets must not crash server.
        s_bad1 = socket.create_connection(("127.0.0.1", port), timeout=5)
        s_bad1.sendall(struct.pack("!II", 80000000, 196608))  # oversize startup
        s_bad1.close()

        s_bad2 = socket.create_connection(("127.0.0.1", port), timeout=5)
        s_bad2.sendall(struct.pack("!II", 8, 99999999))  # bogus protocol version
        s_bad2.close()

        c = PgConn("127.0.0.1", port)
        try:
            c.send_msg(b"?", b"junk")  # unknown msg tag
            msgs = c._read_until_ready()
            assert any(t == b"E" for t, _ in msgs), f"expected ErrorResponse on bad tag, got {msgs}"
            _, rows, _, err = _parse_rows(c.simple_query("SELECT 7"))
            assert err is None and rows == [["7"]]
        finally:
            c.close()
        assert proc.poll() is None, "server crashed after malformed frames"
        print("  [PASS] malformed_frames_survive")

        # 5. Concurrent readers & writers + per-connection tx state.
        def worker(wid: int):
            conn = PgConn("127.0.0.1", port, timeout=60.0)
            try:
                for step in range(25):
                    if step % 5 == 0:
                        _, _, _, e = _parse_rows(conn.simple_query("BEGIN"))
                        assert e is None and conn.tx_status == "T"
                        rid = 1000 + wid * 100 + step
                        _, _, _, e = _parse_rows(conn.simple_query(f"INSERT INTO items (id, name, qty) VALUES ({rid}, 'w{wid}', {step})"))
                        assert e is None
                        _, _, _, e = _parse_rows(conn.simple_query("COMMIT"))
                        assert e is None and conn.tx_status == "I"
                    else:
                        _, rows, _, e = _parse_rows(conn.simple_query("SELECT COUNT(*) FROM items"))
                        assert e is None and int(rows[0][0]) >= 3
            finally:
                conn.close()

        with concurrent.futures.ThreadPoolExecutor(max_workers=16) as pool:
            futs = [pool.submit(worker, i) for i in range(16)]
            for f in futs:
                f.result()
        c = PgConn("127.0.0.1", port)
        try:
            _, rows, _, err = _parse_rows(c.simple_query("SELECT COUNT(*) FROM items WHERE id >= 1000"))
            assert err is None and int(rows[0][0]) == 16 * 5, rows
        finally:
            c.close()
        print("  [PASS] concurrent_16x25")

        # 6. FD leak check across 100 short-lived connections.
        fd_before = _count_fds(proc.pid)
        for _ in range(100):
            conn = PgConn("127.0.0.1", port)
            _, rows, _, err = _parse_rows(conn.simple_query("SELECT 1"))
            assert err is None and rows == [["1"]]
            conn.close()
        time.sleep(0.25)
        fd_after = _count_fds(proc.pid)
        assert fd_after <= fd_before + 2, f"FD leak detected: before={fd_before}, after={fd_after}"
        print(f"  [PASS] fd_leak_check (before={fd_before}, after={fd_after})")

        # 6b. Wave 1 wire compliance checks:
        #     - GSSENCRequest -> 'N' + startup succeeds
        #     - ParameterStatus set (server_encoding, TimeZone, is_superuser, application_name, ...)
        #     - Execute max_rows pagination with PortalSuspended ('s')
        #     - Explicit text OID 25 param preserves leading zeros ("00123")
        #     - Error inside BEGIN sets ReadyForQuery 'E' until ROLLBACK restores 'I'
        c = PgConn(
            "127.0.0.1",
            port,
            user="appuser",
            db="arterial",
            application_name="s2-test-app",
            options="-c search_path=public",
            send_gssenc=True,
        )
        try:
            for key in (
                "server_version",
                "server_encoding",
                "client_encoding",
                "DateStyle",
                "TimeZone",
                "integer_datetimes",
                "standard_conforming_strings",
                "is_superuser",
                "session_authorization",
                "intervalstyle",
                "default_transaction_read_only",
                "application_name",
            ):
                assert key in c.params, f"missing ParameterStatus {key!r}: {c.params}"
            assert c.params["server_encoding"] == "UTF8", c.params
            assert c.params["TimeZone"] == "UTC", c.params
            assert c.params["is_superuser"] == "on", c.params
            assert c.params["application_name"] == "s2-test-app", c.params
            assert c.params["session_authorization"] == "appuser", c.params

            # Execute max_rows=2 pagination across 5 rows (3 executes)
            parse_p = b"page_stmt\x00SELECT id FROM big WHERE id <= 5 ORDER BY id ASC\x00" + struct.pack("!H", 0)
            bind_p = b"page_portal\x00page_stmt\x00" + struct.pack("!HHH", 0, 0, 0)
            c.send_msg(b"P", parse_p)
            c.send_msg(b"B", bind_p)
            c.send_msg(b"S", b"")
            msgs = c._read_until_ready()
            assert _parse_rows(msgs)[3] is None, msgs

            collected = []
            end_tags = []
            for _ in range(3):
                c.send_msg(b"E", b"page_portal\x00" + struct.pack("!I", 2))
                c.send_msg(b"S", b"")
                msgs = c._read_until_ready()
                _, batch, _, err = _parse_rows(msgs)
                assert err is None, msgs
                collected.extend(batch)
                tags_seen = [t for t, _ in msgs]
                if b"s" in tags_seen:
                    end_tags.append(b"s")
                elif b"C" in tags_seen:
                    end_tags.append(b"C")
                else:
                    raise AssertionError(f"expected PortalSuspended or CommandComplete, got {tags_seen}")
            assert end_tags == [b"s", b"s", b"C"], end_tags
            assert collected == [["1"], ["2"], ["3"], ["4"], ["5"]], collected

            # Explicit text OID 25 preserves "00123" without integer coercion
            parse_txt = b"txt_stmt\x00SELECT $1\x00" + struct.pack("!HI", 1, 25)
            val = b"00123"
            bind_txt = b"\x00txt_stmt\x00" + struct.pack("!HH", 0, 1) + struct.pack("!i", len(val)) + val + struct.pack("!H", 0)
            c.send_msg(b"P", parse_txt)
            c.send_msg(b"B", bind_txt)
            c.send_msg(b"E", b"\x00" + struct.pack("!I", 0))
            c.send_msg(b"S", b"")
            msgs = c._read_until_ready()
            _, rows, _, err = _parse_rows(msgs)
            assert err is None and rows == [["00123"]], (rows, err)

            # Error inside BEGIN sets ReadyForQuery 'E' until ROLLBACK restores 'I'
            _, _, _, err = _parse_rows(c.simple_query("BEGIN"))
            assert err is None and c.tx_status == "T", c.tx_status
            _, _, _, err = _parse_rows(c.simple_query("SELECT * FROM does_not_exist_tx"))
            assert err is not None and c.tx_status == "E", f"expected tx status 'E', got {c.tx_status!r}"
            _, _, _, err = _parse_rows(c.simple_query("ROLLBACK"))
            assert err is None and c.tx_status == "I", f"expected tx status 'I', got {c.tx_status!r}"
        finally:
            c.close()
        print("  [PASS] wave1_pgwire_compliance")

        # 7. Optional real psql / psycopg checks.
        psql = shutil.which("psql")
        if psql:
            r = subprocess.run(
                [psql, "-h", "127.0.0.1", "-p", str(port), "-U", "postgres", "-d", "arterial", "-t", "-A", "-c", "SELECT 1+2"],
                capture_output=True, text=True, timeout=10,
            )
            assert r.returncode == 0 and r.stdout.strip() == "3", (r.returncode, r.stdout, r.stderr)
            print("  [PASS] real_psql")
        else:
            optional_skips.append("psql not installed on PATH")
            print("  [SKIP_OPTIONAL] psql not installed on PATH")

        try:
            import psycopg  # type: ignore
            with psycopg.connect(f"host=127.0.0.1 port={port} user=postgres dbname=arterial") as pconn:
                with pconn.cursor() as cur:
                    cur.execute("SELECT %s::integer + %s::integer", (10, 32))
                    assert cur.fetchone() == (42,)
            print("  [PASS] real_psycopg")
        except ImportError:
            optional_skips.append("python psycopg not installed")
            print("  [SKIP_OPTIONAL] python psycopg not installed")

        # 8. Graceful shutdown on SIGTERM.
        proc.send_signal(signal.SIGTERM)
        rc = proc.wait(timeout=30)
        assert rc == 0, f"expected clean SIGTERM exit 0, got {rc}"
        print("  [PASS] graceful_sigterm_shutdown")
        print(f"M4 pgwire tests: ALL CORE PASSED (optional_skips={len(optional_skips)})")
    finally:
        if proc.poll() is None:
            proc.kill()
            proc.wait(timeout=5)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--repo", default=".")
    args = ap.parse_args()
    tmpdir = tempfile.mkdtemp(prefix="asql_m4_", dir=os.environ.get("TMPDIR", "/tmp"))
    try:
        run_tests(args.repo, tmpdir)
    finally:
        shutil.rmtree(tmpdir, ignore_errors=True)


if __name__ == "__main__":
    main()
