#!/usr/bin/env python3
"""M5 prepared-bound benchmark: arterial-sql (pgwire v3) vs tuned sqlite3.

Compares arterial-sql (resolved via ARTERIAL_BIN or PATH) against Python
sqlite3 tuned with:
  PRAGMA journal_mode=WAL;
  PRAGMA synchronous=NORMAL;
  PRAGMA mmap_size=268435456;
  PRAGMA cache_size=-65536;

Workloads (8 core prepared-bound shapes):
  1. point_select_pk           - SELECT by indexed PRIMARY KEY
  2. seq_scan_agg              - Full table scan with COUNT(*), SUM(v)
  3. range_scan_order_limit    - Indexed range scan with ORDER BY ... LIMIT 20
  4. single_insert_autocommit  - Single-row INSERT (autocommit)
  5. batched_insert_tx         - Batched INSERT inside explicit BEGIN/COMMIT
  6. single_update_pk          - Single-row UPDATE by PRIMARY KEY
  7. single_delete_pk          - Single-row DELETE by PRIMARY KEY
  8. join_inner_pk             - INNER JOIN on indexed PRIMARY KEY
"""
import argparse
import json
import os
import resource
import shutil
import signal
import socket
import sqlite3
import struct
import subprocess
import sys
import tempfile
import time
from typing import Dict, List, Optional, Tuple


DEFAULT_BATCH_SIZE = 50
SQLITE_TUNING_PRAGMAS = (
    "PRAGMA journal_mode=WAL",
    "PRAGMA synchronous=NORMAL",
    "PRAGMA mmap_size=268435456",
    "PRAGMA cache_size=-65536",
)


def _resolve_arterial_bin() -> str:
    env_bin = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL")
    if env_bin:
        resolved = shutil.which(env_bin) or env_bin
        if os.path.isfile(resolved) and os.access(resolved, os.X_OK):
            return os.path.realpath(resolved)
        raise FileNotFoundError(f"ARTERIAL_BIN is not executable: {env_bin}")
    found = shutil.which("arterial")
    if found:
        return os.path.realpath(found)
    raise FileNotFoundError("Could not find 'arterial' binary; set ARTERIAL_BIN or add it to PATH.")


def _probe_arterial_version(arterial_bin: str) -> str:
    try:
        proc = subprocess.run(
            [arterial_bin, "--version"],
            capture_output=True,
            text=True,
            timeout=5,
        )
        out = (proc.stdout or proc.stderr or "").strip().splitlines()
        if proc.returncode == 0 and out:
            return out[0]
    except (OSError, subprocess.SubprocessError):
        pass
    return "unknown"


def _percentile(samples: List[float], pct: float) -> float:
    if not samples:
        return 0.0
    s = sorted(samples)
    idx = (pct / 100.0) * (len(s) - 1)
    lo = int(idx)
    hi = min(lo + 1, len(s) - 1)
    frac = idx - lo
    return s[lo] * (1.0 - frac) + s[hi] * frac


def _summarize(latencies_ms: List[float], total_ops: int, total_wall_s: float) -> Dict[str, float]:
    ops_per_sec = (total_ops / total_wall_s) if total_wall_s > 0 else 0.0
    return {
        "ops": total_ops,
        "wall_ms": round(total_wall_s * 1000.0, 3),
        "ops_per_sec": round(ops_per_sec, 1),
        "median_ms": round(_percentile(latencies_ms, 50.0), 4),
        "p95_ms": round(_percentile(latencies_ms, 95.0), 4),
    }


def _recv_exact(sock: socket.socket, n: int) -> bytes:
    buf = bytearray()
    while len(buf) < n:
        chunk = sock.recv(n - len(buf))
        if not chunk:
            raise ConnectionError(f"EOF after {len(buf)}/{n} bytes")
        buf.extend(chunk)
    return bytes(buf)


def _format_error(payload: bytes) -> str:
    parts = {}
    for field in payload.split(b"\x00"):
        if field:
            parts[chr(field[0])] = field[1:].decode("utf-8", errors="replace")
    code = parts.get("C", "")
    msg = parts.get("M", repr(payload))
    return f"[{code}] {msg}" if code else msg


def _parse_rows(msgs: List[Tuple[bytes, bytes]]) -> Tuple[List[List[Optional[str]]], Optional[str]]:
    rows: List[List[Optional[str]]] = []
    err: Optional[str] = None
    for tag, p in msgs:
        if tag == b"D":
            ncols = struct.unpack("!H", p[:2])[0]
            off = 2
            row: List[Optional[str]] = []
            for _ in range(ncols):
                fl = struct.unpack("!i", p[off : off + 4])[0]
                off += 4
                if fl == -1:
                    row.append(None)
                else:
                    row.append(p[off : off + fl].decode("utf-8"))
                    off += fl
            rows.append(row)
        elif tag == b"E":
            err = _format_error(p)
    return rows, err


class PgPreparedClient:
    """Minimal pgwire v3 client with prepared-statement extended protocol helpers."""

    def __init__(self, host: str, port: int, timeout: float = 30.0):
        self.sock = socket.create_connection((host, port), timeout=timeout)
        self.sock.settimeout(timeout)
        self.sock.setsockopt(socket.IPPROTO_TCP, socket.TCP_NODELAY, 1)
        self.params: Dict[str, str] = {}
        self._startup("postgres", "arterial")

    def _startup(self, user: str, db: str) -> None:
        self.sock.sendall(struct.pack("!II", 8, 80877103))
        reply = _recv_exact(self.sock, 1)
        if reply != b"N":
            raise RuntimeError(f"expected SSL deny 'N', got {reply!r}")

        body = bytearray(struct.pack("!I", 196608))
        for k, v in (("user", user), ("database", db)):
            body.extend(k.encode("utf-8") + b"\x00" + v.encode("utf-8") + b"\x00")
        body.append(0)
        self.sock.sendall(struct.pack("!I", len(body) + 4) + bytes(body))

        saw_auth_ok = False
        while True:
            tag, payload = self.recv_msg()
            if tag == b"R":
                code = struct.unpack("!I", payload[:4])[0]
                if code != 0:
                    raise RuntimeError(f"unexpected auth code: {code}")
                saw_auth_ok = True
            elif tag == b"S":
                k, v, _ = payload.split(b"\x00", 2)
                self.params[k.decode("utf-8")] = v.decode("utf-8")
            elif tag == b"Z":
                break
            elif tag == b"E":
                raise RuntimeError(f"startup error: {_format_error(payload)}")
        if not saw_auth_ok:
            raise RuntimeError("missing AuthenticationOk")

    def recv_msg(self) -> Tuple[bytes, bytes]:
        hdr = _recv_exact(self.sock, 5)
        tag = hdr[:1]
        length = struct.unpack("!I", hdr[1:5])[0]
        if length < 4:
            raise RuntimeError(f"invalid server message length {length}")
        payload = _recv_exact(self.sock, length - 4)
        return tag, payload

    def send_msg(self, tag: bytes, payload: bytes) -> None:
        self.sock.sendall(tag + struct.pack("!I", len(payload) + 4) + payload)

    def _read_until_ready(self) -> List[Tuple[bytes, bytes]]:
        msgs: List[Tuple[bytes, bytes]] = []
        while True:
            tag, payload = self.recv_msg()
            msgs.append((tag, payload))
            if tag == b"Z":
                return msgs

    def simple_query(self, sql: str) -> List[List[Optional[str]]]:
        self.send_msg(b"Q", sql.encode("utf-8") + b"\x00")
        rows, err = _parse_rows(self._read_until_ready())
        if err is not None:
            raise RuntimeError(f"SQL failed ({sql!r}): {err}")
        return rows

    def prepare(self, name: str, sql: str) -> None:
        parse_p = name.encode("utf-8") + b"\x00" + sql.encode("utf-8") + b"\x00" + struct.pack("!H", 0)
        self.send_msg(b"P", parse_p)
        self.send_msg(b"S", b"")
        msgs = self._read_until_ready()
        _, err = _parse_rows(msgs)
        if err is not None:
            raise RuntimeError(f"PREPARE {name} failed ({sql!r}): {err}")

    def exec_prepared(self, name: str, params: Tuple[object, ...]) -> List[List[Optional[str]]]:
        buf = bytearray(b"\x00" + name.encode("utf-8") + b"\x00")
        buf.extend(struct.pack("!HH", 0, len(params)))
        for val in params:
            if val is None:
                buf.extend(struct.pack("!i", -1))
            else:
                raw = str(val).encode("utf-8")
                buf.extend(struct.pack("!i", len(raw)))
                buf.extend(raw)
        buf.extend(struct.pack("!H", 0))

        bind_p = bytes(buf)
        exec_p = b"\x00" + struct.pack("!I", 0)
        pipeline = (
            b"B" + struct.pack("!I", len(bind_p) + 4) + bind_p
            + b"E" + struct.pack("!I", len(exec_p) + 4) + exec_p
            + b"S" + struct.pack("!I", 4)
        )
        self.sock.sendall(pipeline)
        rows, err = _parse_rows(self._read_until_ready())
        if err is not None:
            raise RuntimeError(f"EXECUTE {name}({params!r}) failed: {err}")
        return rows

    def close(self) -> None:
        try:
            self.send_msg(b"X", b"")
        except OSError:
            pass
        try:
            self.sock.close()
        except OSError:
            pass


def _start_arterial_server(
    arterial_bin: str,
    repo: str,
    db_path: str,
    workers: int,
    dialect: Optional[str],
) -> Tuple[subprocess.Popen, int]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "server"
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = "127.0.0.1"
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = str(workers)
    if dialect:
        env["ASQL_DIALECT"] = dialect

    def _preexec() -> None:
        soft, hard = resource.getrlimit(resource.RLIMIT_NOFILE)
        target = min(65536, hard)
        if soft < target:
            resource.setrlimit(resource.RLIMIT_NOFILE, (target, hard))

    proc = subprocess.Popen(
        [arterial_bin, "run", os.path.join(repo, "load.lisp")],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        preexec_fn=_preexec,
    )
    deadline = time.monotonic() + 60.0
    port: Optional[int] = None
    while time.monotonic() < deadline:
        line = proc.stdout.readline()
        if not line:
            stderr = proc.stderr.read().decode("utf-8", errors="replace")
            raise RuntimeError(f"arterial server exited early: rc={proc.poll()} stderr={stderr}")
        text = line.decode("utf-8", errors="replace").strip()
        if text.startswith("READY "):
            port = int(text.split()[1])
            break
    if port is None:
        proc.kill()
        raise RuntimeError("arterial server did not emit READY <port>")
    return proc, port


def _stop_server(proc: subprocess.Popen) -> None:
    if proc.poll() is None:
        proc.send_signal(signal.SIGTERM)
        try:
            proc.wait(timeout=5)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=5)


def bench_sqlite(
    db_path: str,
    rows: int,
    iters: int,
    warmup: int,
    batch_size: int,
) -> Dict[str, Dict[str, float]]:
    conn = sqlite3.connect(db_path)
    conn.isolation_level = None
    try:
        for pragma in SQLITE_TUNING_PRAGMAS:
            conn.execute(pragma)

        conn.execute("CREATE TABLE bench_a (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER, payload TEXT)")
        conn.execute("CREATE TABLE bench_b (id INTEGER PRIMARY KEY, a_id INTEGER, w INTEGER)")
        conn.execute("CREATE INDEX idx_bench_a_k ON bench_a (k)")

        # Seed base rows in a transaction.
        conn.execute("BEGIN")
        for i in range(1, rows + 1):
            conn.execute(
                "INSERT INTO bench_a (id, k, v, payload) VALUES (?, ?, ?, ?)",
                (i, i % 100, i * 3, f"row-{i}"),
            )
            conn.execute(
                "INSERT INTO bench_b (id, a_id, w) VALUES (?, ?, ?)",
                (i, i, i * 5),
            )
        conn.execute("COMMIT")

        results: Dict[str, Dict[str, float]] = {}

        # 1. Point SELECT by PK
        sql_pt = "SELECT id, k, v, payload FROM bench_a WHERE id = ?"
        for i in range(warmup):
            assert conn.execute(sql_pt, ((i % rows) + 1,)).fetchone() is not None
        lats = []
        t_all = time.perf_counter()
        for i in range(iters):
            t0 = time.perf_counter()
            row = conn.execute(sql_pt, ((i % rows) + 1,)).fetchone()
            lats.append((time.perf_counter() - t0) * 1000.0)
            assert row is not None
        results["point_select_pk"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 2. Sequential scan / aggregate
        sql_agg = "SELECT COUNT(*), SUM(v) FROM bench_a"
        for _ in range(warmup):
            assert conn.execute(sql_agg).fetchone()[0] == rows
        lats = []
        t_all = time.perf_counter()
        for _ in range(iters):
            t0 = time.perf_counter()
            res = conn.execute(sql_agg).fetchone()
            lats.append((time.perf_counter() - t0) * 1000.0)
            assert res[0] == rows
        results["seq_scan_agg"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 3. Range scan with ORDER BY ... LIMIT
        sql_rng = "SELECT id, v FROM bench_a WHERE k >= ? ORDER BY k ASC, id ASC LIMIT 20"
        for i in range(warmup):
            assert len(conn.execute(sql_rng, (i % 80,)).fetchall()) > 0
        lats = []
        t_all = time.perf_counter()
        for i in range(iters):
            t0 = time.perf_counter()
            out = conn.execute(sql_rng, (i % 80,)).fetchall()
            lats.append((time.perf_counter() - t0) * 1000.0)
            assert len(out) > 0
        results["range_scan_order_limit"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 4. Single-row INSERT (autocommit)
        sql_ins = "INSERT INTO bench_a (id, k, v, payload) VALUES (?, ?, ?, ?)"
        next_id = rows + 1
        for _ in range(warmup):
            conn.execute(sql_ins, (next_id, next_id % 100, next_id * 3, f"ins-{next_id}"))
            next_id += 1
        ins_start_id = next_id
        lats = []
        t_all = time.perf_counter()
        for _ in range(iters):
            t0 = time.perf_counter()
            conn.execute(sql_ins, (next_id, next_id % 100, next_id * 3, f"ins-{next_id}"))
            lats.append((time.perf_counter() - t0) * 1000.0)
            next_id += 1
        results["single_insert_autocommit"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 5. Batched INSERT (explicit transaction)
        n_batches = max(1, iters // batch_size)
        warmup_batches = max(1, warmup // batch_size)
        for _ in range(warmup_batches):
            conn.execute("BEGIN")
            for _ in range(batch_size):
                conn.execute(sql_ins, (next_id, next_id % 100, next_id * 3, f"bat-{next_id}"))
                next_id += 1
            conn.execute("COMMIT")
        lats = []
        total_batched_rows = 0
        t_all = time.perf_counter()
        for _ in range(n_batches):
            t0 = time.perf_counter()
            conn.execute("BEGIN")
            for _ in range(batch_size):
                conn.execute(sql_ins, (next_id, next_id % 100, next_id * 3, f"bat-{next_id}"))
                next_id += 1
            conn.execute("COMMIT")
            lats.append((time.perf_counter() - t0) * 1000.0)
            total_batched_rows += batch_size
        results["batched_insert_tx"] = _summarize(lats, total_batched_rows, time.perf_counter() - t_all)

        # 6. Single-row UPDATE by PK
        sql_upd = "UPDATE bench_a SET v = ? WHERE id = ?"
        for i in range(warmup):
            conn.execute(sql_upd, (i + 100000, (i % rows) + 1))
        lats = []
        t_all = time.perf_counter()
        for i in range(iters):
            t0 = time.perf_counter()
            conn.execute(sql_upd, (i + 200000, (i % rows) + 1))
            lats.append((time.perf_counter() - t0) * 1000.0)
        results["single_update_pk"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 7. Single-row DELETE by PK (using rows inserted in step 4 + extra if needed)
        del_ids = list(range(ins_start_id, ins_start_id + iters))
        sql_del = "DELETE FROM bench_a WHERE id = ?"
        for i in range(warmup):
            wid = rows + 1 + i
            conn.execute(sql_del, (wid,))
        lats = []
        t_all = time.perf_counter()
        for did in del_ids:
            t0 = time.perf_counter()
            conn.execute(sql_del, (did,))
            lats.append((time.perf_counter() - t0) * 1000.0)
        results["single_delete_pk"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 8. Join query (INNER JOIN on indexed PK)
        sql_join = "SELECT COUNT(*), SUM(bench_a.v + bench_b.w) FROM bench_a INNER JOIN bench_b ON bench_a.id = bench_b.id"
        for _ in range(warmup):
            assert conn.execute(sql_join).fetchone()[0] == rows
        lats = []
        t_all = time.perf_counter()
        for _ in range(iters):
            t0 = time.perf_counter()
            res = conn.execute(sql_join).fetchone()
            lats.append((time.perf_counter() - t0) * 1000.0)
            assert res[0] == rows
        results["join_inner_pk"] = _summarize(lats, iters, time.perf_counter() - t_all)

        return results
    finally:
        conn.close()


def bench_arterial(
    arterial_bin: str,
    repo: str,
    db_path: str,
    rows: int,
    iters: int,
    warmup: int,
    batch_size: int,
    workers: int,
    dialect: Optional[str],
) -> Tuple[Dict[str, Dict[str, float]], str]:
    proc, port = _start_arterial_server(arterial_bin, repo, db_path, workers=workers, dialect=dialect)
    client: Optional[PgPreparedClient] = None
    try:
        client = PgPreparedClient("127.0.0.1", port)
        server_version = client.params.get("server_version", "unknown")

        client.simple_query("CREATE TABLE bench_a (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER, payload TEXT)")
        client.simple_query("CREATE TABLE bench_b (id INTEGER PRIMARY KEY, a_id INTEGER, w INTEGER)")
        client.simple_query("CREATE INDEX idx_bench_a_k ON bench_a (k)")

        client.prepare("p_ins_a", "INSERT INTO bench_a (id, k, v, payload) VALUES ($1, $2, $3, $4)")
        client.prepare("p_ins_b", "INSERT INTO bench_b (id, a_id, w) VALUES ($1, $2, $3)")
        client.prepare("p_sel", "SELECT id, k, v, payload FROM bench_a WHERE id = $1")
        client.prepare("p_agg", "SELECT COUNT(*), SUM(v) FROM bench_a")
        client.prepare("p_rng", "SELECT id, v FROM bench_a WHERE k >= $1 ORDER BY k ASC, id ASC LIMIT 20")
        client.prepare("p_upd", "UPDATE bench_a SET v = $1 WHERE id = $2")
        client.prepare("p_del", "DELETE FROM bench_a WHERE id = $1")
        client.prepare(
            "p_join",
            "SELECT COUNT(*), SUM(bench_a.v + bench_b.w) FROM bench_a INNER JOIN bench_b ON bench_a.id = bench_b.id",
        )

        # Seed base rows in a transaction.
        client.simple_query("BEGIN")
        for i in range(1, rows + 1):
            client.exec_prepared("p_ins_a", (i, i % 100, i * 3, f"row-{i}"))
            client.exec_prepared("p_ins_b", (i, i, i * 5))
        client.simple_query("COMMIT")

        results: Dict[str, Dict[str, float]] = {}

        # 1. Point SELECT by PK
        for i in range(warmup):
            assert len(client.exec_prepared("p_sel", ((i % rows) + 1,))) == 1
        lats = []
        t_all = time.perf_counter()
        for i in range(iters):
            t0 = time.perf_counter()
            out = client.exec_prepared("p_sel", ((i % rows) + 1,))
            lats.append((time.perf_counter() - t0) * 1000.0)
            assert len(out) == 1
        results["point_select_pk"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 2. Sequential scan / aggregate
        for _ in range(warmup):
            assert int(client.exec_prepared("p_agg", ())[0][0]) == rows
        lats = []
        t_all = time.perf_counter()
        for _ in range(iters):
            t0 = time.perf_counter()
            out = client.exec_prepared("p_agg", ())
            lats.append((time.perf_counter() - t0) * 1000.0)
            assert int(out[0][0]) == rows
        results["seq_scan_agg"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 3. Range scan with ORDER BY ... LIMIT
        for i in range(warmup):
            assert len(client.exec_prepared("p_rng", (i % 80,))) > 0
        lats = []
        t_all = time.perf_counter()
        for i in range(iters):
            t0 = time.perf_counter()
            out = client.exec_prepared("p_rng", (i % 80,))
            lats.append((time.perf_counter() - t0) * 1000.0)
            assert len(out) > 0
        results["range_scan_order_limit"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 4. Single-row INSERT (autocommit)
        next_id = rows + 1
        for _ in range(warmup):
            client.exec_prepared("p_ins_a", (next_id, next_id % 100, next_id * 3, f"ins-{next_id}"))
            next_id += 1
        ins_start_id = next_id
        lats = []
        t_all = time.perf_counter()
        for _ in range(iters):
            t0 = time.perf_counter()
            client.exec_prepared("p_ins_a", (next_id, next_id % 100, next_id * 3, f"ins-{next_id}"))
            lats.append((time.perf_counter() - t0) * 1000.0)
            next_id += 1
        results["single_insert_autocommit"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 5. Batched INSERT (explicit transaction)
        n_batches = max(1, iters // batch_size)
        warmup_batches = max(1, warmup // batch_size)
        for _ in range(warmup_batches):
            client.simple_query("BEGIN")
            for _ in range(batch_size):
                client.exec_prepared("p_ins_a", (next_id, next_id % 100, next_id * 3, f"bat-{next_id}"))
                next_id += 1
            client.simple_query("COMMIT")
        lats = []
        total_batched_rows = 0
        t_all = time.perf_counter()
        for _ in range(n_batches):
            t0 = time.perf_counter()
            client.simple_query("BEGIN")
            for _ in range(batch_size):
                client.exec_prepared("p_ins_a", (next_id, next_id % 100, next_id * 3, f"bat-{next_id}"))
                next_id += 1
            client.simple_query("COMMIT")
            lats.append((time.perf_counter() - t0) * 1000.0)
            total_batched_rows += batch_size
        results["batched_insert_tx"] = _summarize(lats, total_batched_rows, time.perf_counter() - t_all)

        # 6. Single-row UPDATE by PK
        for i in range(warmup):
            client.exec_prepared("p_upd", (i + 100000, (i % rows) + 1))
        lats = []
        t_all = time.perf_counter()
        for i in range(iters):
            t0 = time.perf_counter()
            client.exec_prepared("p_upd", (i + 200000, (i % rows) + 1))
            lats.append((time.perf_counter() - t0) * 1000.0)
        results["single_update_pk"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 7. Single-row DELETE by PK
        del_ids = list(range(ins_start_id, ins_start_id + iters))
        for i in range(warmup):
            client.exec_prepared("p_del", (rows + 1 + i,))
        lats = []
        t_all = time.perf_counter()
        for did in del_ids:
            t0 = time.perf_counter()
            client.exec_prepared("p_del", (did,))
            lats.append((time.perf_counter() - t0) * 1000.0)
        results["single_delete_pk"] = _summarize(lats, iters, time.perf_counter() - t_all)

        # 8. Join query (INNER JOIN on indexed PK)
        for _ in range(warmup):
            assert int(client.exec_prepared("p_join", ())[0][0]) == rows
        lats = []
        t_all = time.perf_counter()
        for _ in range(iters):
            t0 = time.perf_counter()
            out = client.exec_prepared("p_join", ())
            lats.append((time.perf_counter() - t0) * 1000.0)
            assert int(out[0][0]) == rows
        results["join_inner_pk"] = _summarize(lats, iters, time.perf_counter() - t_all)

        return results, server_version
    finally:
        if client is not None:
            client.close()
        _stop_server(proc)


WORKLOAD_ORDER = (
    "point_select_pk",
    "seq_scan_agg",
    "range_scan_order_limit",
    "single_insert_autocommit",
    "batched_insert_tx",
    "single_update_pk",
    "single_delete_pk",
    "join_inner_pk",
)


def _format_markdown(report: dict) -> str:
    meta = report["meta"]
    lines = [
        f"SQLite version: {meta['sqlite_version']} (WAL, synchronous=NORMAL, mmap_size=268435456, cache_size=-65536)",
        f"Arterial binary: {meta['arterial_path']} (cli={meta['arterial_version']}, pg_server={meta['arterial_server_version']})",
        f"Config: rows={meta['rows']}, iters={meta['iters']}, warmup={meta['warmup']}, batch_size={meta['batch_size']}",
        "",
        "| Workload | Arterial ops/s | Arterial p50 (ms) | Arterial p95 (ms) | SQLite ops/s | SQLite p50 (ms) | SQLite p95 (ms) | Ratio (art/sq ops) |",
        "| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |",
    ]
    for name in WORKLOAD_ORDER:
        row = report["workloads"][name]
        art = row["arterial"]
        sq = row["sqlite"]
        ratio = row["ratio_arterial_over_sqlite_ops"]
        lines.append(
            f"| {name} | {art['ops_per_sec']:.1f} | {art['median_ms']:.3f} | {art['p95_ms']:.3f} "
            f"| {sq['ops_per_sec']:.1f} | {sq['median_ms']:.3f} | {sq['p95_ms']:.3f} | {ratio:.3f}x |"
        )
    return "\n".join(lines)


def main() -> None:
    ap = argparse.ArgumentParser(description="Benchmark arterial-sql vs tuned sqlite3 on 8 core prepared-bound workloads.")
    ap.add_argument("--repo", default=os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
    ap.add_argument("--rows", type=int, default=1000, help="Initial rows seeded into bench_a and bench_b")
    ap.add_argument("--iters", type=int, default=200, help="Measured iterations per workload")
    ap.add_argument("--warmup", type=int, default=20, help="Warmup iterations per workload")
    ap.add_argument("--batch-size", type=int, default=DEFAULT_BATCH_SIZE, help="Rows per transaction in batched_insert_tx")
    ap.add_argument("--workers", type=int, default=1, help="Number of arterial-sql pgwire workers")
    ap.add_argument("--dialect", default=None, help="Optional ASQL_DIALECT override for arterial-sql")
    ap.add_argument("--json", action="store_true", help="Emit JSON report instead of Markdown table")
    ap.add_argument("--json-out", default=None, help="Optional path to also write JSON report")
    args = ap.parse_args()

    if args.rows < 1 or args.iters < 1 or args.warmup < 0 or args.batch_size < 1:
        raise ValueError("rows, iters, and batch-size must be >= 1; warmup must be >= 0")

    arterial_bin = _resolve_arterial_bin()
    arterial_cli_version = _probe_arterial_version(arterial_bin)

    with tempfile.TemporaryDirectory(prefix="asql_bench_m5_") as tmpdir:
        sqlite_db = os.path.join(tmpdir, "sqlite.db")
        arterial_db = os.path.join(tmpdir, "arterial.db")

        sqlite_res = bench_sqlite(sqlite_db, args.rows, args.iters, args.warmup, args.batch_size)
        arterial_res, server_version = bench_arterial(
            arterial_bin,
            os.path.abspath(args.repo),
            arterial_db,
            args.rows,
            args.iters,
            args.warmup,
            args.batch_size,
            args.workers,
            args.dialect,
        )

    workloads: Dict[str, dict] = {}
    for name in WORKLOAD_ORDER:
        art = arterial_res[name]
        sq = sqlite_res[name]
        ratio = (art["ops_per_sec"] / sq["ops_per_sec"]) if sq["ops_per_sec"] > 0 else 0.0
        workloads[name] = {
            "arterial": art,
            "sqlite": sq,
            "ratio_arterial_over_sqlite_ops": round(ratio, 4),
        }

    report = {
        "meta": {
            "timestamp_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
            "sqlite_version": sqlite3.sqlite_version,
            "sqlite_pragmas": list(SQLITE_TUNING_PRAGMAS),
            "arterial_path": arterial_bin,
            "arterial_version": arterial_cli_version,
            "arterial_server_version": server_version,
            "rows": args.rows,
            "iters": args.iters,
            "warmup": args.warmup,
            "batch_size": args.batch_size,
            "workers": args.workers,
            "dialect": args.dialect,
        },
        "workloads": workloads,
    }

    if args.json_out:
        out_dir = os.path.dirname(os.path.abspath(args.json_out))
        os.makedirs(out_dir, exist_ok=True)
        with open(args.json_out, "w", encoding="utf-8") as f:
            json.dump(report, f, indent=2)
            f.write("\n")

    if args.json:
        print(json.dumps(report, indent=2))
    else:
        print(_format_markdown(report))


if __name__ == "__main__":
    main()
