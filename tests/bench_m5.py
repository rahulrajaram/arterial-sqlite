#!/usr/bin/env python3
"""M5 performance & memory benchmark: arterial-sql vs embedded sqlite3 & SBCL 2.7.0."""
import argparse
import concurrent.futures
import json
import os
import shutil
import signal
import sqlite3
import statistics
import subprocess
import sys
import tempfile
import time

sys.path.insert(0, os.path.dirname(__file__))
from sqllogictest import SltClient
from test_pgwire_m4 import PgConn, _parse_rows, start_server


def _proc_mem_kb(pid: int):
    rss = 0
    hwm = 0
    try:
        with open(f"/proc/{pid}/status", "r", encoding="utf-8") as f:
            for line in f:
                if line.startswith("VmRSS:"):
                    rss = int(line.split()[1])
                elif line.startswith("VmHWM:"):
                    hwm = int(line.split()[1])
    except OSError:
        pass
    return {"rss_kb": rss, "vmhwm_kb": hwm}


def _pct(vals, p):
    if not vals:
        return 0.0
    s = sorted(vals)
    idx = min(len(s) - 1, max(0, int(round((p / 100.0) * (len(s) - 1)))))
    return round(s[idx], 3)


def bench_embedded_engine(cl: str, repo: str, tmpdir: str, n_rows: int = 500):
    db_path = os.path.join(tmpdir, f"bench_{cl}.db")
    c = SltClient(cl=cl, repo=repo, db_path=db_path, buf_pages=256)
    try:
        assert c.execute("CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)")[0]
        assert c.execute("CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER, w INTEGER)")[0]
        assert c.execute("CREATE INDEX idx_a_k ON a (k)")[0]

        t0 = time.monotonic()
        assert c.execute("BEGIN")[0]
        for i in range(1, n_rows + 1):
            assert c.execute(f"INSERT INTO a (id, k, v) VALUES ({i}, {i % 100}, {i * 3})")[0]
            assert c.execute(f"INSERT INTO b (id, k, w) VALUES ({i}, {(i * 7) % 100}, {i * 5})")[0]
        assert c.execute("COMMIT")[0]
        bulk_insert_ms = (time.monotonic() - t0) * 1000.0

        t0 = time.monotonic()
        for i in range(1, 201):
            ok, r = c.query(f"SELECT id, v FROM a WHERE k = {i % 100}")
            assert ok and len(r) > 0
        point_lookup_ms = (time.monotonic() - t0) * 1000.0

        t0 = time.monotonic()
        for lo in range(0, 80, 4):
            ok, r = c.query(f"SELECT id, v FROM a WHERE k >= {lo} AND k < {lo + 20}")
            assert ok and len(r) > 0
        range_scan_ms = (time.monotonic() - t0) * 1000.0

        t0 = time.monotonic()
        ok, r = c.query("SELECT COUNT(*), SUM(a.v + b.w) FROM a INNER JOIN b ON a.k = b.k")
        assert ok and int(r[0][0]) > 0
        join_ms = (time.monotonic() - t0) * 1000.0

        mem = _proc_mem_kb(c.proc.pid)
        return {
            "bulk_insert_ms": round(bulk_insert_ms, 2),
            "point_lookup_200_ms": round(point_lookup_ms, 2),
            "range_scan_20_ms": round(range_scan_ms, 2),
            "hash_join_ms": round(join_ms, 2),
            "memory": mem,
        }
    finally:
        c.close()


def bench_sqlite(n_rows: int = 500):
    conn = sqlite3.connect(":memory:")
    conn.isolation_level = None
    conn.execute("CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)")
    conn.execute("CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER, w INTEGER)")
    conn.execute("CREATE INDEX idx_a_k ON a (k)")
    t0 = time.monotonic()
    conn.execute("BEGIN")
    for i in range(1, n_rows + 1):
        conn.execute(f"INSERT INTO a (id, k, v) VALUES ({i}, {i % 100}, {i * 3})")
        conn.execute(f"INSERT INTO b (id, k, w) VALUES ({i}, {(i * 7) % 100}, {i * 5})")
    conn.execute("COMMIT")
    bulk_insert_ms = (time.monotonic() - t0) * 1000.0

    t0 = time.monotonic()
    for i in range(1, 201):
        assert len(conn.execute(f"SELECT id, v FROM a WHERE k = {i % 100}").fetchall()) > 0
    point_lookup_ms = (time.monotonic() - t0) * 1000.0

    t0 = time.monotonic()
    for lo in range(0, 80, 4):
        assert len(conn.execute(f"SELECT id, v FROM a WHERE k >= {lo} AND k < {lo + 20}").fetchall()) > 0
    range_scan_ms = (time.monotonic() - t0) * 1000.0

    t0 = time.monotonic()
    assert conn.execute("SELECT COUNT(*), SUM(a.v + b.w) FROM a INNER JOIN b ON a.k = b.k").fetchone()[0] > 0
    join_ms = (time.monotonic() - t0) * 1000.0
    conn.close()
    return {
        "bulk_insert_ms": round(bulk_insert_ms, 2),
        "point_lookup_200_ms": round(point_lookup_ms, 2),
        "range_scan_20_ms": round(range_scan_ms, 2),
        "hash_join_ms": round(join_ms, 2),
    }


def bench_sqlite_disk(tmpdir: str, n_rows: int = 500, journal_mode: str = "DELETE"):
    db_path = os.path.join(tmpdir, f"bench_sqlite_{journal_mode.lower()}.db")
    conn = sqlite3.connect(db_path)
    conn.isolation_level = None
    conn.execute(f"PRAGMA journal_mode={journal_mode}")
    conn.execute("PRAGMA synchronous=FULL")
    conn.execute("CREATE TABLE a (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)")
    conn.execute("CREATE TABLE b (id INTEGER PRIMARY KEY, k INTEGER, w INTEGER)")
    conn.execute("CREATE INDEX idx_a_k ON a (k)")
    t0 = time.monotonic()
    conn.execute("BEGIN")
    for i in range(1, n_rows + 1):
        conn.execute(f"INSERT INTO a (id, k, v) VALUES ({i}, {i % 100}, {i * 3})")
        conn.execute(f"INSERT INTO b (id, k, w) VALUES ({i}, {(i * 7) % 100}, {i * 5})")
    conn.execute("COMMIT")
    bulk_insert_ms = (time.monotonic() - t0) * 1000.0

    t0 = time.monotonic()
    for i in range(1, 201):
        assert len(conn.execute(f"SELECT id, v FROM a WHERE k = {i % 100}").fetchall()) > 0
    point_lookup_ms = (time.monotonic() - t0) * 1000.0

    t0 = time.monotonic()
    for lo in range(0, 80, 4):
        assert len(conn.execute(f"SELECT id, v FROM a WHERE k >= {lo} AND k < {lo + 20}").fetchall()) > 0
    range_scan_ms = (time.monotonic() - t0) * 1000.0

    t0 = time.monotonic()
    assert conn.execute("SELECT COUNT(*), SUM(a.v + b.w) FROM a INNER JOIN b ON a.k = b.k").fetchone()[0] > 0
    join_ms = (time.monotonic() - t0) * 1000.0
    conn.close()
    return {
        "journal_mode": journal_mode,
        "synchronous": "FULL",
        "bulk_insert_ms": round(bulk_insert_ms, 2),
        "point_lookup_200_ms": round(point_lookup_ms, 2),
        "range_scan_20_ms": round(range_scan_ms, 2),
        "hash_join_ms": round(join_ms, 2),
    }


def bench_pgwire(repo: str, tmpdir: str, clients: int = 8, reqs_per_client: int = 100):
    db_path = os.path.join(tmpdir, "bench_pg.db")
    proc, port = start_server(repo, db_path, workers=2)
    try:
        c = PgConn("127.0.0.1", port)
        _parse_rows(c.simple_query("CREATE TABLE kv (id INTEGER PRIMARY KEY, val TEXT)"))
        _parse_rows(c.simple_query("BEGIN"))
        for i in range(1, 101):
            _parse_rows(c.simple_query(f"INSERT INTO kv (id, val) VALUES ({i}, 'v{i}')"))
        _parse_rows(c.simple_query("COMMIT"))
        c.close()

        def worker(wid: int):
            latencies = []
            conn = PgConn("127.0.0.1", port)
            try:
                for j in range(reqs_per_client):
                    t0 = time.monotonic()
                    _, rows, _, err = _parse_rows(conn.simple_query(f"SELECT val FROM kv WHERE id = {((wid + j) % 100) + 1}"))
                    assert err is None and len(rows) == 1
                    latencies.append((time.monotonic() - t0) * 1000.0)
            finally:
                conn.close()
            return latencies

        t_start = time.monotonic()
        all_lat = []
        with concurrent.futures.ThreadPoolExecutor(max_workers=clients) as pool:
            for lats in pool.map(worker, range(clients)):
                all_lat.extend(lats)
        wall_s = time.monotonic() - t_start
        mem = _proc_mem_kb(proc.pid)
        return {
            "clients": clients,
            "total_queries": len(all_lat),
            "wall_s": round(wall_s, 3),
            "qps": round(len(all_lat) / wall_s, 1) if wall_s > 0 else 0.0,
            "p50_ms": _pct(all_lat, 50),
            "p95_ms": _pct(all_lat, 95),
            "p99_ms": _pct(all_lat, 99),
            "memory": mem,
        }
    finally:
        if proc.poll() is None:
            proc.send_signal(signal.SIGTERM)
            try:
                proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                proc.kill()
                proc.wait(timeout=5)


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--repo", default=".")
    ap.add_argument("--out", default="results.json")
    args = ap.parse_args()
    tmpdir = tempfile.mkdtemp(prefix="asql_m5_", dir=os.environ.get("TMPDIR", "/tmp"))
    try:
        results = {
            "timestamp_utc": time.strftime("%Y-%m-%dT%H:%M:%SZ", time.gmtime()),
            "arterial_embedded": bench_embedded_engine("arterial", args.repo, tmpdir),
            "sbcl_embedded": bench_embedded_engine("sbcl", args.repo, tmpdir),
            "sqlite3_embedded": bench_sqlite(),
            "sqlite3_disk_delete": bench_sqlite_disk(tmpdir, journal_mode="DELETE"),
            "sqlite3_disk_wal": bench_sqlite_disk(tmpdir, journal_mode="WAL"),
            "arterial_pgwire": bench_pgwire(args.repo, tmpdir),
        }
        os.makedirs(os.path.dirname(args.out), exist_ok=True)
        with open(args.out, "w", encoding="utf-8") as f:
            json.dump(results, f, indent=2)
        print(json.dumps(results, indent=2))
    finally:
        shutil.rmtree(tmpdir, ignore_errors=True)


if __name__ == "__main__":
    main()
