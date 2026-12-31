#!/usr/bin/env python3
"""M3 sealed oracle: WAL durability, SIGKILL crash recovery (mid-tx, mid-flush,
mid-checkpoint), truncated tail handling, CRC32 corruption detection, and savepoints."""
import argparse
import os
import shutil
import signal
import subprocess
import sys
import tempfile
import time

sys.path.insert(0, os.path.dirname(__file__))
from sqllogictest import DEFAULT_ARTERIAL, DEFAULT_SBCL, SltClient


def _engine_cmd(cl: str, repo: str):
    load_lisp = os.path.join(repo, "load.lisp")
    if cl == "arterial":
        return [DEFAULT_ARTERIAL, "run", load_lisp]
    return [DEFAULT_SBCL, "--noinform", "--non-interactive", "--load", load_lisp]


def _run_recover(cl: str, repo: str, db_path: str):
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "recover"
    env["ASQL_DB"] = db_path
    return subprocess.run(_engine_cmd(cl, repo), env=env, capture_output=True, text=True, timeout=60)


def _sigkill_case(cl: str, repo: str, tmpdir: str, crash_point: str):
    db_path = os.path.join(tmpdir, f"crash_{crash_point}.db")
    wal_path = db_path + ".wal"

    # Prepare baseline committed state (tx 1..5).
    c = SltClient(cl=cl, repo=repo, db_path=db_path, buf_pages=8)
    try:
        assert c.execute("CREATE TABLE acct (id INTEGER PRIMARY KEY, bal INTEGER, note TEXT)")[0]
        for i in range(1, 6):
            assert c.execute("BEGIN")[0]
            assert c.execute(f"INSERT INTO acct (id, bal, note) VALUES ({i}, {i * 100}, 'committed-{i}')")[0]
            assert c.execute("COMMIT")[0]
    finally:
        c.close()

    # Launch child with deterministic ASQL_CRASH_POINT hook.
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "eval"
    env["ASQL_DB"] = db_path
    env["ASQL_BUFFER_PAGES"] = "8"
    env["ASQL_CRASH_POINT"] = crash_point
    if crash_point == "mid-tx":
        env["ASQL_SQL"] = "BEGIN; INSERT INTO acct (id, bal, note) VALUES (99, 9999, 'uncommitted'); UPDATE acct SET bal = 0 WHERE id = 1;"
    elif crash_point == "mid-flush":
        stmts = ["BEGIN; INSERT INTO acct (id, bal, note) VALUES (6, 600, 'acked-6'); COMMIT;"]
        stmts.append("BEGIN; INSERT INTO acct (id, bal, note) VALUES (7, 700, 'uncommitted-7');")
        env["ASQL_SQL"] = " ".join(stmts)
    elif crash_point == "mid-checkpoint":
        env["ASQL_SQL"] = "BEGIN; INSERT INTO acct (id, bal, note) VALUES (6, 600, 'acked-6'); COMMIT;"
    else:
        raise ValueError(crash_point)

    proc = subprocess.Popen(_engine_cmd(cl, repo), env=env, stdout=subprocess.PIPE, stderr=subprocess.PIPE)
    try:
        # Wait for CRASH_READY signal from the fault hook.
        deadline = time.monotonic() + 60.0
        saw_ready = False
        while time.monotonic() < deadline:
            line = proc.stdout.readline()
            if not line:
                break
            if b"CRASH_READY" in line:
                saw_ready = True
                break
        if not saw_ready:
            stderr = proc.stderr.read().decode("utf-8", errors="replace")
            raise AssertionError(f"crash hook {crash_point} never reached CRASH_READY; rc={proc.poll()} stderr={stderr}")
        # Deliver real SIGKILL.
        os.kill(proc.pid, signal.SIGKILL)
        proc.wait(timeout=5)
    finally:
        if proc.poll() is None:
            proc.kill()
            proc.wait(timeout=5)

    assert os.path.exists(db_path), f"{db_path} missing after SIGKILL"
    rec = _run_recover(cl, repo, db_path)
    assert rec.returncode == 0, f"recover failed for {crash_point}: rc={rec.returncode} stderr={rec.stderr}"

    # Verify exact committed contents survive and zero uncommitted writes leak.
    c2 = SltClient(cl=cl, repo=repo, db_path=db_path, buf_pages=8)
    try:
        ok, rows = c2.query("SELECT id, bal, note FROM acct ORDER BY id ASC")
        assert ok, rows
        if crash_point == "mid-tx":
            expected = [[str(i), str(i * 100), f"committed-{i}"] for i in range(1, 6)]
            assert rows == expected, f"mid-tx recovery mismatch: got {rows}, expected {expected}"
        elif crash_point in ("mid-flush", "mid-checkpoint"):
            expected = [[str(i), str(i * 100), f"committed-{i}"] for i in range(1, 6)] + [["6", "600", "acked-6"]]
            assert rows == expected, f"{crash_point} recovery mismatch: got {rows}, expected {expected}"
    finally:
        c2.close()
    print(f"  [PASS] sigkill_{crash_point}")


def test_truncated_tail(cl: str, repo: str, tmpdir: str):
    db_path = os.path.join(tmpdir, "trunc.db")
    wal_path = db_path + ".wal"
    c = SltClient(cl=cl, repo=repo, db_path=db_path)
    try:
        assert c.execute("CREATE TABLE log (id INTEGER PRIMARY KEY, msg TEXT)")[0]
        assert c.execute("INSERT INTO log (id, msg) VALUES (1, 'safe')")[0]
    finally:
        c.close()

    # Append partial trailing garbage (simulating crash mid-frame write).
    with open(wal_path, "ab") as f:
        f.write(b"AWAL\x01\x00\x00\x00\x02")
    rec = _run_recover(cl, repo, db_path)
    assert rec.returncode == 0, f"truncated WAL tail should recover cleanly; rc={rec.returncode} stderr={rec.stderr}"
    c2 = SltClient(cl=cl, repo=repo, db_path=db_path)
    try:
        ok, rows = c2.query("SELECT id, msg FROM log")
        assert ok and rows == [["1", "safe"]], f"data lost after truncated tail: {rows}"
    finally:
        c2.close()
    print("  [PASS] truncated_tail")


def test_corrupted_checksum_fails_loudly(cl: str, repo: str, tmpdir: str):
    db_path = os.path.join(tmpdir, "corrupt.db")
    wal_path = db_path + ".wal"
    c = SltClient(cl=cl, repo=repo, db_path=db_path)
    try:
        assert c.execute("CREATE TABLE sec (id INTEGER PRIMARY KEY, v TEXT)")[0]
        assert c.execute("BEGIN")[0]
        assert c.execute("INSERT INTO sec (id, v) VALUES (1, 'integrity-check')")[0]
        assert c.execute("COMMIT")[0]
    finally:
        c.close()

    assert os.path.exists(wal_path), f"WAL file {wal_path} not created"
    with open(wal_path, "rb") as f:
        raw = bytearray(f.read())
    assert len(raw) >= 40, f"WAL unexpectedly small ({len(raw)} bytes)"
    # Flip a byte inside the first complete WAL record (past the magic header).
    flip_idx = min(28, len(raw) - 5)
    raw[flip_idx] ^= 0xFF
    with open(wal_path, "wb") as f:
        f.write(raw)

    rec = _run_recover(cl, repo, db_path)
    assert rec.returncode == 2, f"corrupted WAL MUST fail with exit 2; got rc={rec.returncode} stdout={rec.stdout} stderr={rec.stderr}"
    print("  [PASS] corrupted_checksum_fails_loudly")


def test_savepoints_and_restart(cl: str, repo: str, tmpdir: str):
    db_path = os.path.join(tmpdir, "savepoint.db")
    c = SltClient(cl=cl, repo=repo, db_path=db_path)
    try:
        assert c.execute("CREATE TABLE sp (id INTEGER PRIMARY KEY, v TEXT)")[0]
        assert c.execute("BEGIN")[0]
        assert c.execute("INSERT INTO sp (id, v) VALUES (1, 'outer')")[0]
        assert c.execute("SAVEPOINT s1")[0]
        assert c.execute("INSERT INTO sp (id, v) VALUES (2, 's1-keep')")[0]
        assert c.execute("SAVEPOINT s2")[0]
        assert c.execute("INSERT INTO sp (id, v) VALUES (3, 's2-drop')")[0]
        assert c.execute("ROLLBACK TO SAVEPOINT s2")[0]
        assert c.execute("INSERT INTO sp (id, v) VALUES (4, 'after-s2')")[0]
        assert c.execute("RELEASE SAVEPOINT s2")[0]
        assert c.execute("RELEASE SAVEPOINT s1")[0]
        assert c.execute("COMMIT")[0]
    finally:
        c.close()

    c2 = SltClient(cl=cl, repo=repo, db_path=db_path)
    try:
        ok, rows = c2.query("SELECT id, v FROM sp ORDER BY id ASC")
        expected = [["1", "outer"], ["2", "s1-keep"], ["4", "after-s2"]]
        assert ok and rows == expected, f"savepoint persistence mismatch: got {rows}, expected {expected}"
    finally:
        c2.close()
    print("  [PASS] savepoints_and_restart")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--cl", default="arterial", choices=("arterial", "sbcl"))
    ap.add_argument("--repo", default=".")
    args = ap.parse_args()
    tmpdir = tempfile.mkdtemp(prefix="asql_m3_", dir=os.environ.get("TMPDIR", "/tmp"))
    try:
        print(f"M3 WAL & crash-recovery tests ({args.cl}):")
        _sigkill_case(args.cl, args.repo, tmpdir, "mid-tx")
        _sigkill_case(args.cl, args.repo, tmpdir, "mid-flush")
        _sigkill_case(args.cl, args.repo, tmpdir, "mid-checkpoint")
        test_truncated_tail(args.cl, args.repo, tmpdir)
        test_corrupted_checksum_fails_loudly(args.cl, args.repo, tmpdir)
        test_savepoints_and_restart(args.cl, args.repo, tmpdir)
        print("M3 WAL & crash-recovery tests: ALL PASSED (6/6)")
    finally:
        shutil.rmtree(tmpdir, ignore_errors=True)


if __name__ == "__main__":
    main()
