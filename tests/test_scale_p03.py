#!/usr/bin/env python3
"""P0-3 sealed oracle: 10,000-row B+tree/heap stress, updates/deletes across many
4 KiB pages with small buffer pool eviction, reopen durability, index-vs-seqscan
parity, and multi-connection pgwire BEGIN/COMMIT/ROLLBACK isolation."""
import concurrent.futures
import os
import random
import shutil
import signal
import sys
import tempfile

sys.path.insert(0, os.path.dirname(__file__))
from sqllogictest import SltClient
from test_pgwire_m4 import PgConn, _parse_rows, start_server


def test_10k_storage_and_index(repo: str, tmpdir: str, n: int = 10000):
    db_path = os.path.join(tmpdir, "scale10k.db")
    c = SltClient(cl="arterial", repo=repo, db_path=db_path, buf_pages=16)
    try:
        assert c.execute("CREATE TABLE bigt (id INTEGER PRIMARY KEY, bucket INTEGER, val INTEGER, note TEXT)")[0]
        assert c.execute("CREATE INDEX idx_bigt_bucket ON bigt (bucket)")[0]
        assert c.execute("BEGIN")[0]
        for i in range(1, n + 1):
            b = i % 200
            assert c.execute(f"INSERT INTO bigt (id, bucket, val, note) VALUES ({i}, {b}, {i * 2}, 'r{i}')")[0]
        assert c.execute("COMMIT")[0]

        # Verify exact count & bucket sum before reopening.
        ok, rows = c.query("SELECT COUNT(*), SUM(val) FROM bigt")
        assert ok and rows == [[str(n), str(n * (n + 1))]], rows

        # Delete every 5th row and update every 7th row (changes indexed bucket).
        assert c.execute("DELETE FROM bigt WHERE id % 5 = 0")[0]
        assert c.execute("UPDATE bigt SET bucket = 250 WHERE id % 7 = 0")[0]
    finally:
        c.close()

    # Reopen in a fresh process with tiny buffer pool (16 pages) and verify.
    c2 = SltClient(cl="arterial", repo=repo, db_path=db_path, buf_pages=16)
    try:
        expected_live = n - (n // 5)
        ok, rows = c2.query("SELECT COUNT(*) FROM bigt")
        assert ok and int(rows[0][0]) == expected_live, (ok, rows, expected_live)

        # Verify bucket 250 indexed count matches exact formula.
        expected_250 = sum(1 for i in range(1, n + 1) if i % 5 != 0 and i % 7 == 0)
        ok, rows = c2.query("SELECT COUNT(*) FROM bigt WHERE bucket = 250")
        assert ok and int(rows[0][0]) == expected_250, (ok, rows, expected_250)

        # Spot-check 20 random buckets for index-vs-ground-truth parity.
        rng = random.Random(99)
        for _ in range(20):
            probe = rng.randint(0, 199)
            exp_cnt = sum(1 for i in range(1, n + 1) if i % 5 != 0 and i % 7 != 0 and (i % 200) == probe)
            ok, rows = c2.query(f"SELECT COUNT(*) FROM bigt WHERE bucket = {probe}")
            assert ok and int(rows[0][0]) == exp_cnt, (probe, rows, exp_cnt)
    finally:
        c2.close()
    print(f"  [PASS] scale_10k_storage_and_index (n={n}, live={expected_live}, bucket250={expected_250})")


def test_pgwire_tx_rollback_isolation(repo: str, tmpdir: str):
    db_path = os.path.join(tmpdir, "iso.db")
    proc, port = start_server(repo, db_path, workers=2)
    try:
        setup = PgConn("127.0.0.1", port)
        try:
            assert _parse_rows(setup.simple_query("CREATE TABLE ledger (id INTEGER PRIMARY KEY, amt INTEGER)"))[3] is None
            assert _parse_rows(setup.simple_query("INSERT INTO ledger VALUES (1, 100)"))[3] is None
        finally:
            setup.close()

        # Verify rolled-back writes on conn A never appear on conn B.
        a = PgConn("127.0.0.1", port)
        b = PgConn("127.0.0.1", port)
        try:
            assert _parse_rows(a.simple_query("BEGIN"))[3] is None
            assert a.tx_status == "T"
            assert _parse_rows(a.simple_query("INSERT INTO ledger VALUES (2, 999)"))[3] is None
            assert _parse_rows(a.simple_query("UPDATE ledger SET amt = 0 WHERE id = 1"))[3] is None
            # Conn B must still see only committed row (1, 100).
            _, rows_b, _, err_b = _parse_rows(b.simple_query("SELECT id, amt FROM ledger ORDER BY id ASC"))
            assert err_b is None and rows_b == [["1", "100"]], f"dirty read leaked to conn B: {rows_b} err={err_b}"
            # Roll back A; even A must now see (1, 100) only.
            assert _parse_rows(a.simple_query("ROLLBACK"))[3] is None
            assert a.tx_status == "I"
            _, rows_a, _, err_a = _parse_rows(a.simple_query("SELECT id, amt FROM ledger ORDER BY id ASC"))
            assert err_a is None and rows_a == [["1", "100"]], f"rollback failed on conn A: {rows_a} err={err_a}"
        finally:
            a.close()
            b.close()

        # Verify 8 concurrent writers committing disjoint rows lose zero updates.
        def writer(wid: int):
            conn = PgConn("127.0.0.1", port, timeout=60.0)
            try:
                for step in range(25):
                    rid = 100 + wid * 100 + step
                    assert _parse_rows(conn.simple_query("BEGIN"))[3] is None
                    assert _parse_rows(conn.simple_query(f"INSERT INTO ledger VALUES ({rid}, {wid + step})"))[3] is None
                    assert _parse_rows(conn.simple_query("COMMIT"))[3] is None
            finally:
                conn.close()

        with concurrent.futures.ThreadPoolExecutor(max_workers=8) as pool:
            for f in [pool.submit(writer, i) for i in range(8)]:
                f.result()

        check = PgConn("127.0.0.1", port)
        try:
            _, rows, _, err = _parse_rows(check.simple_query("SELECT COUNT(*) FROM ledger WHERE id >= 100"))
            assert err is None and int(rows[0][0]) == 200, (rows, err)
        finally:
            check.close()
        proc.send_signal(signal.SIGTERM)
        rc = proc.wait(timeout=20)
        assert rc == 0, f"expected exit 0 on SIGTERM, got {rc}"
    finally:
        if proc.poll() is None:
            proc.kill()
            proc.wait(timeout=5)
    print("  [PASS] pgwire_tx_rollback_isolation")


def main():
    tmpdir = tempfile.mkdtemp(prefix="asql_p03_", dir=os.environ.get("TMPDIR", "/tmp"))
    try:
        repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        test_10k_storage_and_index(repo, tmpdir, n=10000)
        test_pgwire_tx_rollback_isolation(repo, tmpdir)
        print("P0-3 scale & isolation tests: ALL PASSED (2/2)")
    finally:
        shutil.rmtree(tmpdir, ignore_errors=True)


if __name__ == "__main__":
    main()
