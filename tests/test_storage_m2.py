#!/usr/bin/env python3
"""M2 sealed oracle: persistence round-trips, B+tree index vs seqscan parity,
buffer pool eviction pressure, and randomized property fuzz vs in-memory oracle & sqlite3."""
import argparse
import os
import random
import shutil
import sqlite3
import sys
import tempfile

sys.path.insert(0, os.path.dirname(__file__))
from sqllogictest import SltClient


def test_persistence_and_eviction(repo: str, cl: str, tmpdir: str):
    db_path = os.path.join(tmpdir, "persist.db")
    # Force heavy buffer pool eviction with 8 pages.
    c1 = SltClient(cl=cl, repo=repo, db_path=db_path, buf_pages=8)
    try:
        ok, err = c1.execute("CREATE TABLE items (id INTEGER PRIMARY KEY, cat INTEGER, val TEXT, num REAL)")
        assert ok, f"CREATE TABLE failed: {err}"
        ok, err = c1.execute("CREATE INDEX idx_items_cat ON items (cat)")
        assert ok, f"CREATE INDEX failed: {err}"
        # Insert 300 rows with wide TEXT payloads so we span > 25 4 KiB pages.
        ok, err = c1.execute("BEGIN")
        assert ok, err
        for i in range(1, 301):
            payload = f"row-{i:04d}-" + ("x" * 280)
            cat = i % 17
            ok, err = c1.execute(f"INSERT INTO items (id, cat, val, num) VALUES ({i}, {cat}, '{payload}', {i * 0.5})")
            assert ok, f"INSERT {i} failed: {err}"
        ok, err = c1.execute("COMMIT")
        assert ok, err
        # Update and delete a subset across pages.
        ok, err = c1.execute("UPDATE items SET cat = 99, val = 'updated' WHERE id % 10 = 0")
        assert ok, err
        ok, err = c1.execute("DELETE FROM items WHERE id % 15 = 0")
        assert ok, err
    finally:
        c1.close()

    # Reopen in a fresh process and verify persisted state.
    c2 = SltClient(cl=cl, repo=repo, db_path=db_path, buf_pages=8)
    try:
        ok, rows = c2.query("SELECT COUNT(*) FROM items")
        assert ok and int(rows[0][0]) == 280, f"expected 280 rows after reopen, got {ok} {rows}"
        ok, rows = c2.query("SELECT COUNT(*) FROM items WHERE cat = 99")
        assert ok and int(rows[0][0]) == 20, f"expected 20 updated cat=99 rows, got {ok} {rows}"
        ok, rows = c2.query("SELECT id, val FROM items WHERE id = 10")
        assert ok and rows == [["10", "updated"]], f"row 10 mismatch: {rows}"
        ok, rows = c2.query("SELECT id FROM items WHERE id = 15")
        assert ok and rows == [], f"deleted row 15 reappeared: {rows}"
        ok, rows = c2.query("SELECT SUM(id) FROM items WHERE cat = 5")
        expected_sum = sum(i for i in range(1, 301) if i % 15 != 0 and i % 10 != 0 and i % 17 == 5)
        assert ok and int(rows[0][0]) == expected_sum, f"cat=5 sum mismatch: got {rows}, expected {expected_sum}"
    finally:
        c2.close()
    print("  [PASS] persistence_and_eviction")


def test_index_vs_seqscan_parity(repo: str, cl: str, tmpdir: str):
    db_path = os.path.join(tmpdir, "idx_parity.db")
    c = SltClient(cl=cl, repo=repo, db_path=db_path, buf_pages=16)
    try:
        ok, err = c.execute("CREATE TABLE kv (id INTEGER PRIMARY KEY, k INTEGER, label TEXT)")
        assert ok, err
        ok, err = c.execute("BEGIN")
        assert ok, err
        rng = random.Random(42)
        expected = {}
        for i in range(1, 251):
            k = None if i % 23 == 0 else rng.randint(-20, 60)
            label = f"v{i}"
            k_sql = "NULL" if k is None else str(k)
            ok, err = c.execute(f"INSERT INTO kv (id, k, label) VALUES ({i}, {k_sql}, '{label}')")
            assert ok, err
            expected[i] = (k, label)
        ok, err = c.execute("COMMIT")
        assert ok, err

        # Capture seqscan baseline before creating secondary index.
        def snap(client):
            results = {}
            for probe in (-10, 0, 15, 42, 99):
                ok, r = client.query(f"SELECT id, k, label FROM kv WHERE k = {probe} ORDER BY id ASC")
                assert ok, r
                results[f"eq_{probe}"] = r
            for lo, hi in ((-5, 5), (10, 30), (50, 70)):
                ok, r = client.query(f"SELECT id, k, label FROM kv WHERE k >= {lo} AND k <= {hi} ORDER BY id ASC")
                assert ok, r
                results[f"rng_{lo}_{hi}"] = r
            ok, r = client.query("SELECT id FROM kv WHERE k IS NULL ORDER BY id ASC")
            assert ok, r
            results["nulls"] = r
            return results

        before = snap(c)
        ok, err = c.execute("CREATE INDEX idx_kv_k ON kv (k)")
        assert ok, err
        after = snap(c)
        assert before == after, f"index vs seqscan mismatch:\nbefore={before}\nafter={after}"

        # Mutate indexed keys and verify parity against Python ground truth.
        ok, err = c.execute("UPDATE kv SET k = 15 WHERE id % 11 = 0")
        assert ok, err
        ok, err = c.execute("DELETE FROM kv WHERE id % 7 = 0")
        assert ok, err
        for i in list(expected.keys()):
            if i % 11 == 0:
                expected[i] = (15, expected[i][1])
            if i % 7 == 0:
                del expected[i]
        ok, r = c.query("SELECT id, k, label FROM kv WHERE k = 15 ORDER BY id ASC")
        assert ok, r
        truth = [[str(i), str(v[0]), v[1]] for i, v in sorted(expected.items()) if v[0] == 15]
        assert r == truth, f"post-mutation index lookup mismatch: got {r}, expected {truth}"
    finally:
        c.close()
    print("  [PASS] index_vs_seqscan_parity")


def test_randomized_fuzz(repo: str, cl: str, tmpdir: str, ops: int = 240):
    db_path = os.path.join(tmpdir, "fuzz.db")
    sq = sqlite3.connect(":memory:")
    sq.isolation_level = None
    sq.execute("CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER, v INTEGER, s TEXT)")
    model = {}

    rng = random.Random(20261230)
    c = SltClient(cl=cl, repo=repo, db_path=db_path, buf_pages=12)
    try:
        ok, err = c.execute("CREATE TABLE t (id INTEGER PRIMARY KEY, g INTEGER, v INTEGER, s TEXT)")
        assert ok, err
        ok, err = c.execute("CREATE INDEX idx_t_g ON t (g)")
        assert ok, err
        for step in range(ops):
            # Periodically close and reopen to verify persistence mid-fuzz.
            if step in (80, 160):
                c.close()
                c = SltClient(cl=cl, repo=repo, db_path=db_path, buf_pages=12)

            action = rng.choice(["ins", "ins", "upd", "del", "sel_eq", "sel_rng", "sel_agg"])
            rid = rng.randint(1, 60)
            g = None if rng.random() < 0.15 else rng.randint(0, 10)
            v = None if rng.random() < 0.15 else rng.randint(-500, 500)
            s = f"s{rng.randint(0, 99)}"
            g_sql = "NULL" if g is None else str(g)
            v_sql = "NULL" if v is None else str(v)

            if action == "ins":
                sql = f"INSERT INTO t (id, g, v, s) VALUES ({rid}, {g_sql}, {v_sql}, '{s}')"
                sq_ok = True
                try:
                    sq.execute(sql)
                    model[rid] = (g, v, s)
                except sqlite3.IntegrityError:
                    sq_ok = False
                eng_ok, eng_err = c.execute(sql)
                assert eng_ok == sq_ok, f"step {step} INSERT mismatch: sq_ok={sq_ok} eng_ok={eng_ok} ({eng_err})"
            elif action == "upd":
                sql = f"UPDATE t SET g = {g_sql}, v = {v_sql}, s = '{s}' WHERE id = {rid}"
                sq.execute(sql)
                if rid in model:
                    model[rid] = (g, v, s)
                eng_ok, eng_err = c.execute(sql)
                assert eng_ok, f"step {step} UPDATE failed: {eng_err}"
            elif action == "del":
                sql = f"DELETE FROM t WHERE id = {rid}"
                sq.execute(sql)
                model.pop(rid, None)
                eng_ok, eng_err = c.execute(sql)
                assert eng_ok, f"step {step} DELETE failed: {eng_err}"
            elif action == "sel_eq":
                probe = rng.randint(0, 10)
                sql = f"SELECT id, g, v, s FROM t WHERE g = {probe} ORDER BY id ASC"
                sq_rows = [[None if x is None else str(x) for x in r] for r in sq.execute(sql).fetchall()]
                eng_ok, eng_rows = c.query(sql)
                assert eng_ok, f"step {step} SELECT eq failed: {eng_rows}"
                assert eng_rows == sq_rows, f"step {step} SELECT eq mismatch: eng={eng_rows} sq={sq_rows}"
            elif action == "sel_rng":
                lo = rng.randint(0, 5)
                hi = lo + rng.randint(1, 5)
                sql = f"SELECT id, v FROM t WHERE g >= {lo} AND g <= {hi} ORDER BY id ASC"
                sq_rows = [[None if x is None else str(x) for x in r] for r in sq.execute(sql).fetchall()]
                eng_ok, eng_rows = c.query(sql)
                assert eng_ok, f"step {step} SELECT rng failed: {eng_rows}"
                assert eng_rows == sq_rows, f"step {step} SELECT rng mismatch: eng={eng_rows} sq={sq_rows}"
            else:
                sql = "SELECT COUNT(*), COUNT(v), SUM(v) FROM t"
                sq_rows = [[None if x is None else str(x) for x in r] for r in sq.execute(sql).fetchall()]
                eng_ok, eng_rows = c.query(sql)
                assert eng_ok, f"step {step} SELECT agg failed: {eng_rows}"
                assert eng_rows == sq_rows, f"step {step} SELECT agg mismatch: eng={eng_rows} sq={sq_rows}"

        # Final full scan parity against BOTH Python model dict and sqlite3.
        ok, eng_all = c.query("SELECT id, g, v, s FROM t ORDER BY id ASC")
        assert ok, eng_all
        sq_all = [[None if x is None else str(x) for x in r] for r in sq.execute("SELECT id, g, v, s FROM t ORDER BY id ASC").fetchall()]
        model_all = [[str(k), None if g is None else str(g), None if v is None else str(v), s] for k, (g, v, s) in sorted(model.items())]
        assert eng_all == sq_all == model_all, f"final full scan mismatch"
    finally:
        c.close()
        sq.close()
    print(f"  [PASS] randomized_fuzz ({ops} ops, {len(model)} live rows)")


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--cl", default="arterial", choices=("arterial", "sbcl"))
    ap.add_argument("--repo", default=".")
    args = ap.parse_args()
    tmpdir = tempfile.mkdtemp(prefix="asql_m2_", dir=os.environ.get("TMPDIR", "/tmp"))
    try:
        print(f"M2 storage tests ({args.cl}):")
        test_persistence_and_eviction(args.repo, args.cl, tmpdir)
        test_index_vs_seqscan_parity(args.repo, args.cl, tmpdir)
        test_randomized_fuzz(args.repo, args.cl, tmpdir)
        print("M2 storage tests: ALL PASSED (3/3)")
    finally:
        shutil.rmtree(tmpdir, ignore_errors=True)


if __name__ == "__main__":
    main()
