#!/usr/bin/env python3
"""Regression tests for Slice S62: PR #24 Heretic notes + WAL/persistence tx fixes."""
from __future__ import annotations

import os
import pathlib
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import bench_ecommerce as be  # noqa: E402
import pg_oracle  # noqa: E402


def _run_cli(sql: str, dialect: str = "pg", timeout: int = 30) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    env["ASQL_DIALECT"] = dialect
    return subprocess.run(
        [str(BIN_PATH), "--memory", "-c", sql],
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )


def _run_cli_file(db_path: str, sql: str, dialect: str = "pg", timeout: int = 30) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    env["ASQL_DIALECT"] = dialect
    return subprocess.run(
        [str(BIN_PATH), db_path, "-c", sql],
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )


def _scan_wal_counts(wal_path: str) -> tuple[int, int, int]:
    """Return (parsed_bytes, commit_count, checkpoint_count) for a WAL file."""
    data = pathlib.Path(wal_path).read_bytes()
    off = 0
    commits = 0
    checkpoints = 0
    while off + 30 <= len(data):
        if data[off : off + 4] != b"AWAL":
            break
        rtype = data[off + 21]
        _, plen = struct.unpack_from("<II", data, off + 22)
        if rtype == 4:
            commits += 1
        elif rtype == 6:
            checkpoints += 1
        off += 30 + plen + 4
    return off, commits, checkpoints


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestS62Fixes(unittest.TestCase):
    # ------------------------------------------------------------------
    # 1. windows.lisp: PG-mode all-integer int64 overflow & cancellation
    # ------------------------------------------------------------------
    def test_pg_window_running_sum_avg_int64_overflow(self) -> None:
        sql = (
            "CREATE TABLE wov(i int, x bigint);"
            "INSERT INTO wov VALUES (1, 9223372036854775807), (2, 2), (3, -9223372036854775807);"
            "SELECT i, SUM(x) OVER (ORDER BY i) FROM wov ORDER BY i;"
        )
        r = _run_cli(sql, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(
            r.stdout.strip().splitlines(),
            ["1\t9223372036854775807", "2\t9223372036854775809", "3\t2"],
        )

    def test_pg_window_running_avg_and_total_after_overflow(self) -> None:
        sql = (
            "CREATE TABLE wov(i int, x bigint);"
            "INSERT INTO wov VALUES (1, 9223372036854775807), (2, 2), (3, -9223372036854775807);"
            "SELECT i, AVG(x) OVER (ORDER BY i ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING) "
            "FROM wov ORDER BY i;"
        )
        r = _run_cli(sql, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr)
        lines = r.stdout.strip().splitlines()
        self.assertEqual(len(lines), 3)
        for idx, line in enumerate(lines, start=1):
            col_i, col_avg = line.split("\t")
            self.assertEqual(col_i, str(idx))
            self.assertAlmostEqual(float(col_avg), 2.0 / 3.0, places=12)

        # Running-prefix AVG path
        sql_run = (
            "CREATE TABLE wov(i int, x bigint);"
            "INSERT INTO wov VALUES (1, 9223372036854775807), (2, 2), (3, -9223372036854775807);"
            "SELECT i, AVG(x) OVER (ORDER BY i) FROM wov ORDER BY i;"
        )
        r_run = _run_cli(sql_run, dialect="pg")
        self.assertEqual(r_run.returncode, 0, r_run.stderr)
        last_avg = float(r_run.stdout.strip().splitlines()[-1].split("\t")[1])
        self.assertAlmostEqual(last_avg, 2.0 / 3.0, places=12)

    def test_pg_window_frame_sum_overflow_cancel_and_fraction(self) -> None:
        # Bounded frame (non-running path: window-aggregate-over-frame)
        sql = (
            "CREATE TABLE wov(i int, x bigint);"
            "INSERT INTO wov VALUES (1, 9223372036854775807), (2, 2), (3, -9223372036854775807);"
            "SELECT i, SUM(x) OVER (ORDER BY i ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING) "
            "FROM wov ORDER BY i;"
        )
        r = _run_cli(sql, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertEqual(r.stdout.strip().splitlines(), ["1\t2", "2\t2", "3\t2"])

        # Overflow + cancel + fraction
        sql_frac = (
            "CREATE TABLE wovf(i int, x float8);"
            "INSERT INTO wovf VALUES (1, 9223372036854775807), (2, 2), (3, -9223372036854775807), (4, 0.5);"
            "SELECT SUM(x) OVER () FROM wovf;"
        )
        rf = _run_cli(sql_frac, dialect="pg")
        self.assertEqual(rf.returncode, 0, rf.stderr)
        self.assertEqual(rf.stdout.strip().splitlines(), ["2.5", "2.5", "2.5", "2.5"])

    def test_sqlite_window_int64_overflow_still_raises_22003(self) -> None:
        sql = (
            "CREATE TABLE wov(i int, x integer);"
            "INSERT INTO wov VALUES (1, 9223372036854775807), (2, 2), (3, -9223372036854775807);"
            "SELECT SUM(x) OVER () FROM wov;"
        )
        r = _run_cli(sql, dialect="sqlite")
        self.assertNotEqual(r.returncode, 0)
        self.assertIn("22003", r.stderr)

    # ------------------------------------------------------------------
    # 2. select.lisp (%fgbc-update-slot): preserve -0.0d0 sign
    # ------------------------------------------------------------------
    def test_fgbc_sum_negative_zero_sign(self) -> None:
        sql_sq = (
            "CREATE TABLE mz(g INTEGER, x REAL);"
            "INSERT INTO mz VALUES (1, -0.0);"
            "SELECT g, SUM(x) FROM mz GROUP BY g;"
        )
        rsq = _run_cli(sql_sq, dialect="sqlite")
        self.assertEqual(rsq.returncode, 0, rsq.stderr)
        self.assertEqual(rsq.stdout.strip(), "1\t-0.0")

        # PG mode formats -0.0 as 0 (verified against live PG 17.12).
        sql_pg = (
            "CREATE TABLE mz(g INT, x FLOAT8);"
            "INSERT INTO mz VALUES (1, -0.0);"
            "SELECT g, SUM(x) FROM mz GROUP BY g;"
        )
        rpg = _run_cli(sql_pg, dialect="pg")
        self.assertEqual(rpg.returncode, 0, rpg.stderr)
        self.assertEqual(rpg.stdout.strip(), "1\t0")

    # ------------------------------------------------------------------
    # 3. wal.lisp: checkpoint threshold tracks bytes since last checkpoint
    # ------------------------------------------------------------------
    def test_wal_no_per_commit_checkpoint_between_1mb_and_4mb(self) -> None:
        # Use a clean single-table schema (ecommerce_schema.sql has a pre-existing
        # catalog-read truncation on reopen on HEAD) and push WAL past 1 MiB.
        pad = "x" * 1000
        with tempfile.TemporaryDirectory() as td:
            db_path = os.path.join(td, "art.db")
            wal_path = db_path + ".wal"
            proc, port = pg_oracle._start_arterial_server(str(REPO_ROOT), DEFAULT_ARTERIAL, db_path)
            try:
                c = pg_oracle.PgWireClient(
                    pg_oracle.PG_DEFAULT_HOST,
                    port,
                    user=pg_oracle.PG_DEFAULT_USER,
                    database=pg_oracle.PG_DEFAULT_DB,
                    timeout=60,
                )
                be._exec_pg(c, "CREATE TABLE wtest (id INTEGER PRIMARY KEY, payload TEXT)")
                # Cross the 1 MiB checkpoint threshold with bulk seed rows (~1.2 MiB).
                be._exec_pg(c, "BEGIN")
                for b in range(24):
                    vals = ", ".join(f"({b * 50 + j}, '{pad}')" for j in range(1, 51))
                    be._exec_pg(c, f"INSERT INTO wtest VALUES {vals}")
                be._exec_pg(c, "COMMIT")
                bytes0, commits0, ckpts0 = _scan_wal_counts(wal_path)
                self.assertGreaterEqual(bytes0, 1024 * 1024)
                for i in range(15):
                    rid = 2000 + i
                    be._exec_pg(c, "BEGIN")
                    be._exec_pg(c, f"INSERT INTO wtest VALUES ({rid}, '{pad}')")
                    be._exec_pg(c, "COMMIT")
                _, commits1, ckpts1 = _scan_wal_counts(wal_path)
                self.assertEqual(commits1 - commits0, 15)
                # At most 1 catch-up checkpoint (open-wal starts last-checkpoint-pos at 0).
                self.assertLessEqual(ckpts1 - ckpts0, 1)
                c.close()
            finally:
                proc.terminate()
                proc.wait(timeout=5)

            # Reopen and verify all 15 post-threshold transactions survived durably.
            r = _run_cli_file(
                db_path,
                "SELECT COUNT(*) FROM wtest WHERE id >= 2000;",
                dialect="pg",
            )
            self.assertEqual(r.returncode, 0, r.stderr)
            self.assertEqual(r.stdout.strip(), "15")

    # ------------------------------------------------------------------
    # 4. persistence.lisp: incr-append-fast safe under dirty-rows :overflow
    # ------------------------------------------------------------------
    def test_persistence_overflow_mixed_insert_update_delete_reopen(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            db_path = os.path.join(td, "ovf.db")
            init_sql = (
                "CREATE TABLE t(id INTEGER PRIMARY KEY, k INTEGER, v TEXT);"
                "CREATE INDEX idx_t_k ON t(k);"
                "INSERT INTO t VALUES (1, 10, 'aaaa'), (2, 20, 'bbbb'), (3, 30, 'cccc');"
            )
            r1 = _run_cli_file(db_path, init_sql, dialect="pg")
            self.assertEqual(r1.returncode, 0, r1.stderr)

            # Mix INSERT + general UPDATE IN (...) (triggers dirty-rows :overflow)
            tx_sql = (
                "BEGIN;"
                "INSERT INTO t VALUES (4, 40, 'dddd');"
                "UPDATE t SET v = 'zzzz' WHERE id IN (1, 2);"
                "COMMIT;"
            )
            r2 = _run_cli_file(db_path, tx_sql, dialect="pg")
            self.assertEqual(r2.returncode, 0, r2.stderr)

            # Delete + insert back to same count with different indexed key
            del_sql = (
                "BEGIN;"
                "DELETE FROM t WHERE id = 2;"
                "INSERT INTO t VALUES (5, 25, 'eeee');"
                "COMMIT;"
            )
            r3 = _run_cli_file(db_path, del_sql, dialect="pg")
            self.assertEqual(r3.returncode, 0, r3.stderr)

            # Reopen and verify full table + index-backed lookup consistency
            chk_sql = (
                "SELECT id, k, v FROM t ORDER BY id;"
            )
            r4 = _run_cli_file(db_path, chk_sql, dialect="pg")
            self.assertEqual(r4.returncode, 0, r4.stderr)
            self.assertEqual(
                r4.stdout.strip().splitlines(),
                ["1\t10\tzzzz", "3\t30\tcccc", "4\t40\tdddd", "5\t25\teeee"],
            )
            r5 = _run_cli_file(
                db_path,
                "SELECT id FROM t WHERE k = 25;",
                dialect="pg",
            )
            self.assertEqual(r5.returncode, 0, r5.stderr)
            self.assertEqual(r5.stdout.strip(), "5")

    def test_pg_window_avg_exact_int64_overflow_division(self) -> None:
        # Both bounded frame (window-aggregate-over-frame) and running frame
        # (window-running-agg-partition) must divide dec-m exactly before float
        # conversion when all inputs are integers and SUM overflows int64.
        sql = (
            "CREATE TABLE wavg(i int, x bigint);"
            "INSERT INTO wavg VALUES (1, 9223372036854775807), (2, 9223372036854775807);"
            "SELECT i, "
            "AVG(x) OVER (ORDER BY i ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING), "
            "AVG(x) OVER (ORDER BY i) "
            "FROM wavg ORDER BY i;"
        )
        r = _run_cli(sql, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr)
        lines = r.stdout.strip().splitlines()
        self.assertEqual(len(lines), 2)
        # Row 1 bounded frame overflows (2 rows) -> exact 9223372036854775807.
        self.assertEqual(lines[0].split("\t")[:2], ["1", "9223372036854775807"])
        # Row 2 overflows in BOTH bounded and running frames -> exact 9223372036854775807.
        self.assertEqual(lines[1].split("\t"), ["2", "9223372036854775807", "9223372036854775807"])

        # Non-exact overflowing sum uses exact rational division before float conversion.
        sql_inexact = (
            "CREATE TABLE wavg2(i int, x bigint);"
            "INSERT INTO wavg2 VALUES (1, 9223372036854775807), (2, 2), (3, -9223372036854775807);"
            "SELECT AVG(x) OVER (ORDER BY i ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING) "
            "FROM wavg2 LIMIT 1;"
        )
        ri = _run_cli(sql_inexact, dialect="pg")
        self.assertEqual(ri.returncode, 0, ri.stderr)
        self.assertAlmostEqual(float(ri.stdout.strip()), 2.0 / 3.0, places=12)

    def test_persistence_forced_overflow_mixed_update_delete_append_with_cell_idx(self) -> None:
        # Exercise %persist-try-incr-append-fast directly under :overflow with
        # hs-cell-idx populated as a hash table, combining UPDATE + DELETE + APPEND
        # in one transaction (both same-spine tail delete and replaced-spine early
        # delete), verifying both in-memory snap invalidation and disk reopen.
        with tempfile.TemporaryDirectory() as td:
            db_path = os.path.join(td, "fovf.db")
            lisp = f"""
(load "{REPO_ROOT / "load.lisp"}")
(let* ((asql.util::*sql-dialect* :sqlite)
       (db (asql.exec:open-db "{db_path}")))
  (unwind-protect
       (progn
         (asql.exec:execute-sql db "CREATE TABLE t(id INTEGER PRIMARY KEY, k INTEGER, v TEXT);")
         (asql.exec:execute-sql db "CREATE INDEX idx_t_k ON t(k);")
         (asql.exec:execute-sql db "BEGIN;")
         (dotimes (i 70)
           (asql.exec:execute-sql db
             (format nil "INSERT INTO t VALUES (~D, 1, 'aaaa');" (1+ i))))
         (asql.exec:execute-sql db "COMMIT;")
         ;; Two multi-row PK-fast updates populate hs-cell-idx as a hash table
         ;; (first marks :deferred, second materializes the EQ hash table).
         (dotimes (_ 2)
           (asql.exec:execute-sql db "BEGIN;")
           (asql.exec:execute-sql db "UPDATE t SET v = 'bbbb' WHERE id = 1;")
           (asql.exec:execute-sql db "UPDATE t SET v = 'bbbb' WHERE id = 2;")
           (asql.exec:execute-sql db "COMMIT;"))
         (let* ((pager (asql.exec::asql-db-pager db))
                (ht (gethash pager asql.exec::*persist-heap-cache*))
                (snap (and ht (gethash "t" ht))))
           (unless (and snap (hash-table-p (asql.exec::hs-cell-idx snap)))
             (error "expected hs-cell-idx hash table before overflow tx, got ~S"
                    (and snap (asql.exec::hs-cell-idx snap)))))
         ;; Forced :overflow tx mixing UPDATE (60 rows + 5 repeats on id=1 -> >64
         ;; dirty entries while keeping distinct patch-count=62 <= 64), DELETE
         ;; (id=69 near tail, keeps same-spine=T), and APPEND (id=71, 72).
         (asql.exec:execute-sql db "BEGIN;")
         (loop for id from 1 to 60 do
           (asql.exec:execute-sql db (format nil "UPDATE t SET v = 'uuuu' WHERE id = ~D;" id)))
         (asql.exec:execute-sql db "DELETE FROM t WHERE id = 69;")
         (asql.exec:execute-sql db "INSERT INTO t VALUES (71, 1, 'nnnn');")
         (asql.exec:execute-sql db "INSERT INTO t VALUES (72, 1, 'mmmm');")
         (dotimes (_ 5)
           (asql.exec:execute-sql db "UPDATE t SET v = 'uuuu' WHERE id = 1;"))
         ;; Verify dirty-rows really overflowed before COMMIT.
         (unless (eq (asql.exec::asql-db-dirty-rows db) :overflow)
           (error "expected :overflow dirty-rows, got ~S" (asql.exec::asql-db-dirty-rows db)))
         (asql.exec:execute-sql db "COMMIT;")
         ;; Confirm hs-cell-idx was cleared if snap is still cached.
         (let* ((pager (asql.exec::asql-db-pager db))
                (ht (gethash pager asql.exec::*persist-heap-cache*))
                (snap (and ht (gethash "t" ht))))
           (when (and snap (hash-table-p (asql.exec::hs-cell-idx snap)))
             (error "expected hs-cell-idx cleared after overflow commit")))
         ;; Follow-up single-row UPDATE and DELETE using post-overflow snap.
         (asql.exec:execute-sql db "UPDATE t SET v = 'post' WHERE id = 72;")
         (asql.exec:execute-sql db "DELETE FROM t WHERE id = 68;")
         (format t "MEM_OK~%"))
    (asql.exec:close-db db)))
"""
            with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
                tf.write(lisp)
                lpath = tf.name
            try:
                env = os.environ.copy()
                env["ASQL_DIALECT"] = "sqlite"
                r = subprocess.run(
                    [DEFAULT_ARTERIAL, "run", lpath],
                    cwd=str(REPO_ROOT),
                    env=env,
                    text=True,
                    capture_output=True,
                    timeout=60,
                )
            finally:
                os.unlink(lpath)
            self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
            self.assertIn("MEM_OK", r.stdout)

            # Reopen and verify every single row + index consistency.
            r_all = _run_cli_file(
                db_path,
                "SELECT id, k, v FROM t ORDER BY id;",
                dialect="sqlite",
            )
            self.assertEqual(r_all.returncode, 0, r_all.stderr)
            got_rows = r_all.stdout.strip().splitlines()
            expected_rows = []
            for rid in range(1, 73):
                if rid in (68, 69):
                    continue
                if rid <= 60:
                    v = "uuuu"
                elif rid == 71:
                    v = "nnnn"
                elif rid == 72:
                    v = "post"
                else:
                    v = "aaaa"
                expected_rows.append(f"{rid}\t1\t{v}")
            self.assertEqual(got_rows, expected_rows)

            r_idx = _run_cli_file(
                db_path,
                "SELECT COUNT(*) FROM t WHERE k = 1;",
                dialect="sqlite",
            )
            self.assertEqual(r_idx.returncode, 0, r_idx.stderr)
            self.assertEqual(r_idx.stdout.strip(), "70")

            # Verify secondary-index lookup yields the exact expected rowids (no shifted slots).
            r_ids = _run_cli_file(
                db_path,
                "SELECT id FROM t WHERE k = 1 ORDER BY id;",
                dialect="sqlite",
            )
            self.assertEqual(r_ids.returncode, 0, r_ids.stderr)
            self.assertEqual(
                r_ids.stdout.strip().splitlines(),
                [str(rid) for rid in range(1, 73) if rid not in (68, 69)],
            )


if __name__ == "__main__":
    unittest.main()
