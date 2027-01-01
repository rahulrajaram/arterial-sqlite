"""Slice S9: durable txid seeding, MVCC snapshot read-marks, and pager read isolation."""

import os
import shutil
import subprocess
import tempfile
import unittest


REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def _find_arterial():
    bin_path = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial")
    if not bin_path:
        raise unittest.SkipTest("ARTERIAL_BIN not set and arterial not on PATH")
    return bin_path


def _run_lisp(expr: str) -> str:
    arterial = _find_arterial()
    load_lisp = os.path.join(REPO_ROOT, "load.lisp")
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(f'(load "{load_lisp}")\n')
        tf.write(expr + "\n")
        script_path = tf.name
    try:
        env = os.environ.copy()
        env["ASQL_ROOT"] = REPO_ROOT
        proc = subprocess.run(
            [arterial, "run", script_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
            )
        return proc.stdout
    finally:
        try:
            os.unlink(script_path)
        except OSError:
            pass


def _parse_kv(output: str) -> dict:
    return dict(
        line.split("=", 1) for line in output.strip().splitlines() if "=" in line
    )


class TestMvccTx(unittest.TestCase):
    def test_tx_manager_seeds_next_tx_id_above_wal_max_txid(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            wal_path = os.path.join(tmpdir, "seed.wal")
            out = _run_lisp(
                f'''
(let ((w1 (asql.wal:open-wal "{wal_path}")))
  (unwind-protect
      (progn
        (asql.wal:wal-append w1 :begin 57)
        (asql.wal:wal-append w1 :commit 57)
        (asql.wal:wal-sync w1))
    (asql.wal:close-wal w1)))
(let ((w2 (asql.wal:open-wal "{wal_path}")))
  (unwind-protect
      (let* ((tm (asql.wal::make-tx-manager :wal w2))
             (max-id (asql.wal:wal-max-txid w2))
             (first-tx (asql.wal:begin-tx tm)))
        (format t "WAL_MAX=~D~%" max-id)
        (format t "NEXT_TX_ID=~D~%" first-tx)
        (asql.wal:rollback-tx tm))
    (asql.wal:close-wal w2)))
'''
            )
            kv = _parse_kv(out)
            wal_max = int(kv["WAL_MAX"])
            next_tx = int(kv["NEXT_TX_ID"])
            self.assertGreaterEqual(wal_max, 57)
            self.assertGreater(next_tx, wal_max)

    def test_mvcc_snapshot_pins_and_releases_overlapping_read_marks(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            wal_path = os.path.join(tmpdir, "snap.wal")
            out = _run_lisp(
                f'''
(let ((w (asql.wal:open-wal "{wal_path}")))
  (unwind-protect
      (let ((tm (asql.wal::make-tx-manager :wal w)))
        (format t "INIT_MIN=~S~%" (asql.wal:wal-min-read-mark w))
        (let ((s1 (asql.wal:mvcc-begin-snapshot tm)))
          (asql.wal:wal-append w :begin 1)
          (asql.wal:wal-append w :commit 1)
          (let ((s2 (asql.wal:mvcc-begin-snapshot tm 99)))
            (asql.wal:wal-append w :begin 2)
            (asql.wal:wal-append w :commit 2)
            (let ((s3 (asql.wal:mvcc-begin-snapshot tm)))
              (format t "S1_LSN=~D~%" (asql.wal:mvcc-snapshot-read-lsn s1))
              (format t "S2_LSN=~D~%" (asql.wal:mvcc-snapshot-read-lsn s2))
              (format t "S2_TXID=~D~%" (asql.wal:mvcc-snapshot-tx-id s2))
              (format t "S3_LSN=~D~%" (asql.wal:mvcc-snapshot-read-lsn s3))
              (format t "MIN_ALL=~S~%" (asql.wal:wal-min-read-mark w))
              ;; Release oldest -> min advances to s2's LSN.
              (format t "END_S1=~S~%" (asql.wal:mvcc-end-snapshot tm s1))
              (format t "END_S1_DUP=~S~%" (asql.wal:mvcc-end-snapshot tm s1))
              (format t "MIN_AFTER_S1=~S~%" (asql.wal:wal-min-read-mark w))
              ;; Release newest -> min remains at s2's LSN.
              (format t "END_S3=~S~%" (asql.wal:mvcc-end-snapshot tm s3))
              (format t "MIN_AFTER_S3=~S~%" (asql.wal:wal-min-read-mark w))
              ;; Release final snapshot -> min clears back to NIL.
              (format t "END_S2=~S~%" (asql.wal:mvcc-end-snapshot tm s2))
              (format t "MIN_FINAL=~S~%" (asql.wal:wal-min-read-mark w))))))
    (asql.wal:close-wal w)))
'''
            )
            kv = _parse_kv(out)
            self.assertEqual(kv["INIT_MIN"], "NIL")
            self.assertEqual(int(kv["S1_LSN"]), 0)
            self.assertEqual(int(kv["S2_LSN"]), 2)
            self.assertEqual(int(kv["S2_TXID"]), 99)
            self.assertEqual(int(kv["S3_LSN"]), 4)
            self.assertEqual(kv["MIN_ALL"], "0")
            self.assertEqual(kv["END_S1"], "T")
            self.assertEqual(kv["END_S1_DUP"], "NIL")
            self.assertEqual(kv["MIN_AFTER_S1"], "2")
            self.assertEqual(kv["END_S3"], "T")
            self.assertEqual(kv["MIN_AFTER_S3"], "2")
            self.assertEqual(kv["END_S2"], "T")
            self.assertEqual(kv["MIN_FINAL"], "NIL")

    def test_pager_read_page_copy_and_snapshot_isolation(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            db_path = os.path.join(tmpdir, "iso.db")
            out = _run_lisp(
                f'''
(let ((pager (asql.storage:open-pager "{db_path}" :buffer-pages 8)))
  (unwind-protect
      (progn
        (let ((pid (asql.storage:pager-allocate-page pager)))
          (let ((init (asql.util:make-octet-vec asql.storage:+page-size+)))
            (setf (aref init 0) 11)
            (asql.storage:pager-write-page pager pid init)
            (asql.storage:pager-sync pager))
          ;; pager-read-page-copy must return an isolated copy unaffected by frame mutation.
          (let ((copy (asql.storage:pager-read-page-copy pager pid))
                (frame (asql.storage::pager-pin-frame pager pid)))
            (unwind-protect
                 (progn
                   (setf (aref (asql.storage::bframe-data frame) 0) 88)
                   (format t "COPY_AFTER_MUT=~D~%" (aref copy 0))
                   (format t "LIVE_AFTER_MUT=~D~%" (aref (asql.storage::bframe-data frame) 0)))
              (asql.storage::pager-unpin-frame pager frame)))
          ;; Enable WAL staging and write an uncommitted image.
          (asql.storage::pager-enable-wal pager)
          (let ((uncommitted (asql.util:make-octet-vec asql.storage:+page-size+)))
            (setf (aref uncommitted 0) 222)
            (asql.storage::pager-stage-page pager pid uncommitted))
          ;; Without snapshot-frames, snapshot read bypasses uncommitted pg-staging (sees disk=11).
          (let ((s-disk (asql.storage:pager-read-snapshot-page pager pid)))
            (format t "SNAP_BYPASS_STAGING=~D~%" (aref s-disk 0)))
          ;; With pinned snapshot-frames, snapshot read returns isolated copy of pinned image (77).
          (let ((snap-tab (make-hash-table :test 'eql))
                (pinned (asql.util:make-octet-vec asql.storage:+page-size+)))
            (setf (aref pinned 0) 77)
            (setf (gethash pid snap-tab) pinned)
            (asql.storage:pager-set-snapshot-frames pager snap-tab)
            (let ((s-pinned (asql.storage:pager-read-snapshot-page pager pid)))
              (setf (aref pinned 0) 99)
              (format t "SNAP_PINNED_COPY=~D~%" (aref s-pinned 0)))
            (asql.storage:pager-set-snapshot-frames pager nil))))
    (asql.storage:close-pager pager)))
'''
            )
            kv = _parse_kv(out)
            self.assertEqual(int(kv["COPY_AFTER_MUT"]), 11)
            self.assertEqual(int(kv["LIVE_AFTER_MUT"]), 88)
            self.assertEqual(int(kv["SNAP_BYPASS_STAGING"]), 11)
            self.assertEqual(int(kv["SNAP_PINNED_COPY"]), 77)


if __name__ == "__main__":
    unittest.main()
