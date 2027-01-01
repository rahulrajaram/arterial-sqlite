"""Slice S5: WAL-style snapshot MVCC foundation tests (read-marks & max-txid)."""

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


class TestWalMvcc(unittest.TestCase):
    def test_read_marks_track_min_overlapping(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            wal_path = os.path.join(tmpdir, "marks.wal")
            out = _run_lisp(
                f'''
(let ((w (asql.wal:open-wal "{wal_path}")))
  (unwind-protect
      (progn
        (format t "EMPTY=~S~%" (asql.wal:wal-min-read-mark w))
        (let ((m1 (asql.wal:wal-acquire-read-mark w 10))
              (m2 (asql.wal:wal-acquire-read-mark w 4))
              (m3 (asql.wal:wal-acquire-read-mark w 4))
              (m4 (asql.wal:wal-acquire-read-mark w 15)))
          (format t "MIN_ALL=~S~%" (asql.wal:wal-min-read-mark w))
          ;; Releasing one of two identical LSN=4 marks keeps min at 4.
          (format t "REL_M2=~S~%" (asql.wal:wal-release-read-mark w m2))
          (format t "MIN_DUP=~S~%" (asql.wal:wal-min-read-mark w))
          ;; Double-releasing m2 is a no-op returning NIL.
          (format t "REL_M2_AGAIN=~S~%" (asql.wal:wal-release-read-mark w m2))
          ;; Releasing m3 advances min to 10.
          (format t "REL_M3=~S~%" (asql.wal:wal-release-read-mark w m3))
          (format t "MIN_AFTER_4=~S~%" (asql.wal:wal-min-read-mark w))
          ;; Releasing m1 advances min to 15.
          (asql.wal:wal-release-read-mark w m1)
          (format t "MIN_AFTER_10=~S~%" (asql.wal:wal-min-read-mark w))
          ;; Releasing final mark clears min back to NIL.
          (asql.wal:wal-release-read-mark w m4)
          (format t "MIN_FINAL=~S~%" (asql.wal:wal-min-read-mark w))))
    (asql.wal:close-wal w)))
'''
            )
            lines = dict(
                line.split("=", 1) for line in out.strip().splitlines() if "=" in line
            )
            self.assertEqual(lines.get("EMPTY"), "NIL")
            self.assertEqual(lines.get("MIN_ALL"), "4")
            self.assertEqual(lines.get("REL_M2"), "T")
            self.assertEqual(lines.get("MIN_DUP"), "4")
            self.assertEqual(lines.get("REL_M2_AGAIN"), "NIL")
            self.assertEqual(lines.get("REL_M3"), "T")
            self.assertEqual(lines.get("MIN_AFTER_4"), "10")
            self.assertEqual(lines.get("MIN_AFTER_10"), "15")
            self.assertEqual(lines.get("MIN_FINAL"), "NIL")

    def test_checkpoint_defers_reset_while_read_mark_active(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            db_path = os.path.join(tmpdir, "ckpt.db")
            wal_path = db_path + ".wal"
            out = _run_lisp(
                f'''
(let ((pager (asql.storage:open-pager "{db_path}" :buffer-pages 8))
      (w (asql.wal:open-wal "{wal_path}"))
      (asql.wal::*wal-retire-bytes-override* 0))
  (unwind-protect
      (progn
        (asql.storage::pager-enable-wal pager)
        (let* ((pid (asql.storage:pager-allocate-page pager))
               (img (asql.storage:pager-read-page pager pid)))
          (setf (aref img 0) 42)
          (asql.storage::pager-stage-page pager pid img)
          (let ((pin-lsn (asql.wal::wal-lsn w)))
            (asql.wal:wal-append w :begin 11)
            (asql.wal:wal-append w :page-after 11 :page-id pid :payload img)
            (asql.wal:wal-append w :commit 11)
            (asql.wal:wal-sync w)
            (let ((before-pos (asql.wal::wal-pos w))
                  (mark (asql.wal:wal-acquire-read-mark w pin-lsn)))
              ;; Checkpoint with active read-mark writes :checkpoint but must NOT reset WAL.
              (asql.wal:wal-checkpoint w pager)
              (format t "BEFORE_POS=~D~%" before-pos)
              (format t "PINNED_POS=~D~%" (asql.wal::wal-pos w))
              (format t "PINNED_LSN=~D~%" (asql.wal::wal-lsn w))
              (format t "PINNED_MIN=~S~%" (asql.wal:wal-min-read-mark w))
              ;; Release mark, stage another page edit, and checkpoint again -> WAL resets.
              (asql.wal:wal-release-read-mark w mark)
              (setf (aref img 1) 99)
              (asql.storage::pager-stage-page pager pid img)
              (asql.wal:wal-checkpoint w pager)
              (format t "RELEASED_POS=~D~%" (asql.wal::wal-pos w))
              (format t "RELEASED_LSN=~D~%" (asql.wal::wal-lsn w))
              (format t "RELEASED_MIN=~S~%" (asql.wal:wal-min-read-mark w))))))
    (asql.wal:close-wal w)
    (asql.storage:close-pager pager)))
'''
            )
            lines = dict(
                line.split("=", 1) for line in out.strip().splitlines() if "=" in line
            )
            self.assertGreater(int(lines["PINNED_POS"]), int(lines["BEFORE_POS"]))
            self.assertGreater(int(lines["PINNED_LSN"]), 0)
            self.assertEqual(lines["PINNED_MIN"], "0")
            self.assertEqual(lines["RELEASED_POS"], "0")
            self.assertEqual(lines["RELEASED_LSN"], "0")
            self.assertEqual(lines["RELEASED_MIN"], "NIL")

    def test_max_txid_recovers_across_reopen(self):
        with tempfile.TemporaryDirectory() as tmpdir:
            db_path = os.path.join(tmpdir, "txid.db")
            wal_path = db_path + ".wal"
            out = _run_lisp(
                f'''
(let ((payload (asql.util:make-octet-vec asql.storage:+page-size+)))
  (let ((w (asql.wal:open-wal "{wal_path}")))
    (unwind-protect
        (progn
          (format t "INIT_MAX=~D~%" (asql.wal:wal-max-txid w))
          (asql.wal:wal-append w :begin 7)
          (asql.wal:wal-append w :commit 7)
          (format t "AFTER_APPEND=~D~%" (asql.wal:wal-max-txid w))
          ;; Exercise the 3-record autocommit batch fast path with txid 42.
          (asql.wal::wal-append-batch
           w
           (list (list :begin 42 0 nil)
                 (list :page-after 42 1 payload)
                 (list :commit 42 0 nil)))
          (format t "AFTER_BATCH=~D~%" (asql.wal:wal-max-txid w))
          (asql.wal:wal-sync w))
      (asql.wal:close-wal w)))
  ;; Reopen WAL and verify wal-max-txid recovers >= highest txid seen.
  (let ((w2 (asql.wal:open-wal "{wal_path}")))
    (unwind-protect
        (progn
          (format t "REOPEN_MAX=~D~%" (asql.wal:wal-max-txid w2))
          ;; wal-reset must preserve high-water wal-max-txid in memory.
          (asql.wal::wal-reset w2)
          (format t "AFTER_RESET_MAX=~D~%" (asql.wal:wal-max-txid w2)))
      (asql.wal:close-wal w2))))
'''
            )
            lines = dict(
                line.split("=", 1) for line in out.strip().splitlines() if "=" in line
            )
            self.assertEqual(int(lines["INIT_MAX"]), 0)
            self.assertEqual(int(lines["AFTER_APPEND"]), 7)
            self.assertEqual(int(lines["AFTER_BATCH"]), 42)
            self.assertGreaterEqual(int(lines["REOPEN_MAX"]), 42)
            self.assertGreaterEqual(int(lines["AFTER_RESET_MAX"]), 42)


if __name__ == "__main__":
    unittest.main()
