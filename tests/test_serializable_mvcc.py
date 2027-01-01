"""Slice S19: opt-in single-node Serializable MVCC conflict detector (SQLSTATE 40001)."""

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


class TestSerializableMvcc(unittest.TestCase):
    def test_disjoint_concurrent_transactions_both_commit(self):
        out = _run_lisp(
            '''
(let* ((tr (asql.wal:make-ssi-tracker))
       (t1 (asql.wal:ssi-begin-tx tr))
       (t2 (asql.wal:ssi-begin-tx tr)))
  (asql.wal:ssi-record-read t1 "k1")
  (asql.wal:ssi-record-write t1 "k1")
  (asql.wal:ssi-record-read t2 "k2")
  (asql.wal:ssi-record-write t2 "k2")
  (let ((s1 (asql.wal:ssi-validate-and-commit tr t1))
        (s2 (asql.wal:ssi-validate-and-commit tr t2)))
    (format t "S1=~D~%" s1)
    (format t "S2=~D~%" s2)
    (format t "FINAL_SEQ=~D~%" (asql.wal:ssi-tracker-commit-seq tr))
    (format t "COUNT=~D~%" (asql.wal:ssi-tracker-count tr))))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(int(kv["S1"]), 1)
        self.assertEqual(int(kv["S2"]), 2)
        self.assertEqual(int(kv["FINAL_SEQ"]), 2)
        self.assertEqual(int(kv["COUNT"]), 2)

    def test_write_skew_aborts_second_tx_with_40001(self):
        out = _run_lisp(
            '''
(let* ((tr (asql.wal:make-ssi-tracker))
       (ta (asql.wal:ssi-begin-tx tr))
       (tb (asql.wal:ssi-begin-tx tr)))
  ;; Classic write skew: A reads K1 & writes K2; B reads K2 & writes K1.
  (asql.wal:ssi-record-read ta "K1")
  (asql.wal:ssi-record-write ta "K2")
  (asql.wal:ssi-record-read tb "K2")
  (asql.wal:ssi-record-write tb "K1")
  (let ((sa (asql.wal:ssi-validate-and-commit tr ta)))
    (format t "SA=~D~%" sa))
  (handler-case
      (progn
        (asql.wal:ssi-validate-and-commit tr tb)
        (format t "TB_RESULT=COMMITTED~%"))
    (asql.util:sql-runtime-error (e)
      (format t "TB_RESULT=ABORTED~%")
      (format t "TB_CODE=~A~%" (asql.util:asql-error-code e))
      (format t "TB_MSG=~A~%" (asql.util:asql-error-message e))))
  ;; Verify tracker seq did not advance on abort.
  (format t "FINAL_SEQ=~D~%" (asql.wal:ssi-tracker-commit-seq tr)))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(int(kv["SA"]), 1)
        self.assertEqual(kv["TB_RESULT"], "ABORTED")
        self.assertEqual(kv["TB_CODE"], "40001")
        self.assertIn("could not serialize", kv["TB_MSG"])
        self.assertEqual(int(kv["FINAL_SEQ"]), 1)

    def test_lost_update_ww_conflict_aborts_second_tx_with_40001(self):
        out = _run_lisp(
            '''
(let* ((tr (asql.wal:make-ssi-tracker))
       (t1 (asql.wal:ssi-begin-tx tr))
       (t2 (asql.wal:ssi-begin-tx tr)))
  ;; Blind ww-conflict: both write K1 without reading it.
  (asql.wal:ssi-record-write t1 "K1")
  (asql.wal:ssi-record-write t2 "K1")
  (format t "S1=~D~%" (asql.wal:ssi-validate-and-commit tr t1))
  (handler-case
      (progn
        (asql.wal:ssi-validate-and-commit tr t2)
        (format t "T2_RESULT=COMMITTED~%"))
    (asql.util:sql-runtime-error (e)
      (format t "T2_RESULT=ABORTED~%")
      (format t "T2_CODE=~A~%" (asql.util:asql-error-code e))))
  (format t "FINAL_SEQ=~D~%" (asql.wal:ssi-tracker-commit-seq tr)))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(int(kv["S1"]), 1)
        self.assertEqual(kv["T2_RESULT"], "ABORTED")
        self.assertEqual(kv["T2_CODE"], "40001")
        self.assertEqual(int(kv["FINAL_SEQ"]), 1)

    def test_read_only_stale_read_strict_vs_non_conflict(self):
        out = _run_lisp(
            '''
(let* ((tr (asql.wal:make-ssi-tracker))
       (ro-conflict (asql.wal:ssi-begin-tx tr))
       (ro-clean (asql.wal:ssi-begin-tx tr))
       (writer (asql.wal:ssi-begin-tx tr)))
  (asql.wal:ssi-record-read ro-conflict "acct:1")
  (asql.wal:ssi-record-read ro-clean "acct:2")
  (asql.wal:ssi-record-write writer "acct:1")
  (format t "WRITER_SEQ=~D~%" (asql.wal:ssi-validate-and-commit tr writer))
  ;; Conflicting read-only tx fails under strict validation (default T).
  (handler-case
      (progn
        (asql.wal:ssi-validate-and-commit tr ro-conflict)
        (format t "RO_CONFLICT=COMMITTED~%"))
    (asql.util:sql-runtime-error (e)
      (format t "RO_CONFLICT=ABORTED~%")
      (format t "RO_CODE=~A~%" (asql.util:asql-error-code e))))
  ;; Same conflicting read-only tx succeeds when :strict NIL.
  (format t "RO_RELAXED_SEQ=~D~%" (asql.wal:ssi-validate-and-commit tr ro-conflict :strict nil))
  ;; Non-conflicting read-only tx succeeds under strict validation.
  (format t "RO_CLEAN_SEQ=~D~%" (asql.wal:ssi-validate-and-commit tr ro-clean :strict t))
  ;; Read-only commits do not advance commit-seq or consume ring capacity.
  (format t "FINAL_SEQ=~D~%" (asql.wal:ssi-tracker-commit-seq tr))
  (format t "COUNT=~D~%" (asql.wal:ssi-tracker-count tr)))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(int(kv["WRITER_SEQ"]), 1)
        self.assertEqual(kv["RO_CONFLICT"], "ABORTED")
        self.assertEqual(kv["RO_CODE"], "40001")
        self.assertEqual(int(kv["RO_RELAXED_SEQ"]), 1)
        self.assertEqual(int(kv["RO_CLEAN_SEQ"]), 1)
        self.assertEqual(int(kv["FINAL_SEQ"]), 1)
        self.assertEqual(int(kv["COUNT"]), 1)

    def test_bounded_ring_eviction_and_recent_conflict_preserved(self):
        out = _run_lisp(
            '''
(let ((tr (asql.wal:make-ssi-tracker :capacity 8)))
  ;; Push 300 committed disjoint transactions; ring count must stay bounded at 8.
  (dotimes (i 300)
    (let ((tx (asql.wal:ssi-begin-tx tr)))
      (asql.wal:ssi-record-write tx (cons :row i))
      (asql.wal:ssi-validate-and-commit tr tx)))
  (format t "SEQ_AFTER_300=~D~%" (asql.wal:ssi-tracker-commit-seq tr))
  (format t "CAP=~D~%" (asql.wal:ssi-tracker-capacity tr))
  (format t "COUNT=~D~%" (asql.wal:ssi-tracker-count tr))
  ;; A conflict against a key still in the 8-slot ring must still abort with 40001.
  (let ((stale (asql.wal:ssi-begin-tx tr))
        (recent (asql.wal:ssi-begin-tx tr)))
    (asql.wal:ssi-record-read stale "hot")
    (asql.wal:ssi-record-write recent "hot")
    (asql.wal:ssi-validate-and-commit tr recent)
    (handler-case
        (progn
          (asql.wal:ssi-validate-and-commit tr stale)
          (format t "RECENT_CHECK=COMMITTED~%"))
      (asql.util:sql-runtime-error (e)
        (format t "RECENT_CHECK=ABORTED~%")
        (format t "RECENT_CODE=~A~%" (asql.util:asql-error-code e))))))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(int(kv["SEQ_AFTER_300"]), 300)
        self.assertEqual(int(kv["CAP"]), 8)
        self.assertEqual(int(kv["COUNT"]), 8)
        self.assertEqual(kv["RECENT_CHECK"], "ABORTED")
        self.assertEqual(kv["RECENT_CODE"], "40001")


if __name__ == "__main__":
    unittest.main()
