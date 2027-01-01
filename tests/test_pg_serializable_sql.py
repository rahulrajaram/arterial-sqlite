"""Slice S23: SQL-level opt-in Serializable isolation (SSI / SQLSTATE 40001)
and PR #14 generate_series unterminated-args syntax error fix."""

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


SESSION_HELPER = '''
(defun make-test-session (shared)
  (let ((db (asql.exec::%make-asql-db
             :tables (asql.exec::asql-db-tables shared)
             :indexes (asql.exec::asql-db-indexes shared)
             :dirty-tables (make-hash-table :test 'equal)
             :dirty-indexes (make-hash-table :test 'equal)
             :layout (make-hash-table :test 'equal)
             :btree-roots (make-hash-table :test 'equal)
             :path (asql.exec::asql-db-path shared))))
    (setf (asql.exec::asql-db-shared db) shared
          (asql.exec::asql-db-txm db) (asql.wal::make-tx-manager))
    db))

(defun show-val (db sql)
  (let ((res (asql.exec:execute-sql db sql)))
    (caar (asql.exec:result-rows res))))
'''


class TestPgSerializableSql(unittest.TestCase):
    def test_show_and_set_transaction_isolation(self):
        out = _run_lisp(
            SESSION_HELPER
            + '''
(let ((db (asql.exec:open-db ":memory:")))
  (format t "DEFAULT_ISO=~A~%" (show-val db "SHOW default_transaction_isolation"))
  (format t "TX_ISO_INIT=~A~%" (show-val db "SHOW transaction_isolation"))
  (asql.exec:execute-sql db "SET default_transaction_isolation = 'serializable'")
  (format t "DEFAULT_ISO_SER=~A~%" (show-val db "SHOW default_transaction_isolation"))
  (format t "TX_ISO_AFTER_DEFAULT=~A~%" (show-val db "SHOW transaction_isolation"))
  (asql.exec:execute-sql db "BEGIN")
  (format t "TX_ISO_IN_TX=~A~%" (show-val db "SHOW transaction_isolation"))
  (asql.exec:execute-sql db "COMMIT")
  (asql.exec:execute-sql db "SET SESSION TRANSACTION ISOLATION LEVEL REPEATABLE READ")
  (format t "TX_ISO_SET_SESSION=~A~%" (show-val db "SHOW transaction_isolation"))
  (asql.exec:execute-sql db "BEGIN ISOLATION LEVEL READ UNCOMMITTED READ WRITE")
  (format t "TX_ISO_RU=~A~%" (show-val db "SHOW transaction_isolation"))
  (asql.exec:execute-sql db "COMMIT")
  (asql.exec:execute-sql db "BEGIN WORK ISOLATION LEVEL SERIALIZABLE READ ONLY")
  (format t "TX_ISO_WORK_SER=~A~%" (show-val db "SHOW transaction_isolation"))
  (format t "TX_RO_WORK_SER=~A~%" (show-val db "SHOW transaction_read_only"))
  (asql.exec:execute-sql db "ROLLBACK")
  (asql.exec:execute-sql db "SET default_transaction_isolation = 'read committed'")
  (format t "DEFAULT_ISO_RESET=~A~%" (show-val db "SHOW default_transaction_isolation")))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["DEFAULT_ISO"], "read committed")
        self.assertEqual(kv["TX_ISO_INIT"], "read committed")
        self.assertEqual(kv["DEFAULT_ISO_SER"], "serializable")
        self.assertEqual(kv["TX_ISO_AFTER_DEFAULT"], "serializable")
        self.assertEqual(kv["TX_ISO_IN_TX"], "serializable")
        self.assertEqual(kv["TX_ISO_SET_SESSION"], "repeatable read")
        self.assertEqual(kv["TX_ISO_RU"], "read uncommitted")
        self.assertEqual(kv["TX_ISO_WORK_SER"], "serializable")
        self.assertEqual(kv["TX_RO_WORK_SER"], "on")
        self.assertEqual(kv["DEFAULT_ISO_RESET"], "read committed")

    def test_serializable_happy_path_and_disjoint_commits(self):
        out = _run_lisp(
            SESSION_HELPER
            + '''
(let ((shared (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql shared "CREATE TABLE a (id INT PRIMARY KEY, v INT)")
  (asql.exec:execute-sql shared "CREATE TABLE b (id INT PRIMARY KEY, v INT)")
  (asql.exec:execute-sql shared "INSERT INTO a VALUES (1, 10)")
  (asql.exec:execute-sql shared "INSERT INTO b VALUES (1, 20)")
  (let ((s1 (make-test-session shared))
        (s2 (make-test-session shared)))
    (asql.exec:execute-sql s1 "BEGIN ISOLATION LEVEL SERIALIZABLE")
    (format t "S1_ISO=~A~%" (show-val s1 "SHOW transaction_isolation"))
    (asql.exec:execute-sql s2 "BEGIN TRANSACTION ISOLATION LEVEL SERIALIZABLE")
    (asql.exec:execute-sql s1 "SELECT v FROM a WHERE id = 1")
    (asql.exec:execute-sql s1 "UPDATE a SET v = 11 WHERE id = 1")
    (asql.exec:execute-sql s2 "SELECT v FROM b WHERE id = 1")
    (asql.exec:execute-sql s2 "UPDATE b SET v = 22 WHERE id = 1")
    (asql.exec:execute-sql s1 "COMMIT")
    (format t "S1_STATUS=COMMITTED~%")
    (asql.exec:execute-sql s2 "COMMIT")
    (format t "S2_STATUS=COMMITTED~%")
    (format t "A_VAL=~A~%" (show-val shared "SELECT v FROM a WHERE id = 1"))
    (format t "B_VAL=~A~%" (show-val shared "SELECT v FROM b WHERE id = 1"))
    (format t "S1_POST_ISO=~A~%" (show-val s1 "SHOW transaction_isolation"))))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["S1_ISO"], "serializable")
        self.assertEqual(kv["S1_STATUS"], "COMMITTED")
        self.assertEqual(kv["S2_STATUS"], "COMMITTED")
        self.assertEqual(int(kv["A_VAL"]), 11)
        self.assertEqual(int(kv["B_VAL"]), 22)
        self.assertEqual(kv["S1_POST_ISO"], "read committed")

    def test_serializable_write_skew_aborts_with_40001(self):
        out = _run_lisp(
            SESSION_HELPER
            + '''
(let ((shared (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql shared "CREATE TABLE doctors (id INT PRIMARY KEY, on_call INT)")
  (asql.exec:execute-sql shared "INSERT INTO doctors VALUES (1, 1)")
  (asql.exec:execute-sql shared "INSERT INTO doctors VALUES (2, 1)")
  (let ((s1 (make-test-session shared))
        (s2 (make-test-session shared)))
    (asql.exec:execute-sql s1 "BEGIN ISOLATION LEVEL SERIALIZABLE")
    (asql.exec:execute-sql s2 "BEGIN ISOLATION LEVEL SERIALIZABLE")
    ;; Classic write skew: both see 2 on call and each flips a different doctor off call.
    (format t "S1_CNT=~A~%" (show-val s1 "SELECT count(*) FROM doctors WHERE on_call = 1"))
    (format t "S2_CNT=~A~%" (show-val s2 "SELECT count(*) FROM doctors WHERE on_call = 1"))
    (asql.exec:execute-sql s1 "UPDATE doctors SET on_call = 0 WHERE id = 1")
    (asql.exec:execute-sql s2 "UPDATE doctors SET on_call = 0 WHERE id = 2")
    (asql.exec:execute-sql s1 "COMMIT")
    (format t "S1_RESULT=COMMITTED~%")
    (handler-case
        (progn
          (asql.exec:execute-sql s2 "COMMIT")
          (format t "S2_RESULT=COMMITTED~%"))
      (asql.util:sql-runtime-error (e)
        (format t "S2_RESULT=ABORTED~%")
        (format t "S2_CODE=~A~%" (asql.util:asql-error-code e))
        (format t "S2_MSG=~A~%" (asql.util:asql-error-message e))
        (asql.exec:execute-sql s2 "ROLLBACK")))
    ;; Doctor 2 must still be on call because S2 aborted cleanly.
    (format t "ON_CALL_COUNT=~A~%" (show-val shared "SELECT count(*) FROM doctors WHERE on_call = 1"))))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(int(kv["S1_CNT"]), 2)
        self.assertEqual(int(kv["S2_CNT"]), 2)
        self.assertEqual(kv["S1_RESULT"], "COMMITTED")
        self.assertEqual(kv["S2_RESULT"], "ABORTED")
        self.assertEqual(kv["S2_CODE"], "40001")
        self.assertIn(
            "could not serialize access due to read/write dependencies among transactions",
            kv["S2_MSG"],
        )
        self.assertEqual(int(kv["ON_CALL_COUNT"]), 1)

    def test_default_read_committed_skips_ssi_conflict(self):
        out = _run_lisp(
            SESSION_HELPER
            + '''
(let ((shared (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql shared "CREATE TABLE doctors (id INT PRIMARY KEY, on_call INT)")
  (asql.exec:execute-sql shared "INSERT INTO doctors VALUES (1, 1)")
  (asql.exec:execute-sql shared "INSERT INTO doctors VALUES (2, 1)")
  (let ((s1 (make-test-session shared))
        (s2 (make-test-session shared)))
    (asql.exec:execute-sql s1 "BEGIN")
    (asql.exec:execute-sql s2 "BEGIN")
    (asql.exec:execute-sql s1 "SELECT count(*) FROM doctors WHERE on_call = 1")
    (asql.exec:execute-sql s2 "SELECT count(*) FROM doctors WHERE on_call = 1")
    (asql.exec:execute-sql s1 "UPDATE doctors SET on_call = 0 WHERE id = 1")
    (asql.exec:execute-sql s2 "UPDATE doctors SET on_call = 0 WHERE id = 2")
    (asql.exec:execute-sql s1 "COMMIT")
    (asql.exec:execute-sql s2 "COMMIT")
    (format t "BOTH=COMMITTED~%")
    (format t "ON_CALL_COUNT=~A~%" (show-val shared "SELECT count(*) FROM doctors WHERE on_call = 1"))))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["BOTH"], "COMMITTED")
        self.assertEqual(int(kv["ON_CALL_COUNT"]), 0)

    def test_set_local_transaction_isolation_enables_ssi(self):
        out = _run_lisp(
            SESSION_HELPER
            + '''
(let ((shared (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql shared "CREATE TABLE acct (id INT PRIMARY KEY, bal INT)")
  (asql.exec:execute-sql shared "INSERT INTO acct VALUES (1, 100)")
  (let ((s1 (make-test-session shared))
        (s2 (make-test-session shared)))
    (asql.exec:execute-sql s1 "BEGIN")
    (asql.exec:execute-sql s1 "SET LOCAL TRANSACTION ISOLATION LEVEL SERIALIZABLE")
    (asql.exec:execute-sql s2 "BEGIN")
    (asql.exec:execute-sql s2 "SET TRANSACTION ISOLATION LEVEL SERIALIZABLE")
    (asql.exec:execute-sql s1 "SELECT bal FROM acct WHERE id = 1")
    (asql.exec:execute-sql s2 "SELECT bal FROM acct WHERE id = 1")
    (asql.exec:execute-sql s1 "UPDATE acct SET bal = 90 WHERE id = 1")
    (asql.exec:execute-sql s1 "COMMIT")
    (handler-case
        (progn
          (asql.exec:execute-sql s2 "UPDATE acct SET bal = 80 WHERE id = 1")
          (asql.exec:execute-sql s2 "COMMIT")
          (format t "S2_RESULT=COMMITTED~%"))
      (asql.util:sql-runtime-error (e)
        (format t "S2_RESULT=ABORTED~%")
        (format t "S2_CODE=~A~%" (asql.util:asql-error-code e))
        (asql.exec:execute-sql s2 "ROLLBACK")))
    (format t "BAL=~A~%" (show-val shared "SELECT bal FROM acct WHERE id = 1"))))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["S2_RESULT"], "ABORTED")
        self.assertEqual(kv["S2_CODE"], "40001")
        self.assertEqual(int(kv["BAL"]), 90)

    def test_unterminated_generate_series_raises_syntax_error(self):
        out = _run_lisp(
            '''
(let ((asql.sql::*sql-dialect* :postgres))
  (handler-case
      (progn
        (asql.sql:parse-sql "SELECT * FROM generate_series(1, 10")
        (format t "RESULT=OK~%"))
    (asql.util:asql-error (e)
      (format t "RESULT=ERROR~%")
      (format t "CODE=~A~%" (asql.util:asql-error-code e))
      (format t "MSG=~A~%" (asql.util:asql-error-message e)))))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["RESULT"], "ERROR")
        self.assertEqual(kv["CODE"], "42601")
        self.assertIn("generate_series", kv["MSG"])


if __name__ == "__main__":
    unittest.main()
