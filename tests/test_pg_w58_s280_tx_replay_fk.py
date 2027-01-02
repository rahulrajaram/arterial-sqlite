#!/usr/bin/env python3
"""Wave 58 S280 tests: tx-replay-into-shared deferred FK handling.

Covers:
1. Pgwire isolated file-backed DB:
   - BEGIN; SET CONSTRAINTS ALL DEFERRED; INSERT child before parent; COMMIT
     succeeds (tx_status='I') and persists to disk across connections/restart.
   - BEGIN; SET CONSTRAINTS ALL DEFERRED; INSERT child; INSERT parent;
     SET CONSTRAINTS ALL IMMEDIATE; COMMIT succeeds (tx_status='I').
   - Genuine deferred FK violation at COMMIT fails with 23503 and leaves no
     orphan row on shared/disk after ROLLBACK.
   - Concurrent parent DELETE on a second session before COMMIT fails session 1's
     COMMIT with 23503 (proving fk-deferred-commit runs on shared at end of replay)
     and leaves no orphan row.
   - ON DELETE RESTRICT is still checked immediately even under
     SET CONSTRAINTS ALL DEFERRED.
2. Direct Lisp unit tests:
   - tx-replay-into-shared saves and restores shared's defer-fk-all and
     deferred-fk-pending cleanly on success, mid-replay error (23505), and
     end-of-replay fk-deferred-commit error (23503), with no orphan row left.
   - ON DELETE RESTRICT still fails immediately inside tx-replay-into-shared
     even when replay runs with defer-fk-all enabled.
   - SQLite dialect keeps tx-active=T on failed COMMIT with 23503.
"""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402
import pg_regress_diff  # noqa: E402

ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = str(REPO_ROOT / "load.lisp")
TMP_BASE = "/fast/tmp" if os.path.isdir("/fast/tmp") else None


def _close_proc(proc: subprocess.Popen[bytes] | None) -> None:
    if proc is None:
        return
    try:
        proc.terminate()
        proc.wait(timeout=5)
    except Exception:
        try:
            proc.kill()
            proc.wait(timeout=3)
        except Exception:
            pass
    for stream in (proc.stdin, proc.stdout, proc.stderr):
        if stream is not None:
            try:
                stream.close()
            except Exception:
                pass


def _run_lisp(body: str, dialect: str = "pg") -> dict[str, str]:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    script = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f"(in-package #:asql.exec)\n"
        f"(let ((asql.util:*sql-dialect* {dialect_sym}))\n"
        f"{body}\n"
        f")\n"
    )
    with tempfile.NamedTemporaryFile(
        "w", suffix=".lisp", delete=False, dir=TMP_BASE
    ) as tf:
        tf.write(script)
        tf_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
            )
        kv: dict[str, str] = {}
        for line in proc.stdout.splitlines():
            if line.startswith("KV:"):
                _, k, v = line.split(":", 2)
                kv[k] = v
        return kv
    finally:
        try:
            os.unlink(tf_path)
        except OSError:
            pass


class TestPgTxReplayDeferredFkPgwire(unittest.TestCase):
    def setUp(self) -> None:
        self._tmp = tempfile.mkdtemp(prefix="asql_s280_", dir=TMP_BASE)
        self._db_path = os.path.join(self._tmp, "s280.db")
        self._proc: subprocess.Popen[bytes] | None = None
        self._port: int = 0
        self._start_server()

    def tearDown(self) -> None:
        _close_proc(self._proc)
        self._proc = None
        shutil.rmtree(self._tmp, ignore_errors=True)

    def _start_server(self) -> None:
        self._proc, self._port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), ARTERIAL_BIN, self._db_path
        )

    def _restart_server(self) -> None:
        _close_proc(self._proc)
        self._proc = None
        self._start_server()

    def _connect(self) -> pg_oracle.PgWireClient:
        return pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self._port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=10.0,
        )

    def _q(self, conn: pg_oracle.PgWireClient, sql: str) -> dict:
        return pg_regress_diff.run_query_safe(conn, sql, timeout_s=5.0)

    def test_deferred_fk_insert_before_parent_commits_and_persists(self) -> None:
        c1 = self._connect()
        c2 = self._connect()
        try:
            for sql in (
                "CREATE TABLE pktable (id INT4 PRIMARY KEY, other INT4)",
                "CREATE TABLE fktable (id INT4 PRIMARY KEY, fk INT4 REFERENCES pktable DEFERRABLE)",
                "INSERT INTO fktable VALUES (5, 10)",  # immediate violation
            ):
                res = self._q(c1, sql)
                if "5, 10" in sql:
                    self.assertEqual(res["sqlstate"], "23503")
                else:
                    self.assertIsNone(res["sqlstate"], f"{sql}: {res}")

            # foreign_key.sql:730-737 exact reproducer
            for sql in (
                "BEGIN",
                "SET CONSTRAINTS ALL DEFERRED",
                "INSERT INTO fktable VALUES (10, 15)",
                "INSERT INTO pktable VALUES (15, 0)",
                "COMMIT",
            ):
                res = self._q(c1, sql)
                self.assertIsNone(res["sqlstate"], f"{sql}: {res}")
            self.assertEqual(res["tx_status"], "I")

            # Also verify DEFERRED -> child -> parent -> IMMEDIATE -> COMMIT
            for sql in (
                "BEGIN",
                "SET CONSTRAINTS ALL DEFERRED",
                "INSERT INTO fktable VALUES (11, 16)",
                "INSERT INTO pktable VALUES (16, 0)",
                "SET CONSTRAINTS ALL IMMEDIATE",
                "COMMIT",
            ):
                res = self._q(c1, sql)
                self.assertIsNone(res["sqlstate"], f"{sql}: {res}")
            self.assertEqual(res["tx_status"], "I")

            sel = self._q(c2, "SELECT id, fk FROM fktable ORDER BY id")
            self.assertIsNone(sel["sqlstate"])
            self.assertEqual(sel["rows"], [["10", "15"], ["11", "16"]])
        finally:
            c1.close()
            c2.close()

        # Verify persisted across server restart
        self._restart_server()
        c3 = self._connect()
        try:
            sel = self._q(c3, "SELECT id, fk FROM fktable ORDER BY id")
            self.assertIsNone(sel["sqlstate"])
            self.assertEqual(sel["rows"], [["10", "15"], ["11", "16"]])
        finally:
            c3.close()

    def test_deferred_fk_violation_at_commit_rolls_back_and_leaves_clean(self) -> None:
        c1 = self._connect()
        c2 = self._connect()
        try:
            self.assertIsNone(self._q(c1, "CREATE TABLE pktable (id INT4 PRIMARY KEY, other INT4)")["sqlstate"])
            self.assertIsNone(self._q(c1, "CREATE TABLE fktable (id INT4 PRIMARY KEY, fk INT4 REFERENCES pktable DEFERRABLE)")["sqlstate"])
            self.assertIsNone(self._q(c1, "BEGIN")["sqlstate"])
            self.assertIsNone(self._q(c1, "SET CONSTRAINTS ALL DEFERRED")["sqlstate"])
            self.assertIsNone(self._q(c1, "INSERT INTO fktable VALUES (10, 99)")["sqlstate"])

            res = self._q(c1, "COMMIT")
            self.assertEqual(res["sqlstate"], "23503")
            # Existing contract (test_pg_w49_s243_ddl_core.py): failed COMMIT keeps
            # the tx open until ROLLBACK (auto-rollback tracked as follow-up).
            if res["tx_status"] == "E":
                rb = self._q(c1, "ROLLBACK")
                self.assertIsNone(rb["sqlstate"], rb)
                self.assertEqual(rb["tx_status"], "I")
            else:
                self.assertEqual(res["tx_status"], "I")

            # Sees no orphan row on either session
            sel1 = self._q(c1, "SELECT id, fk FROM fktable ORDER BY id")
            self.assertIsNone(sel1["sqlstate"], sel1)
            self.assertEqual(sel1["rows"], [])
            sel2 = self._q(c2, "SELECT id, fk FROM fktable ORDER BY id")
            self.assertIsNone(sel2["sqlstate"], sel2)
            self.assertEqual(sel2["rows"], [])
        finally:
            c1.close()
            c2.close()

        self._restart_server()
        c3 = self._connect()
        try:
            sel3 = self._q(c3, "SELECT id, fk FROM fktable ORDER BY id")
            self.assertIsNone(sel3["sqlstate"])
            self.assertEqual(sel3["rows"], [])
        finally:
            c3.close()

    def test_concurrent_parent_delete_fails_commit_with_23503(self) -> None:
        c1 = self._connect()
        c2 = self._connect()
        try:
            for sql in (
                "CREATE TABLE pktable (id INT4 PRIMARY KEY, other INT4)",
                "CREATE TABLE fktable (id INT4 PRIMARY KEY, fk INT4 REFERENCES pktable DEFERRABLE)",
                "INSERT INTO pktable VALUES (15, 0)",
            ):
                self.assertIsNone(self._q(c1, sql)["sqlstate"])

            # Session 1 starts tx and inserts child referencing pktable(15)
            self.assertIsNone(self._q(c1, "BEGIN")["sqlstate"])
            self.assertIsNone(self._q(c1, "SET CONSTRAINTS ALL DEFERRED")["sqlstate"])
            self.assertIsNone(self._q(c1, "INSERT INTO fktable VALUES (30, 15)")["sqlstate"])

            # Session 2 deletes parent row 15 and commits immediately
            del_res = self._q(c2, "DELETE FROM pktable WHERE id = 15")
            self.assertIsNone(del_res["sqlstate"], del_res)

            # Session 1 COMMIT passes locally but MUST fail at end of replay on shared!
            commit_res = self._q(c1, "COMMIT")
            self.assertEqual(commit_res["sqlstate"], "23503", commit_res)
            if commit_res["tx_status"] == "E":
                rb = self._q(c1, "ROLLBACK")
                self.assertIsNone(rb["sqlstate"], rb)
                self.assertEqual(rb["tx_status"], "I")
            else:
                self.assertEqual(commit_res["tx_status"], "I", commit_res)

            # Neither session sees an orphan row in fktable
            self.assertEqual(self._q(c1, "SELECT id, fk FROM fktable")["rows"], [])
            self.assertEqual(self._q(c2, "SELECT id, fk FROM fktable")["rows"], [])
            self.assertEqual(self._q(c2, "SELECT id FROM pktable")["rows"], [])
        finally:
            c1.close()
            c2.close()

    def test_restrict_fk_still_checked_immediately(self) -> None:
        c1 = self._connect()
        try:
            for sql in (
                "CREATE TABLE p_res (id INT4 PRIMARY KEY)",
                "CREATE TABLE c_res (id INT4 PRIMARY KEY, pid INT4 REFERENCES p_res ON DELETE RESTRICT)",
                "INSERT INTO p_res VALUES (1)",
                "INSERT INTO c_res VALUES (10, 1)",
                "BEGIN",
                "SET CONSTRAINTS ALL DEFERRED",
            ):
                self.assertIsNone(self._q(c1, sql)["sqlstate"], sql)

            del_res = self._q(c1, "DELETE FROM p_res WHERE id = 1")
            self.assertEqual(del_res["sqlstate"], "23503", del_res)
            self.assertEqual(del_res["tx_status"], "E", del_res)
            self.assertIsNone(self._q(c1, "ROLLBACK")["sqlstate"])
            self.assertEqual(self._q(c1, "SELECT id FROM p_res")["rows"], [["1"]])
        finally:
            c1.close()


class TestPgTxReplayDeferredFkUnit(unittest.TestCase):
    def test_shared_flags_restored_on_success_and_errors(self) -> None:
        body = r"""
(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))
         (mk-sess (shared)
           (let ((s (%make-asql-db :path ":memory:" :shared shared
                                   :tables (asql-db-tables shared)
                                   :indexes (asql-db-indexes shared)
                                   :foreign-keys (asql-db-foreign-keys shared))))
             s))
         (ex (db sql) (exec-statement db (p1 sql) nil)))
  ;; Case A: Success path restores nil/nil flags on shared
  (let* ((shared (open-db ":memory:"))
         (sess (mk-sess shared)))
    (ex shared "CREATE TABLE p (id INT4 PRIMARY KEY)")
    (ex shared "CREATE TABLE c (id INT4 PRIMARY KEY, pid INT4 REFERENCES p DEFERRABLE)")
    (ex sess "BEGIN")
    (ex sess "SET CONSTRAINTS ALL DEFERRED")
    (ex sess "INSERT INTO c VALUES (1, 42)")
    (ex sess "INSERT INTO p VALUES (42)")
    (tx-replay-into-shared sess shared nil t)
    (format t "KV:ok_defer:~A~%" (asql-db-defer-fk-all shared))
    (format t "KV:ok_pend:~A~%" (asql-db-deferred-fk-pending shared))
    (format t "KV:ok_rows:~A~%" (exec-result-rows (ex shared "SELECT id, pid FROM c")))

    ;; Case B: Mid-replay error (23505) restores sentinel T/T flags cleanly
    (let ((sess2 (mk-sess shared)))
      (ex sess2 "BEGIN")
      (ex sess2 "SET CONSTRAINTS ALL DEFERRED")
      (ex sess2 "INSERT INTO c VALUES (2, 42)")
      ;; Simulate concurrent commit of p(42) by appending duplicate INSERT into txlog
      (push (list (p1 "INSERT INTO p VALUES (42)") nil nil) (asql-db-txlog sess2))
      (setf (asql-db-defer-fk-all shared) t
            (asql-db-deferred-fk-pending shared) t)
      (let ((got-err nil))
        (handler-case (tx-replay-into-shared sess2 shared nil t)
          (sql-runtime-error (e) (setq got-err (asql-error-code e))))
        (format t "KV:dup_err:~A~%" got-err)
        (format t "KV:dup_defer:~A~%" (asql-db-defer-fk-all shared))
        (format t "KV:dup_pend:~A~%" (asql-db-deferred-fk-pending shared))
        (setf (asql-db-defer-fk-all shared) nil
              (asql-db-deferred-fk-pending shared) nil)
        (format t "KV:dup_rows:~A~%" (length (exec-result-rows (ex shared "SELECT id FROM c"))))))

    ;; Case C: End-of-replay fk-deferred-commit failure (23503) restores nil/nil and leaves no orphan
    (let ((sess3 (mk-sess shared)))
      (ex sess3 "BEGIN")
      (ex sess3 "SET CONSTRAINTS ALL DEFERRED")
      (ex sess3 "INSERT INTO c VALUES (3, 999)")
      (let ((got-err nil))
        (handler-case (tx-replay-into-shared sess3 shared nil t)
          (sql-runtime-error (e) (setq got-err (asql-error-code e))))
        (format t "KV:fk_err:~A~%" got-err)
        (format t "KV:fk_defer:~A~%" (asql-db-defer-fk-all shared))
        (format t "KV:fk_pend:~A~%" (asql-db-deferred-fk-pending shared))
        (format t "KV:fk_rows:~A~%" (length (exec-result-rows (ex shared "SELECT id FROM c")))))))

  ;; Case D: RESTRICT still fails immediately inside tx-replay-into-shared even with defer-fk-p=T
  (let* ((shared (open-db ":memory:"))
         (sess (mk-sess shared)))
    (ex shared "CREATE TABLE pr (id INT4 PRIMARY KEY)")
    (ex shared "CREATE TABLE cr (id INT4 PRIMARY KEY, pid INT4 REFERENCES pr ON DELETE RESTRICT)")
    (ex shared "INSERT INTO pr VALUES (1)")
    (ex shared "INSERT INTO cr VALUES (10, 1)")
    (ex sess "BEGIN")
    ;; Force a DELETE FROM pr into sess's txlog to verify replay-time RESTRICT stays immediate
    (push (list (p1 "DELETE FROM pr WHERE id = 1") nil nil) (asql-db-txlog sess))
    (let ((got-err nil))
      (handler-case (tx-replay-into-shared sess shared nil t)
        (sql-runtime-error (e) (setq got-err (asql-error-code e))))
      (format t "KV:res_err:~A~%" got-err)
      (format t "KV:res_defer:~A~%" (asql-db-defer-fk-all shared))
      (format t "KV:res_pend:~A~%" (asql-db-deferred-fk-pending shared))
      (format t "KV:res_rows:~A~%" (length (exec-result-rows (ex shared "SELECT id FROM pr")))))))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["ok_defer"], "NIL")
        self.assertEqual(kv["ok_pend"], "NIL")
        self.assertEqual(kv["ok_rows"], "((1 42))")

        self.assertEqual(kv["dup_err"], "23505")
        self.assertEqual(kv["dup_defer"], "T")
        self.assertEqual(kv["dup_pend"], "T")
        self.assertEqual(kv["dup_rows"], "1")

        self.assertEqual(kv["fk_err"], "23503")
        self.assertEqual(kv["fk_defer"], "NIL")
        self.assertEqual(kv["fk_pend"], "NIL")
        self.assertEqual(kv["fk_rows"], "1")

        self.assertEqual(kv["res_err"], "23503")
        self.assertEqual(kv["res_defer"], "NIL")
        self.assertEqual(kv["res_pend"], "NIL")
        self.assertEqual(kv["res_rows"], "1")

    def test_sqlite_dialect_failed_commit_keeps_tx_open(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  (execute-sql db "PRAGMA foreign_keys = ON" nil)
  (execute-sql db "CREATE TABLE p (id INTEGER PRIMARY KEY)" nil)
  (execute-sql db "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p DEFERRABLE INITIALLY DEFERRED)" nil)
  (execute-sql db "BEGIN" nil)
  (execute-sql db "INSERT INTO c VALUES (1, 999)" nil)
  (let ((got-err nil))
    (handler-case (execute-sql db "COMMIT" nil)
      (sql-runtime-error (e) (setq got-err (asql-error-code e))))
    (format t "KV:err:~A~%" got-err)
    (format t "KV:tx_active:~A~%" (asql-db-tx-active db))
    (format t "KV:pend:~A~%" (asql-db-deferred-fk-pending db))))
"""
        kv = _run_lisp(body, dialect="sqlite")
        self.assertEqual(kv["err"], "23503")
        self.assertEqual(kv["tx_active"], "T")
        self.assertEqual(kv["pend"], "T")


if __name__ == "__main__":
    unittest.main()
