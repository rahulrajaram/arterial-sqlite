#!/usr/bin/env python3
"""Wave 62 S290 tests: PG no-op COMMIT/END/ROLLBACK outside TX and
deferrable UNIQUE handling in tx-replay-into-shared.
"""

from __future__ import annotations

import os
import pathlib
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = str(REPO_ROOT / "load.lisp")
TMP_BASE = "/fast/tmp" if os.path.isdir("/fast/tmp") else None


def _run_lisp(body: str, dialect: str = "pg") -> dict[str, str]:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    env["PATH"] = f"{bin_dir}:{env.get('PATH', '')}"
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    script = f"""(load "{LOAD_LISP}")
(in-package #:asql.exec)
(let ((asql.util:*sql-dialect* {dialect_sym}))
{body}
)
"""
    with tempfile.NamedTemporaryFile(
        "w", suffix=".lisp", delete=False, dir=TMP_BASE
    ) as tf:
        tf.write(script)
        script_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, "run", script_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
    finally:
        try:
            os.unlink(script_path)
        except OSError:
            pass
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    kv: dict[str, str] = {}
    for line in proc.stdout.splitlines():
        if line.startswith("KV:"):
            _, key, val = line.split(":", 2)
            kv[key] = val
    return kv


class TestPgCommitRollbackNoop(unittest.TestCase):
    def test_pg_noop_commit_end_rollback_outside_tx(self) -> None:
        body = r"""
(labels ((ex (db sql)
           (handler-case
               (let ((r (execute-sql db sql nil)))
                 (values "OK" (exec-result-tag r)))
             (sql-runtime-error (e)
               (values (asql-error-code e) (asql-error-message e))))))
  (let ((db (open-db ":memory:")))
    ;; Plain COMMIT, END, ROLLBACK outside TX succeed as no-ops in PG mode.
    (multiple-value-bind (st tag) (ex db "COMMIT")
      (format t "KV:commit_st:~A~%" st)
      (format t "KV:commit_tag:~A~%" tag))
    (multiple-value-bind (st tag) (ex db "END")
      (format t "KV:end_st:~A~%" st)
      (format t "KV:end_tag:~A~%" tag))
    (multiple-value-bind (st tag) (ex db "ROLLBACK")
      (format t "KV:rb_st:~A~%" st)
      (format t "KV:rb_tag:~A~%" tag))
    (multiple-value-bind (st tag) (ex db "ROLLBACK")
      (format t "KV:rb2_st:~A~%" st)
      (format t "KV:rb2_tag:~A~%" tag))
    (format t "KV:tx_after_noop:~A~%" (asql-db-tx-active db))

    ;; Stale deferred flags are cleared on no-op COMMIT and ROLLBACK.
    (setf (asql-db-deferred-fk-pending db) t
          (asql-db-defer-fk-all db) t)
    (%mark-unique-deferred-pending db)
    (ex db "COMMIT")
    (format t "KV:c_fk_pend:~A~%" (asql-db-deferred-fk-pending db))
    (format t "KV:c_defer_all:~A~%" (asql-db-defer-fk-all db))
    (format t "KV:c_uq_pend:~A~%" (%unique-deferred-pending-p db))

    (setf (asql-db-deferred-fk-pending db) t
          (asql-db-defer-fk-all db) t)
    (%mark-unique-deferred-pending db)
    (ex db "ROLLBACK")
    (format t "KV:r_fk_pend:~A~%" (asql-db-deferred-fk-pending db))
    (format t "KV:r_defer_all:~A~%" (asql-db-defer-fk-all db))
    (format t "KV:r_uq_pend:~A~%" (%unique-deferred-pending-p db))

    ;; Normal BEGIN/COMMIT and BEGIN/ROLLBACK continue to work afterwards.
    (ex db "CREATE TABLE t_noop (id INT PRIMARY KEY)")
    (ex db "BEGIN")
    (ex db "INSERT INTO t_noop VALUES (1)")
    (multiple-value-bind (st tag) (ex db "COMMIT")
      (format t "KV:real_c_st:~A~%" st)
      (format t "KV:real_c_tag:~A~%" tag))
    (format t "KV:after_c:~A~%" (exec-result-rows (execute-sql db "SELECT id FROM t_noop" nil)))

    (ex db "BEGIN")
    (ex db "INSERT INTO t_noop VALUES (2)")
    (multiple-value-bind (st tag) (ex db "ROLLBACK")
      (format t "KV:real_r_st:~A~%" st)
      (format t "KV:real_r_tag:~A~%" tag))
    (format t "KV:after_r:~A~%" (exec-result-rows (execute-sql db "SELECT id FROM t_noop" nil)))
    (format t "KV:tx_final:~A~%" (asql-db-tx-active db))))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["commit_st"], "OK")
        self.assertEqual(kv["commit_tag"], "COMMIT")
        self.assertEqual(kv["end_st"], "OK")
        self.assertEqual(kv["end_tag"], "COMMIT")
        self.assertEqual(kv["rb_st"], "OK")
        self.assertEqual(kv["rb_tag"], "ROLLBACK")
        self.assertEqual(kv["rb2_st"], "OK")
        self.assertEqual(kv["rb2_tag"], "ROLLBACK")
        self.assertEqual(kv["tx_after_noop"], "NIL")

        for prefix in ("c", "r"):
            self.assertEqual(kv[f"{prefix}_fk_pend"], "NIL")
            self.assertEqual(kv[f"{prefix}_defer_all"], "NIL")
            self.assertEqual(kv[f"{prefix}_uq_pend"], "NIL")

        self.assertEqual(kv["real_c_st"], "OK")
        self.assertEqual(kv["real_c_tag"], "COMMIT")
        self.assertEqual(kv["after_c"], "((1))")
        self.assertEqual(kv["real_r_st"], "OK")
        self.assertEqual(kv["real_r_tag"], "ROLLBACK")
        self.assertEqual(kv["after_r"], "((1))")
        self.assertEqual(kv["tx_final"], "NIL")

    def test_pgwire_session_noop_outside_tx(self) -> None:
        body = r"""
(let* ((db (open-db ":memory:"))
       (sess (asql.pgwire:make-pg-session db)))
  (dolist (pair '(("COMMIT" . "c") ("END" . "e") ("ROLLBACK" . "r")))
    (handler-case
        (let ((res (asql.pgwire::pg-exec-sql-for-session sess (car pair))))
          (format t "KV:~A_st:OK~%" (cdr pair))
          (format t "KV:~A_tag:~A~%" (cdr pair) (exec-result-tag res))
          (format t "KV:~A_tx:~A~%" (cdr pair) (asql.pgwire::pg-tx-status-char sess)))
      (error (e)
        (format t "KV:~A_st:ERR~%" (cdr pair))
        (format t "KV:~A_msg:~A~%" (cdr pair) e)))))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["c_st"], "OK")
        self.assertEqual(kv["c_tag"], "COMMIT")
        self.assertEqual(kv["c_tx"], "I")
        self.assertEqual(kv["e_st"], "OK")
        self.assertEqual(kv["e_tag"], "COMMIT")
        self.assertEqual(kv["e_tx"], "I")
        self.assertEqual(kv["r_st"], "OK")
        self.assertEqual(kv["r_tag"], "ROLLBACK")
        self.assertEqual(kv["r_tx"], "I")

    def test_sqlite_still_raises_25p01_outside_tx(self) -> None:
        body = r"""
(labels ((ex (db sql)
           (handler-case
               (progn (execute-sql db sql nil) "OK")
             (sql-runtime-error (e) (asql-error-code e)))))
  (let ((db (open-db ":memory:")))
    (format t "KV:commit:~A~%" (ex db "COMMIT"))
    (format t "KV:rollback:~A~%" (ex db "ROLLBACK"))))
"""
        kv = _run_lisp(body, dialect="sqlite")
        self.assertEqual(kv["commit"], "25P01")
        self.assertEqual(kv["rollback"], "25P01")


class TestPgTxReplayDeferredUnique(unittest.TestCase):
    def test_replay_deferrable_unique_swap_and_conflict(self) -> None:
        body = r"""
(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))
         (mk-sess (shared)
           (%make-asql-db :path ":memory:" :shared shared
                          :tables (asql-db-tables shared)
                          :indexes (asql-db-indexes shared)
                          :foreign-keys (asql-db-foreign-keys shared)))
         (ex (db sql) (exec-statement db (p1 sql) nil)))
    ;; Case A: INITIALLY DEFERRED UNIQUE swap via exec-commit (unique-pending captured before clear)
  (let* ((shared (open-db ":memory:"))
         (sess (mk-sess shared)))
    (ex shared "CREATE TABLE u_swap (id INT PRIMARY KEY, k INT UNIQUE)")
    (%unique-deferrable-register shared (find-table shared "u_swap") '(1)
                                 :name "u_swap_k_key" :deferrable t :initially-deferred t)
    (ex shared "INSERT INTO u_swap VALUES (1, 10), (2, 20)")
    (ex sess "BEGIN")
    ;; Mirror table deferrable metadata on sess just as CREATE TABLE on session would
    (%unique-deferrable-register sess (find-table sess "u_swap") '(1)
                                 :name "u_swap_k_key" :deferrable t :initially-deferred t)
    (ex sess "UPDATE u_swap SET k = 20 WHERE id = 1")
    (ex sess "UPDATE u_swap SET k = 10 WHERE id = 2")
    (format t "KV:a_pend_before:~A~%" (%unique-deferred-pending-p sess))
    (ex sess "COMMIT")
    (format t "KV:a_rows:~A~%" (exec-result-rows (ex shared "SELECT id, k FROM u_swap ORDER BY id")))
    (format t "KV:a_shared_tx:~A~%" (asql-db-tx-active shared))
    (format t "KV:a_shared_defer:~A~%" (asql-db-defer-fk-all shared))
    (format t "KV:a_shared_fk_p:~A~%" (asql-db-deferred-fk-pending shared))
    (format t "KV:a_shared_uq_p:~A~%" (%unique-deferred-pending-p shared))
    (format t "KV:a_sess_tx:~A~%" (asql-db-tx-active sess)))

  ;; Case B: Concurrent commit causes unresolved deferred UNIQUE violation at end of replay -> 23505 + rollback
  (let* ((shared (open-db ":memory:"))
         (sess (mk-sess shared)))
    (ex shared "CREATE TABLE u_conf (id INT PRIMARY KEY, k INT UNIQUE)")
    (%unique-deferrable-register shared (find-table shared "u_conf") '(1)
                                 :name "u_conf_k_key" :deferrable t :initially-deferred t)
    (ex shared "INSERT INTO u_conf VALUES (1, 10)")
    (ex sess "BEGIN")
    (%unique-deferrable-register sess (find-table sess "u_conf") '(1)
                                 :name "u_conf_k_key" :deferrable t :initially-deferred t)
    (ex sess "INSERT INTO u_conf VALUES (2, 20)")
    ;; Concurrent writer commits k=20 on shared before sess commits
    (ex shared "INSERT INTO u_conf VALUES (3, 20)")
    ;; Put sentinel flags on shared to verify unwind-protect restores them
    (setf (asql-db-defer-fk-all shared) t
          (asql-db-deferred-fk-pending shared) t)
    (%mark-unique-deferred-pending shared)
    (let ((got-err nil))
      (handler-case (ex sess "COMMIT")
        (sql-runtime-error (e) (setq got-err (asql-error-code e))))
      (format t "KV:b_err:~A~%" got-err)
      (format t "KV:b_rows:~A~%" (exec-result-rows (ex shared "SELECT id, k FROM u_conf ORDER BY id")))
      (format t "KV:b_sess_tx:~A~%" (asql-db-tx-active sess))
      (format t "KV:b_sess_uq_p:~A~%" (%unique-deferred-pending-p sess))
      (format t "KV:b_shared_tx:~A~%" (asql-db-tx-active shared))
      (format t "KV:b_shared_defer:~A~%" (asql-db-defer-fk-all shared))
      (format t "KV:b_shared_fk_p:~A~%" (asql-db-deferred-fk-pending shared))
      (format t "KV:b_shared_uq_p:~A~%" (%unique-deferred-pending-p shared))))

  ;; Case C: SET CONSTRAINTS ALL DEFERRED replayed in tx-replay-into-shared for INITIALLY IMMEDIATE UNIQUE
  (let* ((shared (open-db ":memory:"))
         (sess (mk-sess shared)))
    (ex shared "CREATE TABLE u_sc (id INT PRIMARY KEY, k INT UNIQUE)")
    (%unique-deferrable-register shared (find-table shared "u_sc") '(1)
                                 :name "u_sc_k_key" :deferrable t :initially-deferred nil)
    (ex shared "INSERT INTO u_sc VALUES (1, 10), (2, 20)")
    (ex sess "BEGIN")
    (%unique-deferrable-register sess (find-table sess "u_sc") '(1)
                                 :name "u_sc_k_key" :deferrable t :initially-deferred nil)
    (ex sess "SET CONSTRAINTS ALL DEFERRED")
    (ex sess "UPDATE u_sc SET k = 20 WHERE id = 1")
    (ex sess "UPDATE u_sc SET k = 10 WHERE id = 2")
    (tx-replay-into-shared sess shared nil nil)
    (format t "KV:c_rows:~A~%" (exec-result-rows (ex shared "SELECT id, k FROM u_sc ORDER BY id")))
    (format t "KV:c_shared_tx:~A~%" (asql-db-tx-active shared))
    (format t "KV:c_shared_sc:~A~%" (and (fboundp '%deferred-constraint-mode)
                                         (funcall '%deferred-constraint-mode shared nil)))
    (format t "KV:c_shared_uq_p:~A~%" (%unique-deferred-pending-p shared)))

  ;; Case D: Non-deferrable UNIQUE still fails immediately with 23505 during replay
  (let* ((shared (open-db ":memory:"))
         (sess (mk-sess shared)))
    (ex shared "CREATE TABLE u_imm (id INT PRIMARY KEY, k INT UNIQUE)")
    (ex shared "INSERT INTO u_imm VALUES (1, 10), (2, 20)")
    (ex sess "BEGIN")
    (push (list (p1 "UPDATE u_imm SET k = 10 WHERE id = 2") nil nil) (asql-db-txlog sess))
    (push (list (p1 "UPDATE u_imm SET k = 20 WHERE id = 1") nil nil) (asql-db-txlog sess))
    (let ((got-err nil))
      (handler-case (tx-replay-into-shared sess shared nil t)
        (sql-runtime-error (e) (setq got-err (asql-error-code e))))
      (format t "KV:d_err:~A~%" got-err)
      (format t "KV:d_rows:~A~%" (exec-result-rows (ex shared "SELECT id, k FROM u_imm ORDER BY id")))
      (format t "KV:d_shared_tx:~A~%" (asql-db-tx-active shared))))

  ;; Case E: Named SET CONSTRAINTS <name> DEFERRED propagated to shared during exec-commit replay
  (let* ((shared (open-db ":memory:"))
         (sess (mk-sess shared)))
    (ex shared "CREATE TABLE u_named (id INT PRIMARY KEY, k INT UNIQUE)")
    (%unique-deferrable-register shared (find-table shared "u_named") '(1)
                                 :name "u_named_k_key" :deferrable t :initially-deferred nil)
    (ex shared "INSERT INTO u_named VALUES (1, 10), (2, 20)")
    (ex sess "BEGIN")
    (%unique-deferrable-register sess (find-table sess "u_named") '(1)
                                 :name "u_named_k_key" :deferrable t :initially-deferred nil)
    (let ((st (or (gethash sess *db-deferred-constraints*)
                  (setf (gethash sess *db-deferred-constraints*)
                        (make-deferred-constraints-state)))))
      (let ((ht (or (deferred-constraints-state-modes st)
                    (setf (deferred-constraints-state-modes st)
                          (make-hash-table :test 'equal)))))
        (setf (gethash (cons (%table-constraint-key sess (find-table sess "u_named"))
                             "u_named_k_key")
                       ht)
              :deferred)))
    (ex sess "UPDATE u_named SET k = 20 WHERE id = 1")
    (ex sess "UPDATE u_named SET k = 10 WHERE id = 2")
    (ex sess "COMMIT")
    (format t "KV:e_rows:~A~%" (exec-result-rows (ex shared "SELECT id, k FROM u_named ORDER BY id")))
    (format t "KV:e_shared_tx:~A~%" (asql-db-tx-active shared))
    (format t "KV:e_shared_sc:~A~%" (nth-value 1 (gethash shared *db-deferred-constraints*)))
    (format t "KV:e_shared_uq_p:~A~%" (%unique-deferred-pending-p shared)))

  ;; Case F: INITIALLY DEFERRED UNIQUE -> temp dup -> resolve -> SET CONSTRAINTS ALL IMMEDIATE -> COMMIT succeeds
  (let* ((shared (open-db ":memory:"))
         (sess (mk-sess shared)))
    (ex shared "CREATE TABLE u_imm_after (id INT PRIMARY KEY, k INT UNIQUE)")
    (%unique-deferrable-register shared (find-table shared "u_imm_after") '(1)
                                 :name "u_imm_after_k_key" :deferrable t :initially-deferred t)
    (ex shared "INSERT INTO u_imm_after VALUES (1, 10), (2, 20)")
    (ex sess "BEGIN")
    (%unique-deferrable-register sess (find-table sess "u_imm_after") '(1)
                                 :name "u_imm_after_k_key" :deferrable t :initially-deferred t)
    (ex sess "UPDATE u_imm_after SET k = 20 WHERE id = 1")
    (ex sess "UPDATE u_imm_after SET k = 10 WHERE id = 2")
    (ex sess "SET CONSTRAINTS ALL IMMEDIATE")
    (ex sess "COMMIT")
    (format t "KV:f_rows:~A~%" (exec-result-rows (ex shared "SELECT id, k FROM u_imm_after ORDER BY id")))
    (format t "KV:f_shared_tx:~A~%" (asql-db-tx-active shared))
    (format t "KV:f_shared_sc:~A~%" (nth-value 1 (gethash shared *db-deferred-constraints*)))
    (format t "KV:f_shared_uq_p:~A~%" (%unique-deferred-pending-p shared)))

  ;; Case G: Negative control — same final IMMEDIATE mode on sess, but concurrent conflict at replay end -> 23505 rollback
  (let* ((shared (open-db ":memory:"))
         (sess (mk-sess shared)))
    (ex shared "CREATE TABLE u_imm_conf (id INT PRIMARY KEY, k INT UNIQUE)")
    (%unique-deferrable-register shared (find-table shared "u_imm_conf") '(1)
                                 :name "u_imm_conf_k_key" :deferrable t :initially-deferred t)
    (ex shared "INSERT INTO u_imm_conf VALUES (1, 10), (2, 20)")
    (ex sess "BEGIN")
    (%unique-deferrable-register sess (find-table sess "u_imm_conf") '(1)
                                 :name "u_imm_conf_k_key" :deferrable t :initially-deferred t)
    (ex sess "INSERT INTO u_imm_conf VALUES (3, 30)")
    (ex sess "SET CONSTRAINTS ALL IMMEDIATE")
    ;; Concurrent writer commits k=30 before sess commits
    (ex shared "INSERT INTO u_imm_conf VALUES (4, 30)")
    (let ((got-err nil))
      (handler-case (ex sess "COMMIT")
        (sql-runtime-error (e) (setq got-err (asql-error-code e))))
      (format t "KV:g_err:~A~%" got-err)
      (format t "KV:g_rows:~A~%" (exec-result-rows (ex shared "SELECT id, k FROM u_imm_conf ORDER BY id")))
      (format t "KV:g_sess_tx:~A~%" (asql-db-tx-active sess))
      (format t "KV:g_shared_tx:~A~%" (asql-db-tx-active shared))
      (format t "KV:g_shared_sc:~A~%" (nth-value 1 (gethash shared *db-deferred-constraints*)))
      (format t "KV:g_shared_uq_p:~A~%" (%unique-deferred-pending-p shared)))))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["a_pend_before"], "T")
        self.assertEqual(kv["a_rows"], "((1 20) (2 10))")
        self.assertEqual(kv["a_shared_tx"], "NIL")
        self.assertEqual(kv["a_shared_defer"], "NIL")
        self.assertEqual(kv["a_shared_fk_p"], "NIL")
        self.assertEqual(kv["a_shared_uq_p"], "NIL")
        self.assertEqual(kv["a_sess_tx"], "NIL")

        self.assertEqual(kv["b_err"], "23505")
        self.assertEqual(kv["b_rows"], "((1 10) (3 20))")
        self.assertEqual(kv["b_sess_tx"], "NIL")
        self.assertEqual(kv["b_sess_uq_p"], "NIL")
        self.assertEqual(kv["b_shared_tx"], "NIL")
        self.assertEqual(kv["b_shared_defer"], "T")
        self.assertEqual(kv["b_shared_fk_p"], "T")
        self.assertEqual(kv["b_shared_uq_p"], "T")

        self.assertEqual(kv["c_rows"], "((1 20) (2 10))")
        self.assertEqual(kv["c_shared_tx"], "NIL")
        self.assertEqual(kv["c_shared_sc"], "NIL")
        self.assertEqual(kv["c_shared_uq_p"], "NIL")

        self.assertEqual(kv["d_err"], "23505")
        self.assertEqual(kv["d_rows"], "((1 10) (2 20))")
        self.assertEqual(kv["d_shared_tx"], "NIL")

        self.assertEqual(kv["e_rows"], "((1 20) (2 10))")
        self.assertEqual(kv["e_shared_tx"], "NIL")
        self.assertEqual(kv["e_shared_sc"], "NIL")
        self.assertEqual(kv["e_shared_uq_p"], "NIL")

        self.assertEqual(kv["f_rows"], "((1 20) (2 10))")
        self.assertEqual(kv["f_shared_tx"], "NIL")
        self.assertEqual(kv["f_shared_sc"], "NIL")
        self.assertEqual(kv["f_shared_uq_p"], "NIL")

        self.assertEqual(kv["g_err"], "23505")
        self.assertEqual(kv["g_rows"], "((1 10) (2 20) (4 30))")
        self.assertEqual(kv["g_sess_tx"], "NIL")
        self.assertEqual(kv["g_shared_tx"], "NIL")
        self.assertEqual(kv["g_shared_sc"], "NIL")
        self.assertEqual(kv["g_shared_uq_p"], "NIL")


if __name__ == "__main__":
    unittest.main()
