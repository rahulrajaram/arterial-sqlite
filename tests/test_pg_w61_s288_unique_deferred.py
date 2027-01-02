#!/usr/bin/env python3
"""Wave 61 S288 tests: deferrable UNIQUE / PRIMARY KEY runtime checking.

Tests the agreed S287 <-> S288 contract by stubbing
`pg-unique-constraint-deferrable-info` in Lisp (until S287 merges into the
same branch) and exercising:
  - INSERT path (insert-append-rows-fast) for single-row, multi-row batch,
    single-column UNIQUE, composite UNIQUE, PRIMARY KEY, and TEMP tables.
  - UPDATE path (validate-row-set) for deferred duplicate detection and
    resolution before COMMIT.
  - SET CONSTRAINTS named / ALL DEFERRED and IMMEDIATE modes (including
    fk-deferred-commit calling unique-deferred-commit even when
    asql-db-deferred-fk-pending is NIL).
  - DEFERRABLE INITIALLY DEFERRED default behavior inside TX.
  - Non-deferrable UNIQUE staying immediate (23505).
  - Outside-TX inserts staying immediate (23505).
  - SQLite dialect never deferring UNIQUE.
  - Mixed deferred + immediate constraint / CHECK failure not leaking pending.
  - unique-deferred-commit preserving pending on 23505 and clearing on pass;
    unique-deferred-clear clearing pending explicitly.
  - ON CONFLICT / OR IGNORE / OR REPLACE staying immediate.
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

STUB_HELPER = r"""
(defvar *s288-info-map* (make-hash-table :test 'equal))

(defun pg-unique-constraint-deferrable-info (db tbl col-idxs)
  (declare (ignore db))
  (gethash (cons (asql-table-name tbl) col-idxs) *s288-info-map*))

(defun s288-reg (tname col-idxs cname deferrable-p init-deferred-p)
  (setf (gethash (cons tname col-idxs) *s288-info-map*)
        (list :name cname
              :deferrable deferrable-p
              :initially-deferred init-deferred-p)))

(defun s288-set-mode (db tname cname mode)
  (let ((st (or (gethash db *db-deferred-constraints*)
                (setf (gethash db *db-deferred-constraints*)
                      (make-deferred-constraints-state)))))
    (let ((ht (or (deferred-constraints-state-modes st)
                  (setf (deferred-constraints-state-modes st)
                        (make-hash-table :test 'equal)))))
      (setf (gethash (cons tname cname) ht) mode))))

(defun s288-set-all-mode (db mode)
  (let ((st (or (gethash db *db-deferred-constraints*)
                (setf (gethash db *db-deferred-constraints*)
                      (make-deferred-constraints-state)))))
    (setf (deferred-constraints-state-all-mode st) mode)
    (when (deferred-constraints-state-modes st)
      (clrhash (deferred-constraints-state-modes st)))))

(defun s288-exec (db sql)
  (exec-statement db (first (asql.sql:parse-sql-all sql)) nil))

(defun s288-catch (fn)
  (handler-case
      (progn (funcall fn) (values "OK" nil))
    (sql-runtime-error (e)
      (values (asql-error-code e) (asql-error-message e)))))
"""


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
        f"{STUB_HELPER}\n"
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


class TestUniqueDeferred(unittest.TestCase):
    def test_set_constraints_deferred_insert_delete_commit_ok(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  (s288-exec db "CREATE TABLE unique_tbl (i INT4 UNIQUE, t TEXT)")
  (s288-exec db "INSERT INTO unique_tbl VALUES (3, 'tree')")
  (s288-reg "unique_tbl" '(0) "unique_tbl_i_key" t nil)
  (s288-exec db "BEGIN")
  (s288-set-mode db "unique_tbl" "unique_tbl_i_key" :deferred)
  (multiple-value-bind (c1 m1)
      (s288-catch (lambda () (s288-exec db "INSERT INTO unique_tbl VALUES (3, 'three')")))
    (declare (ignore m1))
    (format t "KV:ins:~A~%" c1))
  (format t "KV:pend_mid:~A~%" (%unique-deferred-pending-p db))
  (format t "KV:fk_pend:~A~%" (asql-db-deferred-fk-pending db))
  (s288-exec db "DELETE FROM unique_tbl WHERE t = 'tree'")
  (multiple-value-bind (c2 m2)
      (s288-catch (lambda () (s288-exec db "COMMIT")))
    (declare (ignore m2))
    (format t "KV:commit:~A~%" c2))
  (format t "KV:pend_after:~A~%" (%unique-deferred-pending-p db))
  (format t "KV:rows:~S~%" (exec-result-rows (s288-exec db "SELECT i, t FROM unique_tbl"))))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["ins"], "OK")
        self.assertEqual(kv["pend_mid"], "T")
        self.assertEqual(kv["fk_pend"], "NIL")
        self.assertEqual(kv["commit"], "OK")
        self.assertEqual(kv["pend_after"], "NIL")
        self.assertEqual(kv["rows"], '((3 "three"))')

    def test_set_constraints_deferred_unresolved_fails_at_commit(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  (s288-exec db "CREATE TABLE unique_tbl (i INT4 UNIQUE, t TEXT)")
  (s288-exec db "INSERT INTO unique_tbl VALUES (3, 'tree')")
  (s288-reg "unique_tbl" '(0) "unique_tbl_i_key" t nil)
  (s288-exec db "BEGIN")
  (s288-set-all-mode db :deferred)
  (multiple-value-bind (c1 m1)
      (s288-catch (lambda () (s288-exec db "INSERT INTO unique_tbl VALUES (3, 'three')")))
    (declare (ignore m1))
    (format t "KV:ins:~A~%" c1))
  ;; Direct unique-deferred-commit must fail with 23505 AND keep pending flag T
  (multiple-value-bind (cu mu)
      (s288-catch (lambda () (unique-deferred-commit db)))
    (format t "KV:udc:~A~%" cu)
    (format t "KV:udc_msg:~A~%" mu))
  (format t "KV:pend_after_fail:~A~%" (%unique-deferred-pending-p db))
  ;; COMMIT also fails with 23505 and auto-rolls back in PG dialect
  (multiple-value-bind (c2 m2)
      (s288-catch (lambda () (s288-exec db "COMMIT")))
    (format t "KV:commit:~A~%" c2)
    (format t "KV:commit_msg:~A~%" m2))
  (unique-deferred-clear db)
  (format t "KV:pend_cleared:~A~%" (%unique-deferred-pending-p db))
  (format t "KV:rows:~S~%" (exec-result-rows (s288-exec db "SELECT i, t FROM unique_tbl"))))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["ins"], "OK")
        self.assertEqual(kv["udc"], "23505")
        self.assertIn("UNIQUE constraint failed: unique_tbl.i", kv["udc_msg"])
        self.assertEqual(kv["pend_after_fail"], "T")
        self.assertEqual(kv["commit"], "23505")
        self.assertIn("UNIQUE constraint failed: unique_tbl.i", kv["commit_msg"])
        self.assertEqual(kv["pend_cleared"], "NIL")
        self.assertEqual(kv["rows"], '((3 "tree"))')

    def test_initially_deferred_and_immediate_override(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  (s288-exec db "CREATE TABLE ut (i INT4 UNIQUE, t TEXT)")
  (s288-exec db "INSERT INTO ut VALUES (3, 'tree')")
  (s288-reg "ut" '(0) "ut_i_key" t t)
  ;; Case 1: INITIALLY DEFERRED allows dup mid-TX, fails at COMMIT
  (s288-exec db "BEGIN")
  (format t "KV:c1_ins:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO ut VALUES (3, 'three')"))))
  (format t "KV:c1_commit:~A~%"
          (s288-catch (lambda () (s288-exec db "COMMIT"))))
  (unique-deferred-clear db)
  ;; Case 2: INITIALLY DEFERRED resolved before COMMIT succeeds
  (s288-exec db "BEGIN")
  (s288-exec db "INSERT INTO ut VALUES (3, 'three')")
  (s288-exec db "DELETE FROM ut WHERE t = 'tree'")
  (format t "KV:c2_commit:~A~%"
          (s288-catch (lambda () (s288-exec db "COMMIT"))))
  ;; Case 3: SET CONSTRAINTS named IMMEDIATE overrides INITIALLY DEFERRED
  (s288-exec db "BEGIN")
  (s288-set-mode db "ut" "ut_i_key" :immediate)
  (format t "KV:c3_ins:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO ut VALUES (3, 'dup')"))))
  (s288-exec db "ROLLBACK")
  ;; Case 4: SET CONSTRAINTS ALL IMMEDIATE overrides INITIALLY DEFERRED
  (s288-exec db "BEGIN")
  (s288-set-all-mode db :immediate)
  (format t "KV:c4_ins:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO ut VALUES (3, 'dup2')"))))
  (s288-exec db "ROLLBACK"))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["c1_ins"], "OK")
        self.assertEqual(kv["c1_commit"], "23505")
        self.assertEqual(kv["c2_commit"], "OK")
        self.assertEqual(kv["c3_ins"], "23505")
        self.assertEqual(kv["c4_ins"], "23505")

    def test_non_deferrable_and_outside_tx_stay_immediate(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  (s288-exec db "CREATE TABLE nd (i INT4 UNIQUE, t TEXT)")
  (s288-exec db "CREATE TABLE df (i INT4 UNIQUE, t TEXT)")
  (s288-exec db "INSERT INTO nd VALUES (1, 'a')")
  (s288-exec db "INSERT INTO df VALUES (1, 'a')")
  (s288-reg "nd" '(0) "nd_i_key" nil nil)
  (s288-reg "df" '(0) "df_i_key" t t)
  ;; Outside TX: even INITIALLY DEFERRED must fail immediately
  (format t "KV:out_tx:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO df VALUES (1, 'b')"))))
  ;; Inside TX with ALL DEFERRED: non-deferrable must still fail immediately
  (s288-exec db "BEGIN")
  (s288-set-all-mode db :deferred)
  (format t "KV:nd_in_tx:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO nd VALUES (1, 'b')"))))
  (format t "KV:nd_pend:~A~%" (%unique-deferred-pending-p db))
  (s288-exec db "ROLLBACK"))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["out_tx"], "23505")
        self.assertEqual(kv["nd_in_tx"], "23505")
        self.assertEqual(kv["nd_pend"], "NIL")

    def test_sqlite_dialect_never_defers_unique(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  (s288-exec db "CREATE TABLE sq (i INTEGER UNIQUE, t TEXT)")
  (s288-exec db "INSERT INTO sq VALUES (3, 'tree')")
  (s288-reg "sq" '(0) "sq_i_key" t t)
  (s288-exec db "BEGIN")
  (format t "KV:ins:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO sq VALUES (3, 'three')"))))
  (format t "KV:pend:~A~%" (%unique-deferred-pending-p db))
  (s288-exec db "ROLLBACK"))
"""
        kv = _run_lisp(body, dialect="sqlite")
        self.assertEqual(kv["ins"], "23505")
        self.assertEqual(kv["pend"], "NIL")

    def test_update_composite_pk_and_batch_insert(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  ;; Composite UNIQUE + UPDATE (validate-row-set) + batch INSERT
  (s288-exec db "CREATE TABLE cu (a INT4, b INT4, t TEXT, UNIQUE (a, b))")
  (s288-exec db "INSERT INTO cu VALUES (1, 1, 'x')")
  (s288-exec db "INSERT INTO cu VALUES (1, 2, 'y')")
  (s288-reg "cu" '(0 1) "cu_a_b_key" t t)
  ;; UPDATE creates temporary dup -> OK mid-TX, resolved -> COMMIT OK
  (s288-exec db "BEGIN")
  (format t "KV:upd_mid:~A~%"
          (s288-catch (lambda () (s288-exec db "UPDATE cu SET b = 1 WHERE t = 'y'"))))
  (format t "KV:upd_pend:~A~%" (%unique-deferred-pending-p db))
  (s288-exec db "DELETE FROM cu WHERE t = 'x'")
  (format t "KV:upd_commit:~A~%"
          (s288-catch (lambda () (s288-exec db "COMMIT"))))
  ;; UPDATE creates unresolved dup -> 23505 at COMMIT
  (s288-exec db "INSERT INTO cu VALUES (1, 2, 'z')")
  (s288-exec db "BEGIN")
  (s288-exec db "UPDATE cu SET b = 1 WHERE t = 'z'")
  (format t "KV:upd_bad_commit:~A~%"
          (s288-catch (lambda () (s288-exec db "COMMIT"))))
  (unique-deferred-clear db)
  ;; Intra-batch dup INSERT allowed mid-TX, fails at COMMIT
  (s288-exec db "BEGIN")
  (format t "KV:batch_ins:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO cu VALUES (9, 9, 'a'), (9, 9, 'b')"))))
  (format t "KV:batch_commit:~A~%"
          (s288-catch (lambda () (s288-exec db "COMMIT"))))
  (unique-deferred-clear db)
  ;; Deferrable PRIMARY KEY
  (s288-exec db "CREATE TABLE pk_t (id INT4 PRIMARY KEY, t TEXT)")
  (s288-exec db "INSERT INTO pk_t VALUES (1, 'old')")
  (s288-reg "pk_t" '(0) "pk_t_pkey" t t)
  (s288-exec db "BEGIN")
  (s288-exec db "INSERT INTO pk_t VALUES (1, 'new')")
  (s288-exec db "DELETE FROM pk_t WHERE t = 'old'")
  (format t "KV:pk_commit:~A~%"
          (s288-catch (lambda () (s288-exec db "COMMIT"))))
  (format t "KV:pk_rows:~S~%" (exec-result-rows (s288-exec db "SELECT id, t FROM pk_t"))))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["upd_mid"], "OK")
        self.assertEqual(kv["upd_pend"], "T")
        self.assertEqual(kv["upd_commit"], "OK")
        self.assertEqual(kv["upd_bad_commit"], "23505")
        self.assertEqual(kv["batch_ins"], "OK")
        self.assertEqual(kv["batch_commit"], "23505")
        self.assertEqual(kv["pk_commit"], "OK")
        self.assertEqual(kv["pk_rows"], '((1 "new"))')

    def test_temp_table_and_mixed_check_failure_and_fk_hook(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  ;; TEMP table deferred unique
  (s288-exec db "CREATE TEMP TABLE tmp_u (i INT4 UNIQUE, t TEXT)")
  (s288-exec db "INSERT INTO tmp_u VALUES (5, 'old')")
  (s288-reg "tmp_u" '(0) "tmp_u_i_key" t t)
  (s288-exec db "BEGIN")
  (s288-exec db "INSERT INTO tmp_u VALUES (5, 'new')")
  ;; fk-deferred-commit runs unique-deferred-commit even when fk pending is NIL
  (format t "KV:fk_pend_nil:~A~%" (asql-db-deferred-fk-pending db))
  (format t "KV:fkdc_err:~A~%"
          (s288-catch (lambda () (fk-deferred-commit db))))
  (s288-exec db "DELETE FROM tmp_u WHERE t = 'old'")
  (format t "KV:tmp_commit:~A~%"
          (s288-catch (lambda () (s288-exec db "COMMIT"))))
  ;; Deferred dup + CHECK failure must NOT leave pending flag set
  (s288-exec db "CREATE TABLE mc (i INT4 UNIQUE, c INT4 CHECK (c > 0))")
  (s288-exec db "INSERT INTO mc VALUES (1, 10)")
  (s288-reg "mc" '(0) "mc_i_key" t t)
  (s288-exec db "BEGIN")
  (format t "KV:mc_err:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO mc VALUES (1, -5)"))))
  (format t "KV:mc_pend:~A~%" (%unique-deferred-pending-p db))
  (s288-exec db "ROLLBACK")
  ;; Deferred dup on col 0 + immediate dup on col 1 must NOT leave pending flag set
  (s288-exec db "CREATE TABLE mu (a INT4 UNIQUE, b INT4 UNIQUE)")
  (s288-exec db "INSERT INTO mu VALUES (1, 2)")
  (s288-reg "mu" '(0) "mu_a_key" t t)
  (s288-reg "mu" '(1) "mu_b_key" nil nil)
  (s288-exec db "BEGIN")
  (format t "KV:mu_err:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO mu VALUES (1, 2)"))))
  (format t "KV:mu_pend:~A~%" (%unique-deferred-pending-p db))
  (s288-exec db "ROLLBACK")
  ;; ON CONFLICT DO NOTHING still resolves immediately without deferring
  (s288-exec db "BEGIN")
  (format t "KV:oc_res:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO mc VALUES (1, 99) ON CONFLICT (i) DO NOTHING"))))
  (format t "KV:oc_pend:~A~%" (%unique-deferred-pending-p db))
  (format t "KV:oc_rows:~A~%" (length (exec-result-rows (s288-exec db "SELECT i FROM mc"))))
  (s288-exec db "COMMIT"))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["fk_pend_nil"], "NIL")
        self.assertEqual(kv["fkdc_err"], "23505")
        self.assertEqual(kv["tmp_commit"], "OK")
        self.assertEqual(kv["mc_err"], "23514")
        self.assertEqual(kv["mc_pend"], "NIL")
        self.assertEqual(kv["mu_err"], "23505")
        self.assertEqual(kv["mu_pend"], "NIL")
        self.assertEqual(kv["oc_res"], "OK")
        self.assertEqual(kv["oc_pend"], "NIL")
        self.assertEqual(kv["oc_rows"], "1")


class TestUniqueDeferredHardening(unittest.TestCase):
    def test_update_shift_i_plus_1_and_named_vs_all_precedence(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  ;; UPDATE unique_tbl SET i = i + 1 over (1, 2, 3) -> (2, 3, 4), COMMIT OK
  (s288-exec db "CREATE TABLE shift_u (i INT4 UNIQUE)")
  (s288-exec db "INSERT INTO shift_u VALUES (1), (2), (3)")
  (s288-reg "shift_u" '(0) "shift_u_i_key" t nil)
  (s288-exec db "BEGIN")
  (s288-set-mode db "shift_u" "shift_u_i_key" :deferred)
  (format t "KV:shift_upd:~A~%"
          (s288-catch (lambda () (s288-exec db "UPDATE shift_u SET i = i + 1"))))
  (format t "KV:shift_commit:~A~%"
          (s288-catch (lambda () (s288-exec db "COMMIT"))))
  (format t "KV:shift_pend:~A~%" (%unique-deferred-pending-p db))
  (format t "KV:shift_rows:~S~%" (exec-result-rows (s288-exec db "SELECT i FROM shift_u ORDER BY i")))

  ;; Named :immediate overrides ALL :deferred
  (s288-exec db "BEGIN")
  (s288-set-all-mode db :deferred)
  (s288-set-mode db "shift_u" "shift_u_i_key" :immediate)
  (format t "KV:named_imm:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO shift_u VALUES (2)"))))
  (s288-exec db "ROLLBACK")

  ;; Named :deferred overrides ALL :immediate
  (s288-exec db "BEGIN")
  (s288-set-all-mode db :immediate)
  (s288-set-mode db "shift_u" "shift_u_i_key" :deferred)
  (format t "KV:named_def:~A~%"
          (s288-catch (lambda () (s288-exec db "INSERT INTO shift_u VALUES (2)"))))
  (format t "KV:named_def_pend:~A~%" (%unique-deferred-pending-p db))
  (s288-exec db "DELETE FROM shift_u WHERE i = 2")
  (format t "KV:named_def_commit:~A~%"
          (s288-catch (lambda () (s288-exec db "COMMIT")))))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["shift_upd"], "OK")
        self.assertEqual(kv["shift_commit"], "OK")
        self.assertEqual(kv["shift_pend"], "NIL")
        self.assertEqual(kv["shift_rows"], "((2) (3) (4))")
        self.assertEqual(kv["named_imm"], "23505")
        self.assertEqual(kv["named_def"], "OK")
        self.assertEqual(kv["named_def_pend"], "T")
        self.assertEqual(kv["named_def_commit"], "OK")

    def test_nulls_distinct_vs_nulls_not_distinct_and_or_ignore_replace(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  ;; Plain UNIQUE stays NULLS DISTINCT during unique-deferred-commit
  (s288-exec db "CREATE TABLE plain_n (a INT4 UNIQUE)")
  (s288-exec db "INSERT INTO plain_n VALUES (NULL), (NULL)")
  (s288-reg "plain_n" '(0) "plain_n_a_key" t t)
  (%mark-unique-deferred-pending db)
  (format t "KV:plain_commit:~A~%"
          (s288-catch (lambda () (unique-deferred-commit db))))
  (format t "KV:plain_pend:~A~%" (%unique-deferred-pending-p db))

  ;; UNIQUE NULLS NOT DISTINCT raises 23505 at unique-deferred-commit on duplicate NULLs
  (s288-exec db "CREATE TABLE nnd_t (a INT4, UNIQUE NULLS NOT DISTINCT (a))")
  (s288-exec db "INSERT INTO nnd_t VALUES (NULL)")
  (s288-reg "nnd_t" '(0) "nnd_t_a_key" t t)
  ;; Append a second NULL row directly to simulate a deferred duplicate NULL mid-TX
  ;; (engine-ddl-core's %exec-with-unique-nnd-check runs immediately on INSERT until wired).
  (let ((tbl (find-table db "nnd_t")))
    (setf (asql-table-rows tbl)
          (append (asql-table-rows tbl) (list (vector +sql-null+))))
    (clear-table-row-caches tbl))
  (%mark-unique-deferred-pending db)
  (multiple-value-bind (c m)
      (s288-catch (lambda () (unique-deferred-commit db)))
    (format t "KV:nnd_commit:~A~%" c)
    (format t "KV:nnd_msg:~A~%" m))
  (format t "KV:nnd_pend:~A~%" (%unique-deferred-pending-p db))
  ;; Also verify validate-row-set respects NND (raises 23505 when non-deferred, marks pending when deferred)
  (let ((tbl (find-table db "nnd_t")))
    (format t "KV:nnd_vrs_imm:~A~%"
            (s288-catch (lambda () (validate-row-set tbl (asql-table-rows tbl) nil db nil))))
    (s288-exec db "BEGIN")
    (unique-deferred-clear db)
    (format t "KV:nnd_vrs_def:~A~%"
            (s288-catch (lambda () (validate-row-set tbl (asql-table-rows tbl) nil db nil))))
    (format t "KV:nnd_vrs_pend:~A~%" (%unique-deferred-pending-p db))
    (s288-exec db "ROLLBACK"))
  (unique-deferred-clear db)

  ;; Clean up nnd_t so subsequent unrelated commits pass
  (let ((tbl (find-table db "nnd_t")))
    (setf (asql-table-rows tbl) (list (vector +sql-null+)))
    (clear-table-row-caches tbl))

  ;; Actual OR IGNORE / OR REPLACE in PG mode remain immediate (SQLite checked below)
  (s288-exec db "CREATE TABLE oi (i INT4 UNIQUE, t TEXT)")
  (s288-exec db "INSERT INTO oi VALUES (1, 'old')")
  (s288-reg "oi" '(0) "oi_i_key" t t)
  (s288-exec db "BEGIN")
  (s288-exec db "INSERT OR IGNORE INTO oi VALUES (1, 'ignored')")
  (format t "KV:oi_rows:~S~%" (exec-result-rows (s288-exec db "SELECT i, t FROM oi")))
  (format t "KV:oi_pend:~A~%" (%unique-deferred-pending-p db))
  (s288-exec db "INSERT OR REPLACE INTO oi VALUES (1, 'replaced')")
  (format t "KV:or_rows:~S~%" (exec-result-rows (s288-exec db "SELECT i, t FROM oi")))
  (format t "KV:or_pend:~A~%" (%unique-deferred-pending-p db))
  (s288-exec db "COMMIT"))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["plain_commit"], "OK")
        self.assertEqual(kv["plain_pend"], "NIL")
        self.assertEqual(kv["nnd_commit"], "23505")
        self.assertIn("UNIQUE constraint failed: nnd_t.a", kv["nnd_msg"])
        self.assertEqual(kv["nnd_pend"], "T")
        self.assertEqual(kv["nnd_vrs_imm"], "23505")
        self.assertEqual(kv["nnd_vrs_def"], "OK")
        self.assertEqual(kv["nnd_vrs_pend"], "T")
        self.assertEqual(kv["oi_rows"], '((1 "old"))')
        self.assertEqual(kv["oi_pend"], "NIL")
        self.assertEqual(kv["or_rows"], '((1 "replaced"))')
        self.assertEqual(kv["or_pend"], "NIL")


if __name__ == "__main__":
    unittest.main()
