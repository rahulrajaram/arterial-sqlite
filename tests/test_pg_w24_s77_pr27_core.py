"""Focused tests for Wave 24 S77: PR #27 Heretic review fixes.

Covers all 6 review notes:
1. constraints.lisp: fk-parent-col-name forwards child; fk-parent-buckets
   defaults NIL/omitted to permanent-only; %fk-find-parent-table distinguishes
   permanent vs TEMP string names so permanent children never bind to a
   shadowing TEMP parent.
2. engine.lisp: restore-snapshot-in-place restores :serial-seqs-retired,
   :serial-col-gens, and :serial-gen-next from snapshot src.
3. engine.lisp: %clear-retired-serial-seqs clears TEMP tables too (including
   pgwire session TEMP tables on exec-commit).
4. engine.lisp: fk-enforce-parent-change marks db-mark-dirty-structural on
   :set-null and :set-default mutations and persists cleanly across reopen.
5. persistence.lisp: %persist-try-incr-append-fast only sets catalog-changed
   when serial-seqs actually changed relative to hs-serial-seqs.
6. ddl.lisp: %pg-valid-array-elem-type-p looks up trimmed schema/unqual
   components for attached schemas (whitespace around dot).
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent


def _arterial_bin() -> str:
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


def _run_lisp(code: str, dialect: str = "pg", timeout: int = 30) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = _arterial_bin()
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    wrapped = (
        f'(load "{REPO_ROOT / "load.lisp"}")\n'
        "(in-package #:asql.exec)\n"
        f"(let ((asql.util::*sql-dialect* :{ 'postgres' if dialect == 'pg' else 'sqlite' }))\n"
        f"{code}\n"
        ")\n"
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", prefix="s77_", dir="/fast/tmp", delete=False) as tf:
        tf.write(wrapped)
        tf_path = tf.name
    try:
        return subprocess.run(
            [_arterial_bin(), tf_path],
            capture_output=True,
            text=True,
            cwd=str(REPO_ROOT),
            env=env,
            timeout=timeout,
        )
    finally:
        try:
            os.unlink(tf_path)
        except OSError:
            pass


class TestW24S77PR27Core(unittest.TestCase):
    def _assert_lisp_ok(self, code: str, expected: str = "OK\n", dialect: str = "pg") -> None:
        res = _run_lisp(code, dialect=dialect)
        if res.returncode != 0 or expected not in res.stdout:
            self.fail(
                f"Lisp failed rc={res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
            )

    def test_1_constraints_temp_shadowing_and_nil_defaults(self) -> None:
        code = """
(let ((db (open-db ":memory:")))
  (execute-sql db "CREATE TABLE p (id INT PRIMARY KEY)")
  (execute-sql db "INSERT INTO p VALUES (1)")
  (execute-sql db "CREATE TEMP TABLE p (tid INT PRIMARY KEY)")
  (execute-sql db "INSERT INTO p VALUES (999)")
  (execute-sql db "CREATE TABLE c (pid INT REFERENCES p)")
  (execute-sql db "CREATE TEMP TABLE c (pid INT REFERENCES p)")
  (execute-sql db "CREATE TEMP TABLE only_tc (pid INT REFERENCES p)")
  (let ((perm-c (find-table db "c"))
        (temp-c (gethash "c" (db-temp-tables db)))
        (spec (list 0 "p" nil :no-action nil nil :no-action :simple)))
    (assert perm-c)
    (assert temp-c)
    ;; fk-parent-col-name must forward child and default NIL to permanent.
    (assert (equal (fk-parent-col-name db spec perm-c) "id"))
    (assert (equal (fk-parent-col-name db spec temp-c) "tid"))
    (assert (equal (fk-parent-col-name db spec) "id"))
    (assert (equal (fk-parent-col-name db spec nil) "id"))
    ;; String child names: ambiguous unqualified favors permanent; temp./pg_temp. favors temp.
    (assert (equal (fk-parent-col-name db spec "c") "id"))
    (assert (equal (fk-parent-col-name db spec "main.c") "id"))
    (assert (equal (fk-parent-col-name db spec "temp.c") "tid"))
    (assert (equal (fk-parent-col-name db spec "pg_temp.c") "tid"))
    (assert (equal (fk-parent-col-name db spec "only_tc") "tid"))
    ;; fk-parent-buckets: omitted/NIL child defaults strictly to permanent-only.
    (let ((b-nil (fk-parent-buckets db "p" "id"))
          (b-perm (fk-parent-buckets db "p" "id" perm-c))
          (b-str-perm (fk-parent-buckets db "p" "id" "c"))
          (b-temp (fk-parent-buckets db "p" "tid" temp-c))
          (b-str-temp (fk-parent-buckets db "p" "tid" "temp.c"))
          (b-nil-tid (fk-parent-buckets db "p" "tid")))
      (assert (and b-nil (nth-value 1 (gethash (sql-value-key 1) b-nil))))
      (assert (and b-perm (nth-value 1 (gethash (sql-value-key 1) b-perm))))
      (assert (and b-str-perm (nth-value 1 (gethash (sql-value-key 1) b-str-perm))))
      (assert (null b-nil-tid))
      (assert (and b-temp (nth-value 1 (gethash (sql-value-key 999) b-temp))))
      (assert (and b-str-temp (nth-value 1 (gethash (sql-value-key 999) b-str-temp)))))
    ;; SQL-level sanity: permanent child accepts perm key 1 and rejects temp key 999.
    (execute-sql db "INSERT INTO main.c VALUES (1)")
    (let ((failed nil))
      (handler-case (execute-sql db "INSERT INTO main.c VALUES (999)")
        (error () (setq failed t)))
      (assert failed))
    ;; Temp child accepts temp key 999 and rejects perm key 1.
    (execute-sql db "INSERT INTO temp.c VALUES (999)")
    (let ((failed nil))
      (handler-case (execute-sql db "INSERT INTO temp.c VALUES (1)")
        (error () (setq failed t)))
      (assert failed)))
  (format t "OK~%"))
"""
        self._assert_lisp_ok(code)

    def test_2_restore_snapshot_in_place_restores_serial_generations(self) -> None:
        code = """
(let ((shared (open-db ":memory:")))
  (execute-sql shared "CREATE TABLE s1 (id SERIAL PRIMARY KEY, v TEXT)")
  (execute-sql shared "INSERT INTO s1 (v) VALUES ('a'), ('b')")
  (execute-sql shared "CREATE TABLE s2 (id SERIAL PRIMARY KEY, v TEXT)")
  (execute-sql shared "INSERT INTO s2 (v) VALUES ('x')")
  (let* ((t1 (find-table shared "s1"))
         (t2 (find-table shared "s2")))
    (assert (equal (asql-table-serial-seqs t1) '(("id" . 2))))
    (assert (null (asql-table-serial-col-gens t1)))
    (assert (null (asql-table-serial-seqs-retired t1)))
    (assert (= (asql-table-serial-gen-next t1) 1))
    ;; Snapshot clean committed state.
    (let ((snap (take-snapshot shared)))
      ;; Simulate a failed replay / SSI abort that retired/bumped s1's column
      ;; and dropped s2 after mutating its serial metadata.
      (%retire-serial-seq t1 "id")
      (%bump-serial-col-gen t1 "id")
      (push (cons "id" 1) (asql-table-serial-seqs t1))
      (assert (= (%serial-col-gen t1 "id") 1))
      (assert (not (null (asql-table-serial-seqs-retired t1))))
      (assert (= (asql-table-serial-gen-next t1) 2))
      (remhash "s2" (asql-db-tables shared))
      ;; Restore in-place.
      (restore-snapshot-in-place shared snap)
      (let ((r1 (find-table shared "s1"))
            (r2 (find-table shared "s2")))
        (assert (eq r1 t1))
        (assert r2)
        ;; Generation state must be fully restored to snapshot src.
        (assert (null (asql-table-serial-seqs-retired r1)))
        (assert (null (asql-table-serial-col-gens r1)))
        (assert (= (asql-table-serial-gen-next r1) 1))
        ;; Original generation counter must be preserved (2, not conflated with 1).
        (assert (equal (asql-table-serial-seqs r1) '(("id" . 2))))
        ;; Re-created dropped table must also have clean restored generation state.
        (assert (equal (asql-table-serial-seqs r2) '(("id" . 1))))
        (assert (null (asql-table-serial-seqs-retired r2)))
        (assert (null (asql-table-serial-col-gens r2)))
        (assert (= (asql-table-serial-gen-next r2) 1))
        ;; Future isolated session's %pg-next-serial-val reservation guard must
        ;; see gen=0 on shared and reserve directly from shared (2 -> 3).
        (let ((sess (%make-asql-db
                     :tables (asql-db-tables shared)
                     :indexes (asql-db-indexes shared)
                     :dirty-tables (make-hash-table :test 'equal)
                     :dirty-indexes (make-hash-table :test 'equal)
                     :layout (make-hash-table :test 'equal)
                     :btree-roots (make-hash-table :test 'equal)
                     :temp-tables (make-hash-table :test 'equal)
                     :temp-indexes (make-hash-table :test 'equal)
                     :temp-views (make-hash-table :test 'equal)
                     :shared shared)))
          (detach-db-view sess)
          (assert (db-isolated-p sess))
          (let* ((st (find-table sess "s1"))
                 (*tx-serial-db* sess)
                 (v (%pg-next-serial-val st 0)))
            (assert (= v 3))
            (assert (equal (asql-table-serial-seqs r1) '(("id" . 3)))))))))
  (format t "OK~%"))
"""
        self._assert_lisp_ok(code)

    def test_3_clear_retired_serial_seqs_covers_temp_tables(self) -> None:
        code = """
;; Direct single-DB commit path
(let ((db (open-db ":memory:")))
  (execute-sql db "CREATE TABLE p (k INT PRIMARY KEY, s SERIAL, v TEXT)")
  (execute-sql db "CREATE TEMP TABLE tp (k INT PRIMARY KEY, s SERIAL, v TEXT)")
  (execute-sql db "INSERT INTO p (k, v) VALUES (1, 'a')")
  (execute-sql db "INSERT INTO tp (k, v) VALUES (1, 'b')")
  (execute-sql db "BEGIN")
  (execute-sql db "ALTER TABLE p DROP COLUMN s")
  (execute-sql db "ALTER TABLE p ADD COLUMN s INTEGER")
  (execute-sql db "ALTER TABLE tp DROP COLUMN s")
  (execute-sql db "ALTER TABLE tp ADD COLUMN s INTEGER")
  (let ((pt (find-table db "p"))
        (tt (gethash "tp" (db-temp-tables db))))
    (assert (asql-table-serial-seqs-retired pt))
    (assert (asql-table-serial-col-gens pt))
    (assert (> (asql-table-serial-gen-next pt) 1))
    (assert (asql-table-serial-seqs-retired tt))
    (assert (asql-table-serial-col-gens tt))
    (assert (> (asql-table-serial-gen-next tt) 1))
    (execute-sql db "COMMIT")
    (assert (null (asql-table-serial-seqs-retired pt)))
    (assert (null (asql-table-serial-col-gens pt)))
    (assert (= (asql-table-serial-gen-next pt) 1))
    (assert (null (asql-table-serial-seqs-retired tt)))
    (assert (null (asql-table-serial-col-gens tt)))
    (assert (= (asql-table-serial-gen-next tt) 1))))
;; Isolated shared/session commit path: session TEMP table must also be cleared.
(let* ((shared (open-db ":memory:"))
       (sess (%make-asql-db
              :tables (asql-db-tables shared)
              :indexes (asql-db-indexes shared)
              :dirty-tables (make-hash-table :test 'equal)
              :dirty-indexes (make-hash-table :test 'equal)
              :layout (make-hash-table :test 'equal)
              :btree-roots (make-hash-table :test 'equal)
              :temp-tables (make-hash-table :test 'equal)
              :temp-indexes (make-hash-table :test 'equal)
              :temp-views (make-hash-table :test 'equal)
              :shared shared)))
  (execute-sql sess "CREATE TEMP TABLE stp (k INT PRIMARY KEY, s SERIAL, v TEXT)")
  (execute-sql sess "INSERT INTO stp (k, v) VALUES (1, 'c')")
  (execute-sql sess "BEGIN")
  (execute-sql sess "ALTER TABLE stp DROP COLUMN s")
  (execute-sql sess "ALTER TABLE stp ADD COLUMN s INTEGER")
  (let ((stt (gethash "stp" (db-temp-tables sess))))
    (assert (asql-table-serial-seqs-retired stt))
    (assert (asql-table-serial-col-gens stt))
    (assert (> (asql-table-serial-gen-next stt) 1))
    ;; Note: tx-replay-into-shared does not skip session-local TEMP DDL (pre-existing).
    ;; Clear txlog to exercise exec-commit's shared+session TEMP cleanup path directly.
    (setf (asql-db-txlog sess) nil)
    (execute-sql sess "COMMIT")
    (assert (null (asql-table-serial-seqs-retired stt)))
    (assert (null (asql-table-serial-col-gens stt)))
    (assert (= (asql-table-serial-gen-next stt) 1))))
(format t "OK~%")
"""
        self._assert_lisp_ok(code)

    def test_4_fk_set_null_and_set_default_mark_dirty_structural_and_persist(self) -> None:
        with tempfile.TemporaryDirectory(prefix="asql_s77_fk_", dir="/fast/tmp") as td:
            db_path = Path(td) / "fk.db"
            code = f"""
(let ((db (open-db "{db_path}")))
  (unwind-protect
       (progn
         (execute-sql db "PRAGMA foreign_keys = ON")
         (execute-sql db "CREATE TABLE par (id INT PRIMARY KEY)")
         (execute-sql db "INSERT INTO par VALUES (1), (2), (3), (4), (10), (20)")
         (execute-sql db "CREATE TABLE ch_sn (id INT PRIMARY KEY, pid INT REFERENCES par(id) ON DELETE SET NULL ON UPDATE SET NULL)")
         (execute-sql db "CREATE TABLE ch_sd (id INT PRIMARY KEY, pid INT DEFAULT 1 REFERENCES par(id) ON DELETE SET DEFAULT ON UPDATE SET DEFAULT)")
         (execute-sql db "INSERT INTO ch_sn VALUES (100, 2), (101, 3)")
         (execute-sql db "INSERT INTO ch_sd VALUES (200, 4), (201, 10)")
         ;; Verify fk-enforce-parent-change sets dirty-structural-p for both :set-null and :set-default.
         (execute-sql db "BEGIN")
         (db-clear-dirty db)
         (assert (not (asql-db-dirty-structural-p db)))
         (execute-sql db "DELETE FROM par WHERE id = 2")
         (assert (asql-db-dirty-structural-p db))
         (execute-sql db "COMMIT")
         (execute-sql db "BEGIN")
         (db-clear-dirty db)
         (assert (not (asql-db-dirty-structural-p db)))
         (execute-sql db "UPDATE par SET id = 30 WHERE id = 3")
         (assert (asql-db-dirty-structural-p db))
         (execute-sql db "COMMIT")
         (execute-sql db "BEGIN")
         (db-clear-dirty db)
         (assert (not (asql-db-dirty-structural-p db)))
         (execute-sql db "DELETE FROM par WHERE id = 4")
         (assert (asql-db-dirty-structural-p db))
         (execute-sql db "COMMIT")
         (execute-sql db "BEGIN")
         (db-clear-dirty db)
         (assert (not (asql-db-dirty-structural-p db)))
         (execute-sql db "UPDATE par SET id = 100 WHERE id = 10")
         (assert (asql-db-dirty-structural-p db))
         (execute-sql db "COMMIT"))
    (close-db db)))
;; Reopen and verify all 4 referential actions persisted durably.
(let ((db (open-db "{db_path}")))
  (unwind-protect
       (let ((sn (exec-result-rows (execute-sql db "SELECT id, pid FROM ch_sn ORDER BY id")))
             (sd (exec-result-rows (execute-sql db "SELECT id, pid FROM ch_sd ORDER BY id"))))
         (assert (equal sn '((100 :sql-null) (101 :sql-null))))
         (assert (equal sd '((200 1) (201 1)))))
    (close-db db)))
(format t "OK~%")
"""
            self._assert_lisp_ok(code)

    def test_5_persistence_skips_catalog_rewrite_when_serial_seqs_unchanged(self) -> None:
        with tempfile.TemporaryDirectory(prefix="asql_s77_cat_", dir="/fast/tmp") as td:
            db_path = Path(td) / "cat.db"
            code = f"""
(let ((orig-cw (symbol-function 'asql.storage::catalog-write))
      (cw-count 0))
  (setf (symbol-function 'asql.storage::catalog-write)
        (lambda (&rest args)
          (incf cw-count)
          (apply orig-cw args)))
  (unwind-protect
       (let ((db (open-db "{db_path}")))
         (unwind-protect
              (progn
                (execute-sql db "CREATE TABLE s (id SERIAL PRIMARY KEY, v TEXT)")
                (execute-sql db "CREATE TABLE u (k INT PRIMARY KEY, w TEXT)")
                (execute-sql db "INSERT INTO s (v) VALUES ('aaaa'), ('bbbb')")
                (execute-sql db "INSERT INTO u VALUES (1, 'init')")
                (let* ((pager (asql-db-pager db))
                       (snap (gethash "s" (gethash pager *persist-heap-cache*))))
                  (assert snap)
                  (assert (equal (hs-serial-seqs snap) '(("id" . 2))))
                  ;; Plain UPDATE on s (not touching serial) + INSERT into u in one tx:
                  ;; goes through %persist-try-incr-append-fast and must NOT rewrite catalog.
                  (setq cw-count 0)
                  (execute-sql db "BEGIN")
                  (execute-sql db "UPDATE s SET v = 'cccc' WHERE id = 1")
                  (execute-sql db "INSERT INTO u VALUES (2, 'two')")
                  (execute-sql db "COMMIT")
                  (assert (= cw-count 0))
                  ;; Now INSERT into s (bumping serial 2 -> 3): MUST rewrite catalog.
                  (setq cw-count 0)
                  (execute-sql db "INSERT INTO s (v) VALUES ('dddd')")
                  (assert (= cw-count 1))
                  (assert (equal (hs-serial-seqs snap) '(("id" . 3))))
                  ;; Another plain UPDATE on s + INSERT into u: must NOT rewrite catalog.
                  (setq cw-count 0)
                  (execute-sql db "BEGIN")
                  (execute-sql db "UPDATE s SET v = 'eeee' WHERE id = 2")
                  (execute-sql db "INSERT INTO u VALUES (3, 'three')")
                  (execute-sql db "COMMIT")
                  (assert (= cw-count 0))))
           (close-db db)))
    (setf (symbol-function 'asql.storage::catalog-write) orig-cw)))
;; Reopen and verify serial counter persisted at 3 (next row gets id = 4).
(let ((db (open-db "{db_path}")))
  (unwind-protect
       (progn
         (execute-sql db "INSERT INTO s (v) VALUES ('ffff')")
         (let ((rows (exec-result-rows (execute-sql db "SELECT id, v FROM s ORDER BY id"))))
           (assert (equal rows '((1 "cccc") (2 "eeee") (3 "dddd") (4 "ffff"))))))
    (close-db db)))
(format t "OK~%")
"""
            self._assert_lisp_ok(code)

    def test_6_ddl_attached_schema_array_elem_trimmed(self) -> None:
        code = """
(let ((db (open-db ":memory:")))
  (execute-sql db "ATTACH DATABASE ':memory:' AS att")
  (execute-sql db "CREATE TABLE att.tbl (id INT PRIMARY KEY)")
  (assert (%pg-valid-array-elem-type-p db "att.tbl"))
  (assert (%pg-valid-array-elem-type-p db "att . tbl"))
  (assert (%pg-valid-array-elem-type-p db "  ATT  .  TBL  "))
  (assert (not (%pg-valid-array-elem-type-p db "att . missing")))
  ;; Validate through column array DDL validator.
  (%pg-validate-column-array-type db "att . tbl[]")
  (let ((got-code nil))
    (handler-case (%pg-validate-column-array-type db "att . missing[]")
      (sql-runtime-error (e) (setq got-code (asql-error-code e))))
    (assert (equal got-code "42704")))
  (format t "OK~%"))
"""
        self._assert_lisp_ok(code)


if __name__ == "__main__":
    unittest.main()
