#!/usr/bin/env python3
"""Wave 38 S182 tests: PostgreSQL transactional partition DDL execution helpers.

Covers src/exec/ddl.lisp helpers layered cleanly atop S151 partitioning catalog
and S169 function catalog (ready for Wave 39 parser wiring):
1. exec-pg-create-partitioned-table:
   - RANGE, LIST, HASH creation & S151 registration
   - TEMP partitioned tables & IF NOT EXISTS idempotency
   - Validation SQLSTATEs (42601, 42501, 3F000) and orphan-free rollback on failure
2. exec-pg-create-partition-of:
   - Clones parent columns (name, type, NOT NULL) and attaches atomically
   - Row routing via find-partition-for-row
   - Exact SQLSTATEs: 42P01 (missing parent), 42809 (unpartitioned parent),
     42P07 (duplicate child), 42P17 (overlap, bad bound, cross-persistence)
   - IF NOT EXISTS idempotency & orphan-free rollback on attach failure
3. exec-pg-attach-partition & exec-pg-detach-partition:
   - Exact SQLSTATEs: 42P01, 42809, 42P17, 42804, 23514
   - Multi-level cycle detection & clean detach
4. Transaction atomicity: BEGIN / SAVEPOINT / ROLLBACK TO SAVEPOINT / ROLLBACK / COMMIT
5. SQLite dialect parity (sql-unsupported-error for all mutating helpers)
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg") -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    driver = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym}))\n'
        f'{expr}\n'
        f')\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        res = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


class TestW38S182PartitionDDL(unittest.TestCase):
    def test_create_partitioned_table_and_atomicity(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-sqlstate (fn expected msg)
           (let ((got nil))
             (handler-case (funcall fn)
               (sql-runtime-error (e)
                 (setq got (asql.util:asql-error-code e))))
             (unless (and got (string= got expected))
               (error "ASSERT-FAIL: ~A (expected ~A got ~S)" msg expected got))))
         (parse-stmt (sql)
           (asql.sql:parse-sql sql)))
  (let ((db (open-db ":memory:")))
    ;; Validation errors leave no table behind
    (assert-sqlstate
     (lambda ()
       (exec-pg-create-partitioned-table
        db (parse-stmt "CREATE TABLE bad_strat (id int)") :bogus '("id")))
     "42601" "invalid strategy")
    (assert-true (null (find-table db "bad_strat")) "no orphan for bad strategy")

    (assert-sqlstate
     (lambda ()
       (exec-pg-create-partitioned-table
        db (parse-stmt "CREATE TABLE bad_list (a int, b int)") :list '("a" "b")))
     "42601" "multi-col list rejected")
    (assert-true (null (find-table db "bad_list")) "no orphan for multi-col list")

    (assert-sqlstate
     (lambda ()
       (exec-pg-create-partitioned-table
        db (parse-stmt "CREATE TABLE bad_key (id int)") :range '("missing_col")))
     "42703" "missing partition key col")
    (assert-true (null (find-table db "bad_key")) "no orphan for missing key col")

    (assert-sqlstate
     (lambda ()
       (exec-pg-create-partitioned-table
        db (parse-stmt "CREATE TABLE pg_catalog.nope (id int)") :range '("id")))
     "42501" "pg_catalog rejected")
    (assert-sqlstate
     (lambda ()
       (exec-pg-create-partitioned-table
        db (parse-stmt "CREATE TABLE ghost_s.nope (id int)") :range '("id")))
     "3F000" "unknown schema rejected")

    ;; Successful RANGE creation
    (multiple-value-bind (res pdef)
        (exec-pg-create-partitioned-table
         db (parse-stmt "CREATE TABLE events (id int NOT NULL, region text)") :range '("id"))
      (assert-true (string= (exec-result-tag res) "CREATE TABLE") "tag")
      (assert-true (asql-partition-def-p pdef) "pdef struct")
      (assert-true (eq (asql-partition-def-strategy pdef) :range) "strategy")
      (assert-true (equal (asql-partition-def-key-cols pdef) '("id")) "key cols")
      (assert-true (not (null (find-table db "events"))) "table exists")
      (assert-true (not (null (find-partition-def db "events"))) "registered in catalog"))

    ;; IF NOT EXISTS preserves existing table and partition def
    (multiple-value-bind (res pdef)
        (exec-pg-create-partitioned-table
         db (parse-stmt "CREATE TABLE IF NOT EXISTS events (id int NOT NULL, region text)")
         :range '("id"))
      (assert-true (string= (exec-result-tag res) "CREATE TABLE") "if-not-exists tag")
      (assert-true (asql-partition-def-p pdef) "if-not-exists pdef"))

    ;; TEMP partitioned table
    (multiple-value-bind (res pdef)
        (exec-pg-create-partitioned-table
         db (parse-stmt "CREATE TEMP TABLE t_events (id int NOT NULL)") :hash '("id"))
      (assert-true (string= (exec-result-tag res) "CREATE TABLE") "temp tag")
      (assert-true (eq (asql-partition-def-strategy pdef) :hash) "temp strategy")
      (assert-true (not (null (gethash "t_events" (asql-db-temp-tables db)))) "temp table exists")
      (assert-true (not (null (find-partition-def db "t_events"))) "temp pdef found"))
    (format t "OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK", out)

    def test_create_partition_of_attach_detach_and_sqlstates(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-sqlstate (fn expected msg)
           (let ((got nil))
             (handler-case (funcall fn)
               (sql-runtime-error (e)
                 (setq got (asql.util:asql-error-code e))))
             (unless (and got (string= got expected))
               (error "ASSERT-FAIL: ~A (expected ~A got ~S)" msg expected got))))
         (exec-sql (db sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
  (let ((db (open-db ":memory:")))
    ;; Unpartitioned plain table for 42809 checks
    (exec-sql db "CREATE TABLE plain_tbl (id int)")
    (exec-sql db "CREATE TABLE child_tbl (id int)")

    ;; 42P01 missing parent & 42809 unpartitioned parent
    (let ((b (make-asql-partition-bound :kind :range :from '(0) :to '(100))))
      (assert-sqlstate
       (lambda () (exec-pg-attach-partition db "no_parent" "child_tbl" b))
       "42P01" "attach missing parent")
      (assert-sqlstate
       (lambda () (exec-pg-attach-partition db "plain_tbl" "child_tbl" b))
       "42809" "attach unpartitioned parent")
      (assert-sqlstate
       (lambda () (exec-pg-create-partition-of db "p1" "no_parent" b))
       "42P01" "create partition of missing parent")
      (assert-sqlstate
       (lambda () (exec-pg-create-partition-of db "p1" "plain_tbl" b))
       "42809" "create partition of unpartitioned parent"))
    (assert-sqlstate
     (lambda () (exec-pg-detach-partition db "no_parent" "child_tbl"))
     "42P01" "detach missing parent")
    (assert-sqlstate
     (lambda () (exec-pg-detach-partition db "plain_tbl" "child_tbl"))
     "42809" "detach unpartitioned parent")

    ;; Create partitioned parent
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE metrics (ts int NOT NULL, val text)") :range '("ts"))

    ;; CREATE PARTITION OF clones columns including NOT NULL
    (let ((res (exec-pg-create-partition-of
                db "metrics_2025" "metrics"
                (make-asql-partition-bound :kind :range :from '(0) :to '(100)))))
      (assert-true (string= (exec-result-tag res) "CREATE TABLE") "create partition of tag"))
    (let* ((ctbl (find-table db "metrics_2025"))
           (cols (asql-table-columns ctbl)))
      (assert-true (= (length cols) 2) "cloned 2 cols")
      (assert-true (colinfo-not-null (aref cols 0)) "cloned NOT NULL"))

    ;; Routing works immediately
    (assert-true (string= (find-partition-for-row db "metrics" '(42)) "metrics_2025")
                 "routed to metrics_2025")

    ;; IF NOT EXISTS returns cleanly
    (let ((res (exec-pg-create-partition-of
                db "metrics_2025" "metrics"
                (make-asql-partition-bound :kind :range :from '(0) :to '(100))
                :if-not-exists t)))
      (assert-true (string= (exec-result-tag res) "CREATE TABLE") "if-not-exists tag"))

    ;; IF NOT EXISTS on an existing child succeeds as a no-op even when parent
    ;; is missing, unpartitioned, or mismatched persistence (no 42P01/42809/42P17)
    (let ((b (make-asql-partition-bound :kind :range :from '(0) :to '(100))))
      (assert-true (string= (exec-result-tag
                             (exec-pg-create-partition-of
                              db "metrics_2025" "no_such_parent" b :if-not-exists t))
                            "CREATE TABLE")
                   "if-not-exists existing child missing parent")
      (assert-true (string= (exec-result-tag
                             (exec-pg-create-partition-of
                              db "metrics_2025" "plain_tbl" b :if-not-exists t))
                            "CREATE TABLE")
                   "if-not-exists existing child unpartitioned parent")
      (exec-pg-create-partitioned-table
       db (asql.sql:parse-sql "CREATE TEMP TABLE t_parent (ts int NOT NULL)") :range '("ts"))
      (assert-true (string= (exec-result-tag
                             (exec-pg-create-partition-of
                              db "metrics_2025" "t_parent" b :if-not-exists t))
                            "CREATE TABLE")
                   "if-not-exists existing child mismatched persistence"))

    ;; Duplicate child -> 42P07
    (assert-sqlstate
     (lambda ()
       (exec-pg-create-partition-of
        db "metrics_2025" "metrics"
        (make-asql-partition-bound :kind :range :from '(100) :to '(200))))
     "42P07" "duplicate child table")

    ;; Overlapping bound leaves NO orphan child table behind
    (assert-sqlstate
     (lambda ()
       (exec-pg-create-partition-of
        db "metrics_overlap" "metrics"
        (make-asql-partition-bound :kind :range :from '(50) :to '(150))))
     "42P17" "overlapping bound rejected")
    (assert-true (null (find-table db "metrics_overlap")) "no orphan on overlap")

    ;; Attach existing missing child -> 42P01
    (assert-sqlstate
     (lambda ()
       (exec-pg-attach-partition
        db "metrics" "no_such_child"
        (make-asql-partition-bound :kind :range :from '(100) :to '(200))))
     "42P01" "attach missing child")

    ;; Attach mismatched schema -> 42804
    (exec-sql db "CREATE TABLE bad_child (ts int NOT NULL)")
    (assert-sqlstate
     (lambda ()
       (exec-pg-attach-partition
        db "metrics" "bad_child"
        (make-asql-partition-bound :kind :range :from '(100) :to '(200))))
     "42804" "attach mismatched columns")

    ;; Self-attach -> 42P17
    (assert-sqlstate
     (lambda ()
       (exec-pg-attach-partition
        db "metrics" "metrics"
        (make-asql-partition-bound :kind :range :from '(100) :to '(200))))
     "42P17" "self-attach cycle")

    ;; Detach non-child -> 42P17
    (assert-sqlstate
     (lambda () (exec-pg-detach-partition db "metrics" "bad_child"))
     "42P17" "detach non-child")

    ;; Detach valid child -> removes routing
    (let ((res (exec-pg-detach-partition db "metrics" "metrics_2025")))
      (assert-true (string= (exec-result-tag res) "ALTER TABLE") "detach tag"))
    (assert-sqlstate
     (lambda () (find-partition-for-row db "metrics" '(42)))
     "23514" "detached child no longer routed")

    ;; Out-of-bound row blocks re-attach (23514)
    (exec-sql db "INSERT INTO metrics_2025 VALUES (500, 'oops')")
    (assert-sqlstate
     (lambda ()
       (exec-pg-attach-partition
        db "metrics" "metrics_2025"
        (make-asql-partition-bound :kind :range :from '(0) :to '(100))))
     "23514" "out-of-bound row rejected")
    (format t "OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK", out)

    def test_transaction_savepoint_and_rollback_atomicity(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (exec-sql (db sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
  (let ((db (open-db ":memory:")))
    (exec-sql db "BEGIN")
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE orders (region text NOT NULL, amt int)") :list '("region"))
    (exec-pg-create-partition-of
     db "orders_us" "orders"
     (make-asql-partition-bound :kind :values :values '("US")))
    (exec-sql db "SAVEPOINT sp1")
    (exec-pg-create-partition-of
     db "orders_eu" "orders"
     (make-asql-partition-bound :kind :values :values '("EU")))
    (assert-true (string= (find-partition-for-row db "orders" '("EU")) "orders_eu")
                 "eu visible before rollback to sp1")
    (exec-sql db "ROLLBACK TO SAVEPOINT sp1")
    (assert-true (null (find-table db "orders_eu")) "eu table rolled back")
    (assert-true (= (length (asql-partition-def-children (find-partition-def db "orders"))) 1)
                 "only us child remains after sp1 rollback")
    (exec-sql db "ROLLBACK")
    (assert-true (null (find-table db "orders")) "parent rolled back")
    (assert-true (null (find-partition-def db "orders")) "partition def rolled back")

    ;; Commit persists cleanly
    (exec-sql db "BEGIN")
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE orders (region text NOT NULL, amt int)") :list '("region"))
    (exec-pg-create-partition-of
     db "orders_us" "orders"
     (make-asql-partition-bound :kind :values :values '("US")))
    (exec-sql db "COMMIT")
    (assert-true (string= (find-partition-for-row db "orders" '("US")) "orders_us")
                 "committed partition persists")
    (format t "OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK", out)

    def test_sqlite_dialect_parity(self) -> None:
        expr = r'''
(labels ((assert-unsupported (fn msg)
           (let ((hit nil))
             (handler-case (funcall fn)
               (sql-unsupported-error () (setq hit t)))
             (unless hit
               (error "ASSERT-FAIL: ~A expected sql-unsupported-error" msg)))))
  (let ((db (open-db ":memory:"))
        (stmt (asql.sql:parse-sql "CREATE TABLE p (id int)"))
        (b (make-asql-partition-bound :kind :range :from '(0) :to '(10))))
    (assert-unsupported
     (lambda () (exec-pg-create-partitioned-table db stmt :range '("id")))
     "create partitioned table in sqlite")
    (assert-unsupported
     (lambda () (exec-pg-create-partition-of db "p1" "p" b))
     "create partition of in sqlite")
    (assert-unsupported
     (lambda () (exec-pg-attach-partition db "p" "p1" b))
     "attach partition in sqlite")
    (assert-unsupported
     (lambda () (exec-pg-detach-partition db "p" "p1"))
     "detach partition in sqlite")
    (format t "OK~%")))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
