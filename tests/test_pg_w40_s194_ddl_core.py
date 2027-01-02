#!/usr/bin/env python3
"""Wave 40 S194 tests: sub-partitioned CREATE TABLE, exec-drop-table S151 cleanup,
and %prepare-gs-lateral-subquery-p tightening.

Covers:
1. Sub-partitioned CREATE TABLE (both partition-of and partition-by):
   - Multi-level RANGE -> LIST -> leaf routing
   - IF NOT EXISTS idempotency on existing sub-partitioned table
   - Atomic rollback when register-partitioned-table fails (no leftover table or
     parent attachment)
   - TEMP sub-partitioned tables
2. exec-drop-table wired to exec-pg-drop-table in PG dialect:
   - Dropping partitioned parent drops all descendants and clears S151 entries
   - Dropping intermediate sub-partition drops its leaves and detaches from root
   - Dropping leaf child detaches it from parent, leaving parent intact
   - Failed DROP TABLE (e.g., 2BP01 dependent view) leaves S151 entries intact
   - Direct exec-pg-drop-table call does not deadlock
3. %prepare-gs-lateral-subquery-p tightening:
   - Real generate_series(1, t1.x) lateral prepare still succeeds
   - Spoofed CTE with __asql_gs_p/__asql_gs_r/__asql_gs_step but lacking
     __asql_gs_in_range/__asql_gs_can_step is rejected with 42703
4. SQLite dialect parity (ASQL_DIALECT=sqlite):
   - Plain CREATE TABLE / DROP TABLE work
   - Sub-partitioned CREATE TABLE raises sql-unsupported-error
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
            timeout=60,
        )
    finally:
        try:
            os.unlink(tf_path)
        except OSError:
            pass
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


HELPERS = '''
(defun assert-true (cond msg)
  (unless cond (error "ASSERT-TRUE failed: ~A" msg)))
(defun assert-eq (a b msg)
  (unless (equal a b) (error "ASSERT-EQ failed (~A): got ~S, expected ~S" msg a b)))
(defun assert-sqlstate (fn expected-code msg)
  (handler-case
      (progn (funcall fn) (error "ASSERT-SQLSTATE failed (~A): no error raised" msg))
    (sql-runtime-error (e)
      (unless (string= (asql-error-code e) expected-code)
        (error "ASSERT-SQLSTATE failed (~A): got ~A (~A), expected ~A"
               msg (asql-error-code e) (asql-error-message e) expected-code)))))
(defun assert-unsupported (fn msg)
  (handler-case
      (progn (funcall fn) (error "ASSERT-UNSUPPORTED failed (~A): no error raised" msg))
    (sql-unsupported-error () t)))
(defun exec-sql (db sql)
  (exec-statement-1 db (first (asql.sql:parse-sql-all sql)) nil))
'''


class TestPgW40S194DdlCore(unittest.TestCase):
    def test_subpartitioned_create_table_and_rollback(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (let* ((cols (list (asql.sql:make-col-def :name "id" :type "integer" :type-given t)
                     (asql.sql:make-col-def :name "region" :type "text" :type-given t)))
         (root (asql.sql:make-stmt-create-table
                :name "events" :columns cols :if-not-exists nil
                :partition-by '(:strategy :range :keys ("id"))))
         (sub-p (asql.sql:make-stmt-create-table
                 :name "events_0_100" :columns nil :if-not-exists nil
                 :partition-of "events"
                 :partition-bound '(:kind :from-to :from (0) :to (100))
                 :partition-by '(:strategy :list :keys ("region"))))
         (leaf-us (asql.sql:make-stmt-create-table
                   :name "events_0_100_us" :columns nil :if-not-exists nil
                   :partition-of "events_0_100"
                   :partition-bound '(:kind :in :values ("us"))))
         (leaf-eu (asql.sql:make-stmt-create-table
                   :name "events_0_100_eu" :columns nil :if-not-exists nil
                   :partition-of "events_0_100"
                   :partition-bound '(:kind :in :values ("eu")))))
    (exec-create-table db root)
    (exec-create-table db sub-p)
    (assert-eq (asql-partition-def-strategy (find-partition-def db "events_0_100"))
               :list "sub-partition strategy")
    (exec-create-table db leaf-us)
    (exec-create-table db leaf-eu)
    ;; Multi-level routing check
    (assert-eq (find-partition-for-row db "events" (vector 10 "us"))
               "events_0_100" "root -> intermediate")
    (assert-eq (find-partition-for-row db "events_0_100" (vector 10 "us"))
               "events_0_100_us" "intermediate -> leaf us")
    (assert-eq (find-partition-for-row db "events_0_100" (vector 10 "eu"))
               "events_0_100_eu" "intermediate -> leaf eu")
    ;; IF NOT EXISTS idempotency on existing sub-partitioned table
    (exec-create-table db (asql.sql:make-stmt-create-table
                           :name "events_0_100" :columns nil :if-not-exists t
                           :partition-of "events"
                           :partition-bound '(:kind :from-to :from (0) :to (100))
                           :partition-by '(:strategy :list :keys ("region"))))
    ;; Rollback when register-partitioned-table fails (bad strategy / 2-key list)
    (assert-sqlstate
     (lambda ()
       (exec-create-table db (asql.sql:make-stmt-create-table
                              :name "events_bad_sub" :columns nil :if-not-exists nil
                              :partition-of "events"
                              :partition-bound '(:kind :from-to :from (100) :to (200))
                              :partition-by '(:strategy :list :keys ("id" "region")))))
     "42601" "invalid list multi-key sub-partition")
    (assert-true (null (find-table db "events_bad_sub")) "rolled back physical table")
    (assert-true (null (find-partition-def db "events_bad_sub")) "no stale pdef")
    (assert-eq (length (asql-partition-def-children (find-partition-def db "events")))
               1 "parent children unchanged after rollback")
    ;; Missing key column rollback
    (assert-sqlstate
     (lambda ()
       (exec-create-table db (asql.sql:make-stmt-create-table
                              :name "events_bad_col" :columns nil :if-not-exists nil
                              :partition-of "events"
                              :partition-bound '(:kind :from-to :from (200) :to (300))
                              :partition-by '(:strategy :range :keys ("nonexistent")))))
     "42703" "missing key col sub-partition")
    (assert-true (null (find-table db "events_bad_col")) "rolled back missing-col table")
    (assert-eq (length (asql-partition-def-children (find-partition-def db "events")))
               1 "parent children unchanged after missing-col rollback")
    ;; TEMP sub-partitioned table
    (let ((troot (asql.sql:make-stmt-create-table
                  :name "tev" :columns cols :temp t :if-not-exists nil
                  :partition-by '(:strategy :range :keys ("id"))))
          (tsub (asql.sql:make-stmt-create-table
                 :name "tev_sub" :columns nil :temp t :if-not-exists nil
                 :partition-of "tev"
                 :partition-bound '(:kind :from-to :from (0) :to (10))
                 :partition-by '(:strategy :hash :keys ("id")))))
      (exec-create-table db troot)
      (exec-create-table db tsub)
      (assert-eq (asql-partition-def-strategy (find-partition-def db "pg_temp.tev_sub"))
                 :hash "temp sub-partition strategy"))
    (format t "OK SUBPART_CREATE~%")))
'''
        )
        self.assertIn("OK SUBPART_CREATE", out)

    def test_exec_drop_table_partition_cleanup(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (let* ((cols (list (asql.sql:make-col-def :name "id" :type "integer" :type-given t)
                     (asql.sql:make-col-def :name "region" :type "text" :type-given t)))
         (root (asql.sql:make-stmt-create-table
                :name "orders" :columns cols :if-not-exists nil
                :partition-by '(:strategy :range :keys ("id"))))
         (sub1 (asql.sql:make-stmt-create-table
                :name "orders_s1" :columns nil :if-not-exists nil
                :partition-of "orders"
                :partition-bound '(:kind :from-to :from (0) :to (100))
                :partition-by '(:strategy :list :keys ("region"))))
         (leaf1 (asql.sql:make-stmt-create-table
                 :name "orders_s1_us" :columns nil :if-not-exists nil
                 :partition-of "orders_s1"
                 :partition-bound '(:kind :in :values ("us"))))
         (leaf2 (asql.sql:make-stmt-create-table
                 :name "orders_s1_eu" :columns nil :if-not-exists nil
                 :partition-of "orders_s1"
                 :partition-bound '(:kind :in :values ("eu"))))
         (sub2 (asql.sql:make-stmt-create-table
                :name "orders_s2" :columns nil :if-not-exists nil
                :partition-of "orders"
                :partition-bound '(:kind :from-to :from (100) :to (200)))))
    (exec-create-table db root)
    (exec-create-table db sub1)
    (exec-create-table db leaf1)
    (exec-create-table db leaf2)
    (exec-create-table db sub2)
    ;; 1. Dropping leaf detaches it from sub1, leaves sub1 & other leaf intact
    (exec-sql db "DROP TABLE orders_s1_us")
    (assert-true (null (find-table db "orders_s1_us")) "leaf1 dropped")
    (assert-true (not (null (find-table db "orders_s1"))) "sub1 intact")
    (assert-eq (length (asql-partition-def-children (find-partition-def db "orders_s1")))
               1 "sub1 has 1 child left")
    ;; 2. Dropping intermediate sub1 drops leaf2 and detaches sub1 from root
    (exec-sql db "DROP TABLE orders_s1")
    (assert-true (null (find-table db "orders_s1")) "sub1 dropped")
    (assert-true (null (find-table db "orders_s1_eu")) "leaf2 dropped with sub1")
    (assert-true (null (find-partition-def db "orders_s1")) "sub1 pdef cleared")
    (assert-eq (length (asql-partition-def-children (find-partition-def db "orders")))
               1 "root has 1 child left (sub2)")
    ;; 3. Failed DROP TABLE (dependent view 2BP01) leaves S151 intact
    (exec-sql db "CREATE VIEW v_orders AS SELECT id FROM orders")
    (assert-sqlstate (lambda () (exec-sql db "DROP TABLE orders")) "2BP01" "restricted by view")
    (assert-true (not (null (find-table db "orders"))) "orders still exists")
    (assert-true (not (null (find-table db "orders_s2"))) "orders_s2 still exists")
    (assert-true (not (null (find-partition-def db "orders"))) "orders pdef still exists")
    ;; 4. DROP TABLE ... CASCADE drops view, root, sub2, and clears S151 catalog
    (exec-sql db "DROP TABLE orders CASCADE")
    (assert-true (null (find-table db "orders")) "orders dropped")
    (assert-true (null (find-table db "orders_s2")) "orders_s2 dropped")
    (assert-true (null (find-partition-def db "orders")) "orders pdef cleared")
    ;; 5. Direct exec-pg-drop-table call does not deadlock
    (exec-create-table db (asql.sql:make-stmt-create-table
                           :name "p_direct" :columns cols :if-not-exists nil
                           :partition-by '(:strategy :range :keys ("id"))))
    (exec-pg-drop-table db (make-stmt-drop-table :name "p_direct" :if-exists nil))
    (assert-true (null (find-table db "p_direct")) "direct drop removed table")
    (assert-true (null (find-partition-def db "p_direct")) "direct drop removed pdef")
    (format t "OK DROP_CLEANUP~%")))
'''
        )
        self.assertIn("OK DROP_CLEANUP", out)

    def test_gs_lateral_recognizer_checks_in_range_and_can_step(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE t1 (id INT, x INT)")
  ;; Real generate_series() implicit lateral still prepares cleanly
  (let* ((q-ok (first (asql.sql:parse-sql-all
                       "SELECT t1.id, g FROM t1, generate_series(1, t1.x) AS g")))
         (cols (prepare-query q-ok db nil nil)))
    (assert-eq cols '("id" "g") "real gs lateral cols"))
  ;; Spoofed CTE with __asql_gs_p / __asql_gs_r / __asql_gs_step but lacking
  ;; __asql_gs_in_range and __asql_gs_can_step must fail 42703
  (let ((q-spoof (first (asql.sql:parse-sql-all
                         "SELECT t1.id, s.v FROM t1, (WITH RECURSIVE __asql_gs_p(s, e, st) AS (SELECT t1.x, t1.x, __asql_gs_step(t1.x, t1.x, 1)), __asql_gs_r(v, e, st) AS (SELECT s, e, st FROM __asql_gs_p UNION ALL SELECT v + st, e, st FROM __asql_gs_r WHERE v < e) SELECT v FROM __asql_gs_r) s"))))
    (assert-sqlstate (lambda () (prepare-query q-spoof db nil nil))
                     "42703" "spoofed gs CTE rejected"))
  (format t "OK GS_RECOGNIZER~%"))
'''
        )
        self.assertIn("OK GS_RECOGNIZER", out)

    def test_sqlite_dialect_parity(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE plain_t (id INTEGER PRIMARY KEY, v TEXT)")
  (exec-sql db "DROP TABLE plain_t")
  (assert-true (null (find-table db "plain_t")) "sqlite plain drop")
  (assert-unsupported
   (lambda ()
     (exec-create-table db (asql.sql:make-stmt-create-table
                            :name "sub_p" :columns nil :if-not-exists nil
                            :partition-of "p"
                            :partition-bound '(:kind :from-to :from (0) :to (10))
                            :partition-by '(:strategy :list :keys ("v")))))
   "sqlite sub-partition")
  (format t "OK SQLITE_PARITY~%"))
''',
            dialect="sqlite",
        )
        self.assertIn("OK SQLITE_PARITY", out)


if __name__ == "__main__":
    unittest.main()
