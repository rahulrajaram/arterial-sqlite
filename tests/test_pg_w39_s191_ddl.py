#!/usr/bin/env python3
"""Wave 39 S191 tests: PostgreSQL partition-aware DROP TABLE catalog cleanup.

Covers src/exec/ddl.lisp helpers layered atop S151 partitioning catalog and
S182 partition DDL helpers:
1. Dropping a partitioned parent (single-level and multi-level sub-partitioned)
   without CASCADE removes the parent table, all descendant tables, and all
   S151 partition catalog entries.
2. Dropping a child partition directly without CASCADE succeeds (matching
   PG 17.12), detaches it immutably from its parent, and leaves siblings and
   routing intact; dropping a sub-partitioned child also cleans up its own
   descendants.
3. Multi-table DROP TABLE parent, child and IF EXISTS idempotency.
4. Error atomicity: dependent view blocks DROP TABLE parent without CASCADE
   (2BP01) without touching S151 catalog; CASCADE drops view, tables, and catalog.
5. Schema scoping: unpartitioned pg_temp table shadowing partitioned public
   table drops only temp table; temp partitioned trees clean *db-temp-partitions*.
6. Transaction atomicity: BEGIN / SAVEPOINT / ROLLBACK TO SAVEPOINT / ROLLBACK /
   COMMIT preserve immutable ASQL-PARTITION-DEF snapshots.
7. Direct helpers: pg-collect-partition-descendants and
   pg-cleanup-partition-on-drop (including explicit :temp after table removal).
8. SQLite dialect parity.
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


class TestW39S191PartitionDrop(unittest.TestCase):
    def test_drop_parent_and_child_semantics(self) -> None:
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
           (asql.sql:parse-sql sql))
         (exec-sql (db sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
  (let ((db (open-db ":memory:")))
    ;; 1. Drop child partition directly (no CASCADE) detaches from parent
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TABLE orders (region text NOT NULL, amt int)") :list '("region"))
    (exec-pg-create-partition-of
     db "orders_us" "orders"
     (make-asql-partition-bound :kind :values :values '("US")))
    (exec-pg-create-partition-of
     db "orders_eu" "orders"
     (make-asql-partition-bound :kind :values :values '("EU")))
    (assert-true (string= (find-partition-for-row db "orders" '("US")) "orders_us")
                 "US routed before drop")
    (let ((res (exec-pg-drop-table db (parse-stmt "DROP TABLE orders_us"))))
      (assert-true (string= (exec-result-tag res) "DROP TABLE") "drop child tag"))
    (assert-true (null (find-table db "orders_us")) "child table dropped")
    (assert-true (not (null (find-table db "orders"))) "parent table preserved")
    (assert-true (not (null (find-partition-def db "orders"))) "parent pdef preserved")
    (assert-true (= (length (asql-partition-def-children (find-partition-def db "orders"))) 1)
                 "only EU child remains")
    (assert-true (string= (find-partition-for-row db "orders" '("EU")) "orders_eu")
                 "EU sibling still routes")
    (assert-sqlstate
     (lambda () (find-partition-for-row db "orders" '("US")))
     "23514" "dropped US child no longer routed")

    ;; 2. Drop partitioned parent (multi-level sub-partitioned) without CASCADE
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TABLE events (yr int NOT NULL, tag text)") :range '("yr"))
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TABLE events_2025 (yr int NOT NULL, tag text)") :list '("tag"))
    (exec-pg-attach-partition
     db "events" "events_2025"
     (make-asql-partition-bound :kind :range :from '(2025) :to '(2026)))
    (exec-pg-create-partition-of
     db "events_2025_a" "events_2025"
     (make-asql-partition-bound :kind :values :values '("a")))
    (let ((descs (pg-collect-partition-descendants db "events")))
      (assert-true (and (member '("events_2025_a" . nil) descs :test #'equal)
                        (member '("events_2025" . nil) descs :test #'equal))
                   "descendants collected"))
    ;; Drop mid sub-partitioned child first on a separate tree to verify detach + cascade
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TABLE sub_root (yr int NOT NULL, tag text)") :range '("yr"))
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TABLE sub_mid (yr int NOT NULL, tag text)") :list '("tag"))
    (exec-pg-attach-partition
     db "sub_root" "sub_mid"
     (make-asql-partition-bound :kind :range :from '(2025) :to '(2026)))
    (exec-pg-create-partition-of
     db "sub_leaf" "sub_mid"
     (make-asql-partition-bound :kind :values :values '("x")))
    (exec-pg-drop-table db (parse-stmt "DROP TABLE sub_mid"))
    (assert-true (null (find-table db "sub_mid")) "sub_mid dropped")
    (assert-true (null (find-table db "sub_leaf")) "sub_leaf dropped with sub_mid")
    (assert-true (null (find-partition-def db "sub_mid")) "sub_mid pdef removed")
    (assert-true (null (asql-partition-def-children (find-partition-def db "sub_root")))
                 "sub_mid detached from sub_root")

    ;; Now drop events root without CASCADE
    (exec-pg-drop-table db (parse-stmt "DROP TABLE events"))
    (assert-true (null (find-table db "events")) "events dropped")
    (assert-true (null (find-table db "events_2025")) "events_2025 dropped")
    (assert-true (null (find-table db "events_2025_a")) "events_2025_a dropped")
    (assert-true (null (find-partition-def db "events")) "events pdef removed")
    (assert-true (null (find-partition-def db "events_2025")) "events_2025 pdef removed")

    ;; 3. Multi-table DROP TABLE parent, child (no duplicate expansion) + IF EXISTS + 42P01
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TABLE both_p (k int)") :range '("k"))
    (exec-pg-create-partition-of
     db "both_c" "both_p"
     (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (with-type-catalog-lock
      (multiple-value-bind (resolved expanded)
          (%pg-expand-drop-table-names-locked db '("both_p" "both_c"))
        (assert-true (= (length resolved) 2) "resolved has exactly parent and child")
        (assert-true (= (length expanded) 2) "DROP TABLE parent, child does not duplicate child")))
    (exec-pg-drop-table db (parse-stmt "DROP TABLE both_p, both_c"))
    (assert-true (and (null (find-table db "both_p"))
                      (null (find-table db "both_c"))
                      (null (find-partition-def db "both_p")))
                 "multi-table parent+child drop clean")
    (assert-true (string= (exec-result-tag
                           (exec-pg-drop-table db (parse-stmt "DROP TABLE IF EXISTS ghost_t")))
                          "DROP TABLE")
                 "IF EXISTS succeeds")
    (assert-sqlstate
     (lambda () (exec-pg-drop-table db (parse-stmt "DROP TABLE ghost_t")))
     "42P01" "missing table raises 42P01")

    ;; 4. Dependent view on child blocks DROP TABLE parent without CASCADE (2BP01)
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TABLE vp (k int)") :range '("k"))
    (exec-pg-create-partition-of
     db "vc" "vp"
     (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (exec-sql db "CREATE VIEW v_on_vc AS SELECT k FROM vc")
    (assert-sqlstate
     (lambda () (exec-pg-drop-table db (parse-stmt "DROP TABLE vp")))
     "2BP01" "dependent view on child blocks DROP TABLE parent")
    (assert-true (and (not (null (find-table db "vp")))
                      (not (null (find-table db "vc")))
                      (not (null (find-partition-def db "vp"))))
                 "failed drop leaves tables and catalog intact")
    (exec-pg-drop-table db (parse-stmt "DROP TABLE vp CASCADE"))
    (assert-true (and (null (find-table db "vp"))
                      (null (find-table db "vc"))
                      (null (find-partition-def db "vp")))
                 "CASCADE drops view, parent, child, and catalog")

    (format t "DROP_SEMANTICS_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("DROP_SEMANTICS_OK", out)

    def test_scoping_shadowing_tx_and_direct_helpers(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (parse-stmt (sql)
           (asql.sql:parse-sql sql))
         (exec-sql (db sql)
           (exec-statement-1 db (asql.sql:parse-sql sql) nil)))
  (let ((db (open-db ":memory:")))
    ;; 1. Unpartitioned temp table shadows partitioned public table
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TABLE sh (k int)") :range '("k"))
    (exec-pg-create-partition-of
     db "sh_c" "sh"
     (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (exec-sql db "CREATE TEMP TABLE sh (k int)")
    (exec-pg-drop-table db (parse-stmt "DROP TABLE sh"))
    (assert-true (null (gethash "sh" (asql-db-temp-tables db))) "temp shadow dropped")
    (assert-true (not (null (find-table db "public.sh"))) "public.sh preserved")
    (assert-true (not (null (find-table db "public.sh_c"))) "public.sh_c preserved")
    (assert-true (not (null (find-partition-def db "public.sh"))) "public.sh pdef preserved")

    ;; 2. Temp partitioned parent + temp child
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TEMP TABLE tp (k int)") :range '("k"))
    (exec-pg-create-partition-of
     db "tc" "pg_temp.tp"
     (make-asql-partition-bound :kind :range :from '(0) :to '(10))
     :temp t)
    (exec-pg-drop-table db (parse-stmt "DROP TABLE pg_temp.tp"))
    (assert-true (null (gethash "tp" (asql-db-temp-tables db))) "temp parent dropped")
    (assert-true (null (gethash "tc" (asql-db-temp-tables db))) "temp child dropped")
    (assert-true (null (find-partition-def db "pg_temp.tp")) "temp pdef removed")

    ;; 3. Direct pg-cleanup-partition-on-drop with explicit :temp after table removal
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TEMP TABLE tp2 (k int)") :range '("k"))
    (remhash "tp2" (asql-db-temp-tables db))
    (pg-cleanup-partition-on-drop db "tp2" :temp t)
    (assert-true (null (find-partition-def db "pg_temp.tp2"))
                 "explicit :temp cleans up after table hash removal")

    ;; 4. Transaction SAVEPOINT / ROLLBACK TO SAVEPOINT / ROLLBACK / COMMIT
    (exec-pg-create-partitioned-table
     db (parse-stmt "CREATE TABLE txp (k int)") :range '("k"))
    (exec-pg-create-partition-of
     db "txp_c1" "txp"
     (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (exec-pg-create-partition-of
     db "txp_c2" "txp"
     (make-asql-partition-bound :kind :range :from '(10) :to '(20)))

    (exec-sql db "BEGIN")
    (exec-sql db "SAVEPOINT s1")
    (exec-pg-drop-table db (parse-stmt "DROP TABLE txp_c1"))
    (assert-true (null (find-table db "txp_c1")) "txp_c1 dropped inside savepoint")
    (assert-true (= (length (asql-partition-def-children (find-partition-def db "txp"))) 1)
                 "only txp_c2 remains inside savepoint")
    (exec-sql db "ROLLBACK TO SAVEPOINT s1")
    (assert-true (not (null (find-table db "txp_c1"))) "txp_c1 restored by savepoint rollback")
    (assert-true (string= (find-partition-for-row db "txp" '(5)) "txp_c1")
                 "txp_c1 routing restored by savepoint rollback")
    (exec-pg-drop-table db (parse-stmt "DROP TABLE txp"))
    (assert-true (null (find-partition-def db "txp")) "txp pdef dropped inside tx")
    (exec-sql db "ROLLBACK")
    (assert-true (and (not (null (find-table db "txp")))
                      (not (null (find-table db "txp_c1")))
                      (not (null (find-table db "txp_c2")))
                      (= (length (asql-partition-def-children (find-partition-def db "txp"))) 2))
                 "full rollback restores parent, children, and pdef")

    (exec-sql db "BEGIN")
    (exec-pg-drop-table db (parse-stmt "DROP TABLE txp"))
    (exec-sql db "COMMIT")
    (assert-true (and (null (find-table db "txp"))
                      (null (find-table db "txp_c1"))
                      (null (find-partition-def db "txp")))
                 "committed drop persists")

    (format t "SCOPING_TX_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("SCOPING_TX_OK", out)

    def test_sqlite_dialect_parity(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:"))
      (hit nil))
  (handler-case (exec-pg-drop-table db (asql.sql:parse-sql "DROP TABLE foo"))
    (sql-unsupported-error () (setq hit t)))
  (unless (and hit
               (null (pg-collect-partition-descendants db "foo"))
               (null (pg-cleanup-partition-on-drop db "foo")))
    (error "ASSERT-FAIL: sqlite parity failed"))
  (format t "SQLITE_PARITY_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("SQLITE_PARITY_OK", out)


if __name__ == "__main__":
    unittest.main()
