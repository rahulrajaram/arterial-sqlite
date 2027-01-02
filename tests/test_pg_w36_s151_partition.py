#!/usr/bin/env python3
"""Wave 36 S151 tests: PostgreSQL declarative partitioning catalog helpers.

Covers src/exec/ddl.lisp:
1. asql-partition-def / asql-partition-bound structs & catalog registration
   - RANGE, LIST, HASH strategies, schema scoping, error SQLSTATEs
2. Column compatibility validation on exec-attach-partition (42804 / 42P17 / 42P01)
3. Bound validation & overlap detection (42P17):
   - LIST values (including NULL), duplicate DEFAULT
   - RANGE half-open [from, to), adjacency allowed, :minvalue/:maxvalue, multi-col,
     empty range, NULL in bound, wrong arity
   - HASH modulus/remainder overlap via gcd (4/0 vs 2/0 overlaps; 4/0 vs 2/1 ok),
     DEFAULT rejected on HASH
4. Existing row constraint enforcement on attach (23514, atomic):
   - child has out-of-bound row
   - existing DEFAULT partition has row that would move into new partition
   - new DEFAULT partition has row matching existing non-default partition
5. find-partition-for-row routing for LIST, RANGE, HASH, DEFAULT, and missing -> 23514
   (both row vector and key-value list forms)
6. exec-detach-partition and missing-child error (42P17)
7. Transaction ROLLBACK and SAVEPOINT / ROLLBACK TO SAVEPOINT / COMMIT atomicity
8. SQLite dialect parity (sql-unsupported-error for mutating helpers)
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


class TestW36S151PartitionCatalog(unittest.TestCase):
    def test_registration_list_range_hash_and_routing(self) -> None:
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
    ;; 1. Registration validation
    (assert-sqlstate
     (lambda () (register-partitioned-table db "no_such_tbl" :range '("id")))
     "42P01" "missing parent table")
    (assert-sqlstate
     (lambda () (register-partitioned-table db "pg_catalog.x" :range '("id")))
     "42501" "pg_catalog denied")
    (assert-sqlstate
     (lambda () (register-partitioned-table db "unknown_s.x" :range '("id")))
     "3F000" "unknown schema")
    (assert-sqlstate
     (lambda () (register-partitioned-table db "public.x" :range '("id") :temp t))
     "42601" "temp in public")

    (exec-sql db "CREATE TABLE regions (id INT NOT NULL, region TEXT, amount INT)")
    (assert-sqlstate
     (lambda () (register-partitioned-table db "regions" :bogus '("region")))
     "42601" "invalid strategy")
    (assert-sqlstate
     (lambda () (register-partitioned-table db "regions" :list nil))
     "42601" "empty key cols")
    (assert-sqlstate
     (lambda () (register-partitioned-table db "regions" :list '("region" "id")))
     "42601" "list multi-col denied")
    (assert-sqlstate
     (lambda () (register-partitioned-table db "regions" :list '("no_col")))
     "42703" "missing key col")

    ;; 2. LIST partitioning (with NULL and DEFAULT)
    (let ((pdef (register-partitioned-table db "regions" :list '("REGION"))))
      (assert-true (eq (asql-partition-def-strategy pdef) :list) "list strategy")
      (assert-true (equal (asql-partition-def-key-cols pdef) '("region")) "lowercased key"))
    (assert-true (not (null (find-partition-def db "REGIONS"))) "case-insensitive find")
    (assert-sqlstate
     (lambda () (register-partitioned-table db "regions" :list '("region")))
     "42P17" "duplicate registration")

    (exec-sql db "CREATE TABLE regions_us (id INT NOT NULL, region TEXT, amount INT)")
    (exec-sql db "CREATE TABLE regions_eu (id INT NOT NULL, region TEXT, amount INT)")
    (exec-sql db "CREATE TABLE regions_def (id INT NOT NULL, region TEXT, amount INT)")
    (exec-sql db "CREATE TABLE regions_bad_cols (id INT NOT NULL, region TEXT)")
    (exec-sql db "CREATE TABLE regions_bad_type (id INT NOT NULL, region INT, amount INT)")
    (exec-sql db "CREATE TABLE regions_bad_nn (id INT, region TEXT, amount INT)")

    ;; Column compatibility checks
    (assert-sqlstate
     (lambda () (exec-attach-partition db "regions" "regions"
                  (make-asql-partition-bound :kind :values :values '("us"))))
     "42P17" "self-attach denied")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "regions" "no_child"
                  (make-asql-partition-bound :kind :values :values '("us"))))
     "42P01" "missing child")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "regions" "regions_bad_cols"
                  (make-asql-partition-bound :kind :values :values '("us"))))
     "42804" "col count mismatch")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "regions" "regions_bad_type"
                  (make-asql-partition-bound :kind :values :values '("us"))))
     "42804" "col type mismatch")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "regions" "regions_bad_nn"
                  (make-asql-partition-bound :kind :values :values '("us"))))
     "42P17" "missing NOT NULL on child")

    ;; Attach LIST partitions
    (exec-attach-partition db "regions" "regions_us"
      (make-asql-partition-bound :kind :values :values '("us" "ca")))
    (assert-sqlstate
     (lambda () (exec-attach-partition db "regions" "regions_us"
                  (make-asql-partition-bound :kind :values :values '("mx"))))
     "42P17" "already attached")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "regions" "regions_eu"
                  (make-asql-partition-bound :kind :values :values '("eu" "us"))))
     "42P17" "overlapping LIST value")
    (exec-attach-partition db "regions" "regions_eu"
      (make-asql-partition-bound :kind :values :values (list "eu" +sql-null+)))

    ;; Routing before DEFAULT
    (assert-true (string= (find-partition-for-row db "regions" #(1 "us" 10)) "regions_us")
                 "route vector us")
    (assert-true (string= (find-partition-for-row db "regions" '("eu")) "regions_eu")
                 "route list eu")
    (assert-true (string= (find-partition-for-row db "regions" (list +sql-null+)) "regions_eu")
                 "route list NULL")
    (assert-sqlstate
     (lambda () (find-partition-for-row db "regions" '("apac")))
     "23514" "missing LIST partition -> 23514")

    ;; Attach DEFAULT and verify fallback
    (exec-attach-partition db "regions" "regions_def"
      (make-asql-partition-bound :kind :default))
    (assert-true (string= (find-partition-for-row db "regions" '("apac")) "regions_def")
                 "route fallback default")

    ;; Duplicate DEFAULT rejected
    (exec-sql db "CREATE TABLE regions_def2 (id INT NOT NULL, region TEXT, amount INT)")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "regions" "regions_def2"
                  (make-asql-partition-bound :kind :default)))
     "42P17" "duplicate DEFAULT")

    ;; NULL overlap rejected
    (exec-sql db "CREATE TABLE regions_null2 (id INT NOT NULL, region TEXT, amount INT)")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "regions" "regions_null2"
                  (make-asql-partition-bound :kind :values :values (list +sql-null+))))
     "42P17" "overlapping NULL LIST bound")

    ;; 3. RANGE partitioning (half-open, adjacent, :minvalue/:maxvalue, multi-col)
    (exec-sql db "CREATE TABLE sales (yr INT, mo INT, amt INT)")
    (register-partitioned-table db "sales" :range '("yr" "mo"))
    (exec-sql db "CREATE TABLE sales_old (yr INT, mo INT, amt INT)")
    (exec-sql db "CREATE TABLE sales_2025_h1 (yr INT, mo INT, amt INT)")
    (exec-sql db "CREATE TABLE sales_2025_h2 (yr INT, mo INT, amt INT)")
    (exec-sql db "CREATE TABLE sales_bad (yr INT, mo INT, amt INT)")

    (assert-sqlstate
     (lambda () (exec-attach-partition db "sales" "sales_bad"
                  (make-asql-partition-bound :kind :range :from '(2025) :to '(2026))))
     "42P17" "range arity mismatch")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "sales" "sales_bad"
                  (make-asql-partition-bound :kind :range :from '(2025 7) :to '(2025 7))))
     "42P17" "empty range")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "sales" "sales_bad"
                  (make-asql-partition-bound :kind :range :from (list 2025 +sql-null+) :to '(2025 7))))
     "42P17" "NULL in range bound")

    (exec-attach-partition db "sales" "sales_old"
      (make-asql-partition-bound :kind :range :from '(:minvalue :minvalue) :to '(2025 1)))
    (exec-attach-partition db "sales" "sales_2025_h1"
      (make-asql-partition-bound :kind :range :from '(2025 1) :to '(2025 7)))
    ;; Adjacent [2025,7) .. [2026,1) must succeed
    (exec-attach-partition db "sales" "sales_2025_h2"
      (make-asql-partition-bound :kind :range :from '(2025 7) :to '(2026 1)))
    ;; Overlapping [2025,6) .. [2025,8) must fail
    (assert-sqlstate
     (lambda () (exec-attach-partition db "sales" "sales_bad"
                  (make-asql-partition-bound :kind :range :from '(2025 6) :to '(2025 8))))
     "42P17" "overlapping RANGE bound")

    (assert-true (string= (find-partition-for-row db "sales" #(2020 5 100)) "sales_old")
                 "range minvalue")
    (assert-true (string= (find-partition-for-row db "sales" '(2025 1)) "sales_2025_h1")
                 "range lower inclusive")
    (assert-true (string= (find-partition-for-row db "sales" '(2025 7)) "sales_2025_h2")
                 "range upper exclusive rolls to next")
    (assert-sqlstate
     (lambda () (find-partition-for-row db "sales" '(2026 1)))
     "23514" "out of range -> 23514")
    (assert-sqlstate
     (lambda () (find-partition-for-row db "sales" (list 2025 +sql-null+)))
     "23514" "NULL in range key with no default -> 23514")

    ;; 4. HASH partitioning (exact gcd overlap check)
    (exec-sql db "CREATE TABLE items (id INT, val TEXT)")
    (register-partitioned-table db "items" :hash '("id"))
    (exec-sql db "CREATE TABLE items_p0 (id INT, val TEXT)")
    (exec-sql db "CREATE TABLE items_p1 (id INT, val TEXT)")
    (exec-sql db "CREATE TABLE items_p2 (id INT, val TEXT)")
    (exec-sql db "CREATE TABLE items_bad (id INT, val TEXT)")

    (assert-sqlstate
     (lambda () (exec-attach-partition db "items" "items_bad"
                  (make-asql-partition-bound :kind :default)))
     "42P17" "DEFAULT forbidden on HASH")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "items" "items_bad"
                  (make-asql-partition-bound :kind :hash :modulus 0 :remainder 0)))
     "42P17" "modulus < 1")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "items" "items_bad"
                  (make-asql-partition-bound :kind :hash :modulus 4 :remainder 4)))
     "42P17" "remainder >= modulus")

    (exec-attach-partition db "items" "items_p0"
      (make-asql-partition-bound :kind :hash :modulus 4 :remainder 0))
    ;; (mod 2, rem 0) overlaps (mod 4, rem 0) since gcd(2,4)=2 | (0-0)
    (assert-sqlstate
     (lambda () (exec-attach-partition db "items" "items_bad"
                  (make-asql-partition-bound :kind :hash :modulus 2 :remainder 0)))
     "42P17" "hash overlap gcd")
    ;; (mod 2, rem 1) does NOT overlap (mod 4, rem 0) since gcd(2,4)=2 does not divide -1
    (exec-attach-partition db "items" "items_p1"
      (make-asql-partition-bound :kind :hash :modulus 2 :remainder 1))
    (exec-attach-partition db "items" "items_p2"
      (make-asql-partition-bound :kind :hash :modulus 4 :remainder 2))
    ;; Every integer key must now map to one of the 3 partitions
    (dotimes (i 20)
      (let ((target (find-partition-for-row db "items" (vector i "x"))))
        (assert-true (member target '("items_p0" "items_p1" "items_p2") :test #'string=)
                     (format nil "unexpected hash target ~S for ~D" target i))))

    (format t "ALL_PART_ROUTING_TESTS_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("ALL_PART_ROUTING_TESTS_OK", out)

    def test_existing_rows_detach_scoping_and_tx(self) -> None:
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
    ;; 1. Existing row validation on attach (23514)
    (exec-sql db "CREATE TABLE logs (k INT, msg TEXT)")
    (register-partitioned-table db "logs" :range '("k"))
    (exec-sql db "CREATE TABLE logs_1 (k INT, msg TEXT)")
    (exec-sql db "INSERT INTO logs_1 VALUES (10, 'ok'), (25, 'out')")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "logs" "logs_1"
                  (make-asql-partition-bound :kind :range :from '(1) :to '(20))))
     "23514" "child row violates bound")
    (assert-true (null (asql-partition-def-children (find-partition-def db "logs")))
                 "atomic rollback on child row violation")

    ;; DEFAULT conflict when attaching non-default partition
    (exec-sql db "CREATE TABLE logs_def (k INT, msg TEXT)")
    (exec-sql db "INSERT INTO logs_def VALUES (15, 'in-new-range')")
    (exec-attach-partition db "logs" "logs_def"
      (make-asql-partition-bound :kind :default))
    (exec-sql db "CREATE TABLE logs_ok (k INT, msg TEXT)")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "logs" "logs_ok"
                  (make-asql-partition-bound :kind :range :from '(10) :to '(20))))
     "23514" "default row would move to new partition")
    (assert-true (= (length (asql-partition-def-children (find-partition-def db "logs"))) 1)
                 "only default remains after 23514")

    ;; Detach default, attach logs_ok, then attaching logs_def must fail because 15 matches logs_ok
    (exec-detach-partition db "logs" "logs_def")
    (assert-sqlstate
     (lambda () (exec-detach-partition db "logs" "logs_def"))
     "42P17" "detach non-attached child")
    (exec-attach-partition db "logs" "logs_ok"
      (make-asql-partition-bound :kind :range :from '(10) :to '(20)))
    (assert-sqlstate
     (lambda () (exec-attach-partition db "logs" "logs_def"
                  (make-asql-partition-bound :kind :default)))
     "23514" "new default contains row matching existing partition")

    ;; 2. pg_temp shadows public
    (exec-sql db "CREATE TEMP TABLE logs (k INT, msg TEXT)")
    (register-partitioned-table db "pg_temp.logs" :list '("k"))
    (assert-true (eq (asql-partition-def-strategy (find-partition-def db "logs")) :list)
                 "temp shadows public")
    (assert-true (eq (asql-partition-def-strategy (find-partition-def db "public.logs")) :range)
                 "explicit public.logs")

    ;; 3. Transaction ROLLBACK & SAVEPOINT atomicity
    (exec-sql db "CREATE TABLE txp (id INT)")
    (exec-sql db "CREATE TABLE txp_c1 (id INT)")
    (exec-sql db "BEGIN")
    (register-partitioned-table db "txp" :range '("id"))
    (assert-true (not (null (find-partition-def db "txp"))) "visible in tx")
    (exec-sql db "ROLLBACK")
    (assert-true (null (find-partition-def db "txp")) "rolled back")

    (exec-sql db "BEGIN")
    (register-partitioned-table db "txp" :range '("id"))
    (exec-attach-partition db "txp" "txp_c1"
      (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (exec-sql db "SAVEPOINT s1")
    (exec-detach-partition db "txp" "txp_c1")
    (assert-true (null (asql-partition-def-children (find-partition-def db "txp")))
                 "detached inside savepoint")
    (exec-sql db "ROLLBACK TO SAVEPOINT s1")
    (assert-true (= (length (asql-partition-def-children (find-partition-def db "txp"))) 1)
                 "child restored by rollback to savepoint")
    (exec-sql db "COMMIT")
    (assert-true (string= (find-partition-for-row db "txp" '(5)) "txp_c1")
                 "persists after commit")

    (format t "ALL_PART_TX_TESTS_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("ALL_PART_TX_TESTS_OK", out)

    def test_sqlite_dialect_rejects_partition_helpers(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:"))
      (r-err nil)
      (a-err nil)
      (d-err nil))
  (handler-case (register-partitioned-table db "t" :range '("id"))
    (sql-unsupported-error () (setq r-err t)))
  (handler-case (exec-attach-partition db "t" "c"
                  (make-asql-partition-bound :kind :default))
    (sql-unsupported-error () (setq a-err t)))
  (handler-case (exec-detach-partition db "t" "c")
    (sql-unsupported-error () (setq d-err t)))
  (unless (and r-err a-err d-err (null (find-partition-def db "t")))
    (error "expected sql-unsupported-error in sqlite dialect"))
  (format t "SQLITE_PARITY_OK~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("SQLITE_PARITY_OK", out)

    def test_astra_audit_regressions(self) -> None:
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
    ;; P1 #1: unpartitioned TEMP table shadows public partitioned table
    (exec-sql db "CREATE TABLE sh_tbl (k INT)")
    (register-partitioned-table db "sh_tbl" :range '("k"))
    (exec-sql db "CREATE TEMP TABLE sh_tbl (k INT)")
    (assert-true (null (find-partition-def db "sh_tbl"))
                 "unpartitioned temp table must shadow public partitioned table")
    (assert-true (not (null (find-partition-def db "public.sh_tbl")))
                 "explicit public.sh_tbl still visible")
    (assert-sqlstate (lambda () (find-partition-for-row db "sh_tbl" '(1)))
                     "42P17" "find-partition-for-row shadowed by unpartitioned temp")
    (assert-sqlstate (lambda () (exec-detach-partition db "sh_tbl" "x"))
                     "42P17" "detach shadowed by unpartitioned temp")

    ;; P2 #6: :temp t rejects public-only table
    (exec-sql db "CREATE TABLE pub_only (k INT)")
    (assert-sqlstate
     (lambda () (register-partitioned-table db "pub_only" :range '("k") :temp t))
     "42P01" ":temp t must require table in db-temp-tables")

    ;; P1 #2: child schema identity & cross-persistence rejection
    (exec-sql db "CREATE TABLE perm_p (k INT)")
    (register-partitioned-table db "perm_p" :range '("k"))
    (exec-sql db "CREATE TEMP TABLE temp_c (k INT)")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "perm_p" "temp_c"
                  (make-asql-partition-bound :kind :range :from '(0) :to '(10))))
     "42P17" "perm parent rejects temp child")
    (exec-sql db "CREATE TEMP TABLE temp_p (k INT)")
    (register-partitioned-table db "pg_temp.temp_p" :range '("k"))
    (exec-sql db "CREATE TABLE perm_c (k INT)")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "pg_temp.temp_p" "perm_c"
                  (make-asql-partition-bound :kind :range :from '(0) :to '(10))))
     "42P17" "temp parent rejects perm child")
    ;; Same-persistence temp->temp works and records child-temp-p = T
    (exec-attach-partition db "pg_temp.temp_p" "pg_temp.temp_c"
      (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (assert-true (asql-partition-bound-child-temp-p
                  (first (asql-partition-def-children (find-partition-def db "pg_temp.temp_p"))))
                 "child-temp-p recorded")
    (assert-sqlstate
     (lambda () (exec-detach-partition db "pg_temp.temp_p" "public.temp_c"))
     "42P17" "detach public.temp_c does not match pg_temp.temp_c")
    (exec-detach-partition db "pg_temp.temp_p" "pg_temp.temp_c")

    ;; P1 #3: child already attached to another parent & cycle rejection
    (exec-sql db "CREATE TABLE p_a (k INT)")
    (exec-sql db "CREATE TABLE p_b (k INT)")
    (exec-sql db "CREATE TABLE shared_c (k INT)")
    (register-partitioned-table db "p_a" :range '("k"))
    (register-partitioned-table db "p_b" :range '("k"))
    (exec-attach-partition db "p_a" "shared_c"
      (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (assert-sqlstate
     (lambda () (exec-attach-partition db "p_b" "shared_c"
                  (make-asql-partition-bound :kind :range :from '(0) :to '(10))))
     "42P17" "child already attached to another parent")
    ;; Sub-partition cycle: p_a -> sub_p -> p_a must fail
    (exec-sql db "CREATE TABLE sub_p (k INT)")
    (register-partitioned-table db "sub_p" :range '("k"))
    (exec-attach-partition db "p_a" "sub_p"
      (make-asql-partition-bound :kind :range :from '(10) :to '(20)))
    (assert-sqlstate
     (lambda () (exec-attach-partition db "sub_p" "p_a"
                  (make-asql-partition-bound :kind :range :from '(10) :to '(15))))
     "42P17" "cycle attachment rejected")

    ;; P1 #4: HASH skips NULLs (all-NULL -> seed 0 -> rem 0) and canonicalizes 2 vs 2.0
    (assert-true (= (%pg-partition-hash-value (list +sql-null+ +sql-null+)) 0)
                 "all-NULL hashes to 0")
    (assert-true (= (%pg-partition-hash-value (list 2))
                    (%pg-partition-hash-value (list 2.0d0)))
                 "integer 2 and float 2.0 hash identically")
    (assert-true (= (%pg-partition-hash-value (list +sql-null+ 42))
                    (%pg-partition-hash-value (list 42)))
                 "NULL skipped in hash mixing")

    ;; P2 #7: RANGE sentinel suffix validation
    (exec-sql db "CREATE TABLE rg (a INT, b INT)")
    (exec-sql db "CREATE TABLE rg_c (a INT, b INT)")
    (register-partitioned-table db "rg" :range '("a" "b"))
    (assert-sqlstate
     (lambda () (exec-attach-partition db "rg" "rg_c"
                  (make-asql-partition-bound :kind :range :from '(:minvalue 5) :to '(10 10))))
     "42P17" "MINVALUE followed by value rejected")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "rg" "rg_c"
                  (make-asql-partition-bound :kind :range :from '(0 0) :to '(:maxvalue 5))))
     "42P17" "MAXVALUE followed by value rejected")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "rg" "rg_c"
                  (make-asql-partition-bound :kind :range :from '(:minvalue :maxvalue) :to '(10 10))))
     "42P17" "MINVALUE followed by MAXVALUE rejected")

    ;; P2 #8: HASH modulus divisibility rule (4 and 6 incompatible)
    (exec-sql db "CREATE TABLE hh (id INT)")
    (exec-sql db "CREATE TABLE hh_0 (id INT)")
    (exec-sql db "CREATE TABLE hh_1 (id INT)")
    (register-partitioned-table db "hh" :hash '("id"))
    (exec-attach-partition db "hh" "hh_0"
      (make-asql-partition-bound :kind :hash :modulus 4 :remainder 0))
    (assert-sqlstate
     (lambda () (exec-attach-partition db "hh" "hh_1"
                  (make-asql-partition-bound :kind :hash :modulus 6 :remainder 1)))
     "42P17" "incompatible hash moduli 4 and 6 rejected")

    ;; R2 P1: recursive sub-partition row validation on ATTACH (child & default)
    (exec-sql db "CREATE TABLE sp_root (k INT, tag TEXT)")
    (register-partitioned-table db "sp_root" :range '("k"))
    (exec-sql db "CREATE TABLE sp_mid (k INT, tag TEXT)")
    (exec-sql db "CREATE TABLE sp_leaf (k INT, tag TEXT)")
    (register-partitioned-table db "sp_mid" :list '("tag"))
    (exec-sql db "INSERT INTO sp_leaf VALUES (25, 'a')")
    (exec-attach-partition db "sp_mid" "sp_leaf"
      (make-asql-partition-bound :kind :values :values '("a")))
    (assert-sqlstate
     (lambda () (exec-attach-partition db "sp_root" "sp_mid"
                  (make-asql-partition-bound :kind :range :from '(1) :to '(20))))
     "23514" "sub-partitioned child descendant leaf row violates bound")
    ;; Attach sp_mid as DEFAULT on sp_root; then attaching [20,30) must fail
    ;; because sp_leaf (descendant of sp_mid) has k=25!
    (exec-attach-partition db "sp_root" "sp_mid"
      (make-asql-partition-bound :kind :default))
    (exec-sql db "CREATE TABLE sp_new (k INT, tag TEXT)")
    (assert-sqlstate
     (lambda () (exec-attach-partition db "sp_root" "sp_new"
                  (make-asql-partition-bound :kind :range :from '(20) :to '(30))))
     "23514" "sub-partitioned DEFAULT descendant leaf row conflicts with new child")

    (format t "ALL_ASTRA_AUDIT_REGRESSIONS_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("ALL_ASTRA_AUDIT_REGRESSIONS_OK", out)


if __name__ == "__main__":
    unittest.main()
