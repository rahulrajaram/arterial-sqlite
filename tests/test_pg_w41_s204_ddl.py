#!/usr/bin/env python3
"""Wave 41 S204 diagnostic & regression tests for src/exec/ddl.lisp.

Root-cause note (2027-01-02):
In foreign_key.sql (wave40.json), all 8 ART_ERROR_PG_OK + 5 SQLSTATE_DIFF
occurrences of `23514: no partition of relation "fk_partitioned_fk" found for row`
are cascading failures from `src/sql/parser.lisp:5494,5516` returning
`0A000: multi-action ALTER TABLE is not supported` on:
  - L1209: ALTER TABLE fk_notpartitioned_pk DROP COLUMN fdrop1, DROP COLUMN fdrop2
  - L1213: ALTER TABLE fk_partitioned_fk_1 DROP COLUMN fdrop1, DROP COLUMN fdrop2, DROP COLUMN fdrop3
  - L1217: ALTER TABLE fk_partitioned_fk_2 DROP COLUMN fdrop1, DROP COLUMN fdrop2
  - L1222: ALTER TABLE fk_partitioned_fk_3 DROP COLUMN fdrop1, DROP COLUMN fdrop2, DROP COLUMN fdrop3, DROP COLUMN fdrop4
which prevents ATTACH PARTITION (42804 column count mismatch) and leaves
unattached child tables behind after DROP TABLE fk_partitioned_fk (causing 42P07
in the later MINVALUE/MAXVALUE and LIST(NULL) sections).

These tests pin that `find-partition-for-row` and `%pg-partition-bound-matches-vals-p`
in `src/exec/ddl.lisp` already route the exact `fk_partitioned_fk` RANGE, HASH,
and LIST(NULL) hierarchies correctly when partitions are attached, and preserve
SQLite dialect parity.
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


class TestW41S204DdlPartitionRouting(unittest.TestCase):
    def test_fk_partitioned_fk_range_hash_and_list_null_routing(self) -> None:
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
    ;; 1. Multi-column RANGE with irregular column order after DROP COLUMN + HASH sub-partition.
    (exec-sql db "CREATE TABLE fk_partitioned_fk (b int, fdrop1 int, a int) PARTITION BY RANGE (a, b)")
    (exec-sql db "ALTER TABLE fk_partitioned_fk DROP COLUMN fdrop1")
    (exec-sql db "CREATE TABLE fk_partitioned_fk_1 (fdrop1 int, a int, b int)")
    (exec-sql db "ALTER TABLE fk_partitioned_fk_1 DROP COLUMN fdrop1")
    (exec-sql db "ALTER TABLE fk_partitioned_fk ATTACH PARTITION fk_partitioned_fk_1 FOR VALUES FROM (0,0) TO (1000,1000)")
    (exec-sql db "CREATE TABLE fk_partitioned_fk_2 (b int, a int)")
    (exec-sql db "ALTER TABLE fk_partitioned_fk ATTACH PARTITION fk_partitioned_fk_2 FOR VALUES FROM (1000,1000) TO (2000,2000)")
    (exec-sql db "CREATE TABLE fk_partitioned_fk_3 (b int, a int) PARTITION BY HASH (a)")
    (exec-sql db "CREATE TABLE fk_partitioned_fk_3_0 PARTITION OF fk_partitioned_fk_3 FOR VALUES WITH (MODULUS 5, REMAINDER 0)")
    (exec-sql db "CREATE TABLE fk_partitioned_fk_3_1 PARTITION OF fk_partitioned_fk_3 FOR VALUES WITH (MODULUS 5, REMAINDER 1)")
    (exec-sql db "ALTER TABLE fk_partitioned_fk ATTACH PARTITION fk_partitioned_fk_3 FOR VALUES FROM (2000,2000) TO (3000,3000)")

    ;; Parent layout after DROP COLUMN is (b, a).
    (assert-true (string= (find-partition-for-row db "fk_partitioned_fk" (vector 501 500))
                          "fk_partitioned_fk_1")
                 "range (500,501) -> fk_partitioned_fk_1")
    (assert-true (string= (find-partition-for-row db "fk_partitioned_fk" (vector 1501 1500))
                          "fk_partitioned_fk_2")
                 "range (1500,1501) -> fk_partitioned_fk_2")
    (assert-true (string= (find-partition-for-row db "fk_partitioned_fk" (vector 2502 2500))
                          "fk_partitioned_fk_3")
                 "range (2500,2502) -> fk_partitioned_fk_3")
    (assert-true (string= (find-partition-for-row db "fk_partitioned_fk" (vector 2503 2501))
                          "fk_partitioned_fk_3")
                 "range (2501,2503) -> fk_partitioned_fk_3")
    ;; NULL in any RANGE key column must not match a range bound.
    (assert-sqlstate (lambda () (find-partition-for-row db "fk_partitioned_fk" (vector 501 +sql-null+)))
                     "23514" "range NULL key -> 23514")

    ;; HASH sub-partition routing (2501 % 5 == 0 matches, 2500 % 5 == 4 has no child).
    (let ((h2500 (mod (%pg-partition-hash-value (list 2500)) 5))
          (h2501 (mod (%pg-partition-hash-value (list 2501)) 5)))
      (assert-true (= h2501 0) "hash(2501) mod 5 == 0")
      (assert-true (= h2500 4) "hash(2500) mod 5 == 4")
      (assert-true (string= (find-partition-for-row db "fk_partitioned_fk_3" (vector 2503 2501))
                            "fk_partitioned_fk_3_0")
                   "hash sub-part 2501 -> fk_partitioned_fk_3_0")
      (assert-sqlstate (lambda () (find-partition-for-row db "fk_partitioned_fk_3" (vector 2502 2500)))
                       "23514" "hash sub-part missing remainder -> 23514"))

    ;; 2. LIST partition with explicit NULL.
    (exec-sql db "CREATE TABLE fk_list_fk (a int, b int) PARTITION BY LIST (a)")
    (exec-sql db "CREATE TABLE fk_list_fk_1 PARTITION OF fk_list_fk FOR VALUES IN (NULL, 500, 501, 502)")
    (exec-sql db "CREATE TABLE fk_list_fk_2 PARTITION OF fk_list_fk FOR VALUES IN (1500, 1502)")
    (exec-sql db "CREATE TABLE fk_list_fk_3 (a int, b int)")
    (exec-sql db "ALTER TABLE fk_list_fk ATTACH PARTITION fk_list_fk_3 FOR VALUES IN (2500, 2501, 2502, 2503)")

    (assert-true (string= (find-partition-for-row db "fk_list_fk" (vector +sql-null+ +sql-null+))
                          "fk_list_fk_1")
                 "list NULL -> fk_list_fk_1")
    (assert-true (string= (find-partition-for-row db "fk_list_fk" (vector 500 100000))
                          "fk_list_fk_1")
                 "list 500 -> fk_list_fk_1")
    (assert-true (string= (find-partition-for-row db "fk_list_fk" (vector 2502 2503))
                          "fk_list_fk_3")
                 "list 2502 -> fk_list_fk_3")
    (assert-sqlstate (lambda () (find-partition-for-row db "fk_list_fk" (vector 9999 0)))
                     "23514" "list missing value -> 23514")
    (format t "PASS-PG~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("PASS-PG", out)

    def test_sqlite_dialect_parity(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (exec-statement-1 db (asql.sql:parse-sql "CREATE TABLE s_part (a INT, b INT)") nil)
  (let ((got-part nil)
        (got-dom nil))
    (handler-case
        (register-partitioned-table db "s_part" :range '("a"))
      (sql-unsupported-error () (setq got-part t)))
    (handler-case
        (exec-create-domain db "s_dom" "INT")
      (sql-unsupported-error () (setq got-dom t)))
    (unless (and got-part got-dom)
      (error "ASSERT-FAIL: sqlite parity part=~S dom=~S" got-part got-dom))
    (format t "PASS-SQLITE~%")))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("PASS-SQLITE", out)


if __name__ == "__main__":
    unittest.main()
