#!/usr/bin/env python3
"""Wave 53 S261 tests: shared-session NND rollback & single-col NND DROP CONSTRAINT.

Covers:
  1. constraints.sql:309-320 on a pgwire-style shared session DB (`asql-db-shared`
     set, un-detached autocommit): failed UNIQUE NULLS NOT DISTINCT inserts/updates
     and failing multi-action ALTER TABLE roll back in place without leaking rows
     into `shared` or detaching the session's table hash-table/catalog pointers.
     Also checks temp-table NND rollback, uncovered/covered ON CONFLICT DO NOTHING
     rollback paths, and `:overflow` dirty-rows safety.
  2. Single-column UNIQUE NULLS NOT DISTINCT DROP CONSTRAINT collision: dropping
     the default `<table>_<col>_key` constraint clears both `colinfo-unique` and
     the matching unnamed NND entry from `*db-unique-nnd*` and `asql-table-uniques`,
     while preserving any separate explicitly-named or later-added NND constraint
     on the same column. Also verifies TX rollback and `alter-multi` rollback.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_test(body: str, dialect: str = "pg") -> str:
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
        f'(let* ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'       (db (open-db ":memory:")))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (ex (sql &optional (target db)) (exec-statement target (p1 sql) nil))\n'
        f'         (q (sql &optional (target db)) (exec-result-rows (exec-statement target (p1 sql) nil)))\n'
        f'         (ex-ast (ast &optional (target db)) (exec-statement target ast nil))\n'
        f'         (make-sess (shared)\n'
        f'           (let ((s (%make-asql-db\n'
        f'                    :tables (asql-db-tables shared)\n'
        f'                    :indexes (asql-db-indexes shared)\n'
        f'                    :dirty-tables (make-hash-table :test \'equal)\n'
        f'                    :dirty-indexes (make-hash-table :test \'equal)\n'
        f'                    :layout (make-hash-table :test \'equal)\n'
        f'                    :btree-roots (make-hash-table :test \'equal)\n'
        f'                    :path (asql-db-path shared))))\n'
        f'             (setf (asql-db-shared s) shared)\n'
        f'             s))\n'
        f'         (assert-true (cond msg)\n'
        f'           (unless cond (error "ASSERT-TRUE failed: ~A" msg)))\n'
        f'         (assert-eq (a b msg)\n'
        f'           (unless (equalp a b) (error "ASSERT-EQ failed (~A): got ~S, expected ~S" msg a b)))\n'
        f'         (assert-err (fn code msg)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-ERR failed (~A): no error raised" msg))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (unless (string= (asql-error-code e) code)\n'
        f'                 (error "ASSERT-ERR failed (~A): got ~A (~A), expected ~A"\n'
        f'                        msg (asql-error-code e) (asql-error-message e) code))))))\n'
        f'  (declare (ignorable #\'p1 #\'ex #\'q #\'ex-ast #\'make-sess #\'assert-true #\'assert-eq #\'assert-err))\n'
        f'{body}\n'
        f'  (format t "OK~%")))\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=85,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


class TestPgW53S261DdlCore(unittest.TestCase):
    def test_constraints_309_shared_session_exact_parity(self) -> None:
        out = _run_test(
            """
            (let* ((shared (open-db ":memory:"))
                   (sess (make-sess shared))
                   (shared-tbls (asql-db-tables shared))
                   (shared-idxs (asql-db-indexes shared)))
              (ex "CREATE TABLE UNIQUE_TBL (i int UNIQUE NULLS NOT DISTINCT, t text)" sess)
              (ex "INSERT INTO UNIQUE_TBL VALUES (1, 'one')" sess)
              (ex "INSERT INTO UNIQUE_TBL VALUES (2, 'two')" sess)
              (assert-err
               (lambda () (ex "INSERT INTO UNIQUE_TBL VALUES (1, 'three')" sess))
               "23505" "duplicate non-null 1")
              (ex "INSERT INTO UNIQUE_TBL VALUES (4, 'four')" sess)
              (ex "INSERT INTO UNIQUE_TBL VALUES (5, 'one')" sess)
              (ex "INSERT INTO UNIQUE_TBL (t) VALUES ('six')" sess)
              (assert-err
               (lambda () (ex "INSERT INTO UNIQUE_TBL (t) VALUES ('seven')" sess))
               "23505" "duplicate NULL seven must fail")
              (let ((r (ex "INSERT INTO UNIQUE_TBL (t) VALUES ('eight') ON CONFLICT DO NOTHING" sess)))
                (assert-eq (exec-result-tag r) "INSERT 0 0" "eight DO NOTHING skipped"))
              (assert-eq (q "SELECT i, t FROM UNIQUE_TBL" sess)
                         '((1 "one") (2 "two") (4 "four") (5 "one") (:sql-null "six"))
                         "exact PG 17.12 5 rows on session")
              ;; Shared hash-table identities and un-detached pointers preserved
              (assert-true (eq (asql-db-tables sess) shared-tbls) "shared tables ht preserved")
              (assert-true (eq (asql-db-indexes sess) shared-idxs) "shared indexes ht preserved")
              (assert-true (null (asql-db-views sess)) "un-detached views stays nil")
              (assert-true (null (asql-db-autoinc sess)) "un-detached autoinc stays nil")
              (assert-true (null (asql-db-triggers sess)) "un-detached triggers stays nil")
              ;; Shared DB sees exact same 5 rows (no leaked 'seven')
              (assert-eq (q "SELECT i, t FROM UNIQUE_TBL" shared)
                         '((1 "one") (2 "two") (4 "four") (5 "one") (:sql-null "six"))
                         "exact 5 rows in shared DB")

              ;; Dirty-rows :overflow must not crash snapshot/restore
              (setf (asql-db-dirty-rows sess) :overflow)
              (assert-err
               (lambda () (ex "INSERT INTO UNIQUE_TBL (t) VALUES ('overflow')" sess))
               "23505" "dup NULL with dirty-rows :overflow")
              (assert-eq (length (q "SELECT i FROM UNIQUE_TBL" shared)) 5
                         "still 5 rows after :overflow rollback")

              ;; UPDATE violating NND on shared session rolls back atomically
              (assert-err
               (lambda () (ex "UPDATE UNIQUE_TBL SET i = NULL WHERE i = 4" sess))
               "23505" "UPDATE creating dup NULL fails")
              (assert-eq (q "SELECT i, t FROM UNIQUE_TBL" shared)
                         '((1 "one") (2 "two") (4 "four") (5 "one") (:sql-null "six"))
                         "rows intact after failed UPDATE"))
            """
        )
        self.assertIn("OK", out)

    def test_shared_session_nnd_do_nothing_temp_and_alter_multi(self) -> None:
        out = _run_test(
            """
            (let* ((shared (open-db ":memory:"))
                   (sess (make-sess shared)))
              ;; Uncovered NND path in ON CONFLICT (other_col) DO NOTHING (line 5670)
              (ex "CREATE TABLE u_cov (a INT UNIQUE NULLS NOT DISTINCT, b INT UNIQUE)" sess)
              (ex "INSERT INTO u_cov VALUES (NULL, 1)" sess)
              (assert-err
               (lambda () (ex "INSERT INTO u_cov VALUES (NULL, 2) ON CONFLICT (b) DO NOTHING" sess))
               "23505" "uncovered NND fails on ON CONFLICT (b) DO NOTHING")
              (assert-eq (q "SELECT a, b FROM u_cov" shared) '((:sql-null 1))
                         "uncovered DO NOTHING rolled back cleanly on shared DB")

              ;; Covered NND path with uncovered sibling NND (line 5774)
              (ex "CREATE TABLE u_two (a INT UNIQUE NULLS NOT DISTINCT, b INT UNIQUE NULLS NOT DISTINCT)" sess)
              (ex "INSERT INTO u_two VALUES (1, NULL)" sess)
              (assert-err
               (lambda () (ex "INSERT INTO u_two VALUES (2, NULL) ON CONFLICT (a) DO NOTHING" sess))
               "23505" "second uncovered NND fails after covered rewrite")
              (assert-eq (q "SELECT a, b FROM u_two" shared) '((1 :sql-null))
                         "covered+uncovered DO NOTHING rolled back cleanly on shared DB")

              ;; Temp table NND rollback on shared session restores temp table
              (ex "CREATE TEMP TABLE t_nnd (k INT UNIQUE NULLS NOT DISTINCT, v TEXT)" sess)
              (ex "INSERT INTO t_nnd VALUES (NULL, 'ok')" sess)
              (assert-err
               (lambda () (ex "INSERT INTO t_nnd VALUES (NULL, 'bad')" sess))
               "23505" "temp table dup NULL fails on shared session")
              (assert-eq (q "SELECT k, v FROM t_nnd" sess) '((:sql-null "ok"))
                         "temp table rolled back cleanly on shared session")

              ;; Multi-action ALTER TABLE rollback on shared session restores main table
              (ex "CREATE TABLE m_alt (x INT, y INT)" sess)
              (ex "INSERT INTO m_alt VALUES (NULL, 1), (NULL, 2)" sess)
              (assert-err
               (lambda ()
                 (ex-ast '(:alter-multi
                           (:alter-col-set-storage "m_alt" "x" :plain)
                           (:alter-drop-constraint "m_alt" "no_such_con" nil nil))
                         sess))
               "42704" "alter-multi second action fails")
              (assert-eq (pg-column-storage sess "m_alt" "x") nil
                         "storage metadata rolled back on shared session")
              (assert-err
               (lambda ()
                 (ex-ast (list :alter-multi
                               (asql.sql:make-stmt-alter-add-constraint
                                :table "m_alt" :cname "uq_y" :kind :unique :columns '("y"))
                               (asql.sql:make-stmt-alter-add-constraint
                                :table "m_alt" :cname "uq_x_nnd" :kind :unique :columns '("x")
                                :nulls-not-distinct t))
                         sess))
               "23505" "alter-multi fails adding NND over existing dup NULLs")
              (assert-true (null (asql-table-uniques (find-table-for-query shared "m_alt")))
                           "first ALTER TABLE action rolled back in shared DB too"))
            """
        )
        self.assertIn("OK", out)

    def test_single_col_nnd_drop_constraint_default_name(self) -> None:
        out = _run_test(
            """
            ;; Updated parser shape: single-col UNIQUE NULLS NOT DISTINCT sets col-def-unique = nil
            ;; and stores (:unique-nnd ("a")) solely in stmt-create-table-uniques.
            (ex-ast (asql.sql::make-stmt-create-table
                     :name "dc1"
                     :columns (list (asql.sql::make-col-def :name "a" :type "INT" :type-given t :unique nil)
                                    (asql.sql::make-col-def :name "t" :type "TEXT" :type-given t))
                     :uniques '((:unique-nnd ("a")))))
            (ex "INSERT INTO dc1 VALUES (1, 'one'), (NULL, 'six')")
            (assert-err
             (lambda () (ex "INSERT INTO dc1 VALUES (NULL, 'seven')"))
             "23505" "dup NULL rejected before drop")
            (ex "ALTER TABLE dc1 DROP CONSTRAINT dc1_a_key")
            (let ((tbl (find-table-for-query db "dc1")))
              (assert-true (not (colinfo-unique (aref (asql-table-columns tbl) 0)))
                           "colinfo-unique stays nil")
              (assert-true (null (%unique-nnd-entries db tbl))
                           "NND entry cleared")
              (assert-true (null (asql-table-uniques tbl))
                           "asql-table-uniques entry cleared"))
            (ex "INSERT INTO dc1 VALUES (1, 'dup1'), (NULL, 'seven')")
            (assert-eq (length (q "SELECT a FROM dc1")) 4
                       "both dup non-NULL and dup NULL allowed after dropping dc1_a_key")
            (assert-err
             (lambda () (ex "ALTER TABLE dc1 DROP CONSTRAINT dc1_a_key"))
             "42704" "dropping dc1_a_key twice raises 42704")
            (assert-eq (exec-result-tag (ex "ALTER TABLE dc1 DROP CONSTRAINT IF EXISTS dc1_a_key"))
                       "ALTER TABLE" "IF EXISTS after drop is no-op")

            ;; Astra r1 regression: plain col-level UNIQUE (col-def-unique = t) PLUS separate
            ;; unnamed table-level UNIQUE NULLS NOT DISTINCT (a): dropping plain (:col-unique . 0)
            ;; MUST NOT delete the unrelated NND constraint!
            (ex-ast (asql.sql::make-stmt-create-table
                     :name "dc_both"
                     :columns (list (asql.sql::make-col-def :name "a" :type "INT" :type-given t :unique t)
                                    (asql.sql::make-col-def :name "t" :type "TEXT" :type-given t))
                     :uniques '((:unique-nnd ("a")))))
            (ex "INSERT INTO dc_both VALUES (1, 'one'), (NULL, 'six')")
            (ex "ALTER TABLE dc_both DROP CONSTRAINT dc_both_a_key")
            (let ((tbl (find-table-for-query db "dc_both")))
              (assert-true (not (colinfo-unique (aref (asql-table-columns tbl) 0)))
                           "dc_both colinfo-unique cleared")
              (assert-eq (length (%unique-nnd-entries db tbl)) 1
                         "dc_both separate NND entry preserved"))
            (assert-err
             (lambda () (ex "INSERT INTO dc_both VALUES (NULL, 'seven')"))
             "23505" "dc_both separate NND still rejects dup NULL")
            ;; Second drop removes the remaining unnamed table-level NND constraint
            (ex "ALTER TABLE dc_both DROP CONSTRAINT dc_both_a_key")
            (assert-true (null (%unique-nnd-entries db (find-table-for-query db "dc_both")))
                         "dc_both NND cleared on second drop")
            (ex "INSERT INTO dc_both VALUES (1, 'dup1'), (NULL, 'seven')")
            (assert-eq (length (q "SELECT a FROM dc_both")) 4
                       "dc_both allows dups after both constraints dropped")

            ;; Coexisting named NND constraint on same column is preserved when dropping default *_key
            (ex-ast (asql.sql::make-stmt-create-table
                     :name "dc3"
                     :columns (list (asql.sql::make-col-def :name "a" :type "INT" :type-given t :unique nil))
                     :uniques '((:unique-nnd ("a")))))
            (ex "INSERT INTO dc3 VALUES (NULL)")
            (ex-ast (asql.sql:make-stmt-alter-add-constraint
                     :table "dc3" :cname "uq_a_nnd"
                     :kind :unique :columns '("a") :nulls-not-distinct t))
            (ex "ALTER TABLE dc3 DROP CONSTRAINT dc3_a_key")
            (assert-err
             (lambda () (ex "INSERT INTO dc3 VALUES (NULL)"))
             "23505" "explicitly named uq_a_nnd still active after dropping dc3_a_key")
            (ex "ALTER TABLE dc3 DROP CONSTRAINT uq_a_nnd")
            (ex "INSERT INTO dc3 VALUES (NULL)")
            (assert-eq (length (q "SELECT a FROM dc3")) 2 "dup NULL allowed after dropping uq_a_nnd")

            ;; Plain table with only named NND: default dc4_a_key must NOT match uq_dc4_nnd
            (ex "CREATE TABLE dc4 (a INT)")
            (ex "INSERT INTO dc4 VALUES (NULL)")
            (ex-ast (asql.sql:make-stmt-alter-add-constraint
                     :table "dc4" :cname "uq_dc4_nnd"
                     :kind :unique :columns '("a") :nulls-not-distinct t))
            (assert-err
             (lambda () (ex "ALTER TABLE dc4 DROP CONSTRAINT dc4_a_key"))
             "42704" "dc4_a_key does not match explicitly named uq_dc4_nnd")
            (assert-err
             (lambda () (ex "INSERT INTO dc4 VALUES (NULL)"))
             "23505" "dc4 named NND intact")

            ;; Unnamed ALTER TABLE ADD UNIQUE NULLS NOT DISTINCT after CREATE TABLE:
            ;; dropping *_key removes the original CREATE TABLE entry (:from-end t), leaving the added one.
            (ex-ast (asql.sql::make-stmt-create-table
                     :name "dc5"
                     :columns (list (asql.sql::make-col-def :name "a" :type "INT" :type-given t :unique nil))
                     :uniques '((:unique-nnd ("a")))))
            (ex "INSERT INTO dc5 VALUES (NULL)")
            (ex-ast (asql.sql:make-stmt-alter-add-constraint
                     :table "dc5" :cname nil
                     :kind :unique :columns '("a") :nulls-not-distinct t))
            (assert-eq (length (%unique-nnd-entries db (find-table-for-query db "dc5"))) 2
                       "dc5 starts with 2 NND entries")
            (ex "ALTER TABLE dc5 DROP CONSTRAINT dc5_a_key")
            (assert-eq (length (%unique-nnd-entries db (find-table-for-query db "dc5"))) 1
                       "dc5 keeps the added NND entry")
            (assert-err
             (lambda () (ex "INSERT INTO dc5 VALUES (NULL)"))
             "23505" "dc5 added unnamed NND still enforced")

            ;; TX rollback restores NND after DROP CONSTRAINT *_key
            (ex-ast (asql.sql::make-stmt-create-table
                     :name "dc_tx"
                     :columns (list (asql.sql::make-col-def :name "a" :type "INT" :type-given t :unique nil))
                     :uniques '((:unique-nnd ("a")))))
            (ex "INSERT INTO dc_tx VALUES (NULL)")
            (ex "BEGIN")
            (ex "ALTER TABLE dc_tx DROP CONSTRAINT dc_tx_a_key")
            (ex "INSERT INTO dc_tx VALUES (NULL)")
            (ex "ROLLBACK")
            (assert-eq (length (q "SELECT a FROM dc_tx")) 1 "dc_tx row rolled back")
            (assert-err
             (lambda () (ex "INSERT INTO dc_tx VALUES (NULL)"))
             "23505" "dc_tx NND restored after rollback")

            ;; alter-multi rollback restores NND after DROP CONSTRAINT *_key
            (assert-err
             (lambda ()
               (ex-ast '(:alter-multi
                         (:alter-drop-constraint "dc_tx" "dc_tx_a_key" nil nil)
                         (:alter-drop-constraint "dc_tx" "missing_con" nil nil))))
             "42704" "alter-multi fails on second drop")
            (assert-err
             (lambda () (ex "INSERT INTO dc_tx VALUES (NULL)"))
             "23505" "dc_tx NND restored after alter-multi rollback")
            """
        )
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
