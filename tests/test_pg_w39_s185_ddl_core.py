#!/usr/bin/env python3
"""Wave 39 S185 tests: DDL core dispatch for S171 AST nodes + LATERAL/TVF prepare-from.

Covers:
1. exec-create-table dispatch:
   - partition-by (RANGE, LIST, HASH) -> exec-pg-create-partitioned-table (no recursion)
   - partition-of + partition-bound plist (:from-to, :in, :modulus-remainder, :default)
   - both partition-by and partition-of -> 42601
   - missing/invalid partition-bound -> 42P17
2. execute-stmt dispatch:
   - stmt-attach-partition -> exec-pg-attach-partition
   - stmt-detach-partition -> exec-pg-detach-partition
   - stmt-create-function -> exec-create-function (all arg shapes + defaults + OR REPLACE + TEMP)
   - stmt-drop-function -> exec-drop-function (arg-types-p distinction for f vs f())
3. Statement metadata predicates:
   - stmt-schema-mutating-p, tx-replayable-p, stmt-declares-temp-p, stmt-touches-temp-p
4. prepare-from & EXPLAIN:
   - LATERAL subquery referencing left table (comma cross join & JOIN LATERAL)
   - Nested join LATERAL referencing outer left table
   - Standalone TVF-REF and implicitly lateral TVF-REF referencing left table
   - Non-LATERAL subquery referencing left table still fails with 42703
5. SQLite dialect parity (ASQL_DIALECT=sqlite):
   - Plain CREATE TABLE works
   - Partition & function DDL nodes raise sql-unsupported-error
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


class TestPgW39S185DdlCore(unittest.TestCase):
    def test_create_table_partition_by_and_of_dispatch(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (let* ((cols (list (asql.sql:make-col-def :name "id" :type "integer" :type-given t)
                     (asql.sql:make-col-def :name "region" :type "text" :type-given t)))
         (p-range (asql.sql:make-stmt-create-table
                   :name "ev_range" :columns cols :if-not-exists nil
                   :partition-by '(:strategy :range :keys ("id"))))
         (p-list (asql.sql:make-stmt-create-table
                  :name "ev_list" :columns cols :if-not-exists nil
                  :partition-by '(:strategy :list :keys ("region"))))
         (p-hash (asql.sql:make-stmt-create-table
                  :name "ev_hash" :columns cols :if-not-exists nil
                  :partition-by '(:strategy :hash :keys ("id"))))
         (p-both (asql.sql:make-stmt-create-table
                  :name "ev_both" :columns cols :if-not-exists nil
                  :partition-by '(:strategy :range :keys ("id"))
                  :partition-of "ev_range")))
    (exec-create-table db p-range)
    (exec-create-table db p-list)
    (exec-create-table db p-hash)
    (assert-eq (asql-partition-def-strategy (find-partition-def db "ev_range")) :range "range def")
    (assert-eq (asql-partition-def-strategy (find-partition-def db "ev_list")) :list "list def")
    (assert-eq (asql-partition-def-strategy (find-partition-def db "ev_hash")) :hash "hash def")
    ;; IF NOT EXISTS idempotency
    (exec-create-table db (asql.sql:make-stmt-create-table
                           :name "ev_range" :columns cols :if-not-exists t
                           :partition-by '(:strategy :range :keys ("id"))))
    ;; both partition-by and partition-of now supported (sub-partitioning); missing bound raises 42P17
    (assert-sqlstate (lambda () (exec-create-table db p-both)) "42P17" "sub-partition missing bound")
    ;; PARTITION OF via AST plists
    (exec-create-table db (asql.sql:make-stmt-create-table
                           :name "ev_r1" :columns nil :if-not-exists nil
                           :partition-of "ev_range"
                           :partition-bound '(:kind :from-to :from (0) :to (100))))
    (exec-create-table db (asql.sql:make-stmt-create-table
                           :name "ev_r_def" :columns nil :if-not-exists nil
                           :partition-of "ev_range"
                           :partition-bound '(:kind :default)))
    (exec-create-table db (asql.sql:make-stmt-create-table
                           :name "ev_l1" :columns nil :if-not-exists nil
                           :partition-of "ev_list"
                           :partition-bound '(:kind :in :values ("us" "ca" :sql-null))))
    (exec-create-table db (asql.sql:make-stmt-create-table
                           :name "ev_h0" :columns nil :if-not-exists nil
                           :partition-of "ev_hash"
                           :partition-bound '(:kind :modulus-remainder :modulus 2 :remainder 0)))
    ;; Routing checks
    (assert-eq (find-partition-for-row db "ev_range" (vector 42 "us")) "ev_r1" "range hit")
    (assert-eq (find-partition-for-row db "ev_range" (vector 500 "us")) "ev_r_def" "range default")
    (assert-eq (find-partition-for-row db "ev_list" (vector 1 "ca")) "ev_l1" "list hit")
    (assert-eq (find-partition-for-row db "ev_list" (vector 1 +sql-null+)) "ev_l1" "list sql-null hit")
    ;; Missing / invalid bound
    (assert-sqlstate
     (lambda ()
       (exec-create-table db (asql.sql:make-stmt-create-table
                              :name "ev_bad" :columns nil :if-not-exists nil
                              :partition-of "ev_range" :partition-bound nil)))
     "42P17" "nil bound")
    (assert-sqlstate
     (lambda ()
       (exec-create-table db (asql.sql:make-stmt-create-table
                              :name "ev_bad2" :columns nil :if-not-exists nil
                              :partition-of "ev_range" :partition-bound '(:kind :bogus))))
     "42P17" "bogus bound")
    (format t "OK PART_DISPATCH~%")))
'''
        )
        self.assertIn("OK PART_DISPATCH", out)

    def test_execute_stmt_attach_detach_and_functions(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (let* ((cols (list (asql.sql:make-col-def :name "id" :type "integer" :type-given t)))
         (parent (asql.sql:make-stmt-create-table
                  :name "orders" :columns cols :if-not-exists nil
                  :partition-by '(:strategy :range :keys ("id"))))
         (child (asql.sql:make-stmt-create-table
                 :name "orders_2026" :columns cols :if-not-exists nil))
         (att (asql.sql:make-stmt-attach-partition
               :parent "orders" :child "orders_2026"
               :bound '(:kind :from-to :from (1) :to (10))))
         (det (asql.sql:make-stmt-detach-partition
               :parent "orders" :child "orders_2026")))
    (assert-true (stmt-schema-mutating-p att) "attach schema mutating")
    (assert-true (stmt-schema-mutating-p det) "detach schema mutating")
    (assert-true (tx-replayable-p att) "attach replayable")
    (assert-true (tx-replayable-p det) "detach replayable")
    (exec-statement-1 db parent nil)
    (exec-statement-1 db child nil)
    (exec-statement-1 db att nil)
    (assert-eq (find-partition-for-row db "orders" (vector 5)) "orders_2026" "attached routing")
    (exec-statement-1 db det nil)
    (assert-sqlstate
     (lambda () (find-partition-for-row db "orders" (vector 5)))
     "23514" "detached routing")
    ;; CREATE FUNCTION / DROP FUNCTION dispatch
    (let* ((cf0 (asql.sql:make-stmt-create-function
                 :name "zero_fn" :args nil :return-type "int"
                 :language nil :body nil :volatility nil))
           (cf1 (asql.sql:make-stmt-create-function
                 :name "add_one" :args '((:mode :in :name "x" :type "int" :default nil)) :return-type "int"
                 :language "sql" :body "SELECT x + 1"
                 :volatility :immutable :strict-p t :or-replace-p nil :temp-p nil))
           (cf2 (asql.sql:make-stmt-create-function
                 :name "add_one" :args '("text") :return-type "text"
                 :language "sql" :body "SELECT $1"
                 :volatility :stable :temp-p t))
           (df-zero (asql.sql:make-stmt-drop-function
                     :name "zero_fn" :arg-types nil :arg-types-p t))
           (df-int (asql.sql:make-stmt-drop-function
                    :name "add_one" :arg-types '("integer") :arg-types-p t))
           (df-txt (asql.sql:make-stmt-drop-function
                    :name "add_one" :arg-types '("text") :arg-types-p t)))
      (assert-true (stmt-schema-mutating-p cf0) "cf schema mutating")
      (assert-true (tx-replayable-p cf0) "cf replayable")
      (assert-true (stmt-declares-temp-p cf2) "temp cf declares temp")
      (assert-true (not (stmt-declares-temp-p cf1)) "perm cf not temp")
      (exec-statement-1 db cf0 nil)
      (assert-eq (asql-func-def-volatility (find-function-def db "zero_fn" nil))
                 :volatile "default volatility")
      (assert-eq (asql-func-def-language (find-function-def db "zero_fn" nil))
                 "sql" "default language")
      (exec-statement-1 db cf1 nil)
      (exec-statement-1 db cf2 nil)
      (assert-true (not (null (find-function-def db "add_one" '("integer")))) "int overload")
      (assert-true (not (null (find-function-def db "add_one" '("text")))) "text overload")
      ;; Replace int overload
      (exec-statement-1 db (asql.sql:make-stmt-create-function
                            :name "add_one" :args '(("x" . "int4")) :return-type "integer"
                            :language "sql" :body "SELECT x + 2" :or-replace-p t)
                        nil)
      (assert-eq (asql-func-def-body (find-function-def db "add_one" '("integer")))
                 "SELECT x + 2" "replaced body")
      ;; DROP FUNCTION with explicit 0-arg list drops zero_fn
      (exec-statement-1 db df-zero nil)
      (assert-eq (find-function-def db "zero_fn" nil) nil "zero_fn dropped")
      ;; Drop typed overloads
      (exec-statement-1 db df-int nil)
      (assert-eq (find-function-def db "add_one" '("integer")) nil "int dropped")
      (exec-statement-1 db df-txt nil)
      (assert-eq (find-function-def db "add_one" '("text")) nil "text dropped")
      ;; Ambiguous drop when two permanent overloads exist -> 42725
      (exec-statement-1 db (asql.sql:make-stmt-create-function
                            :name "amb" :args '("int") :return-type "int"
                            :language "sql" :body "SELECT 1")
                        nil)
      (exec-statement-1 db (asql.sql:make-stmt-create-function
                            :name "amb" :args '("text") :return-type "int"
                            :language "sql" :body "SELECT 2")
                        nil)
      (assert-sqlstate
       (lambda ()
         (exec-statement-1 db (asql.sql:make-stmt-drop-function :name "amb" :arg-types-p nil) nil))
       "42725" "ambiguous drop"))
    (format t "OK STMT_DISPATCH~%")))
'''
        )
        self.assertIn("OK STMT_DISPATCH", out)

    def test_prepare_from_lateral_and_tvf_scope(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE t1 (id INT, x INT)")
  (exec-sql db "CREATE TABLE t2 (id INT, z INT)")
  (exec-sql db "INSERT INTO t1 VALUES (1, 10)")
  (exec-sql db "INSERT INTO t2 VALUES (1, 20)")
  ;; 1. Comma LATERAL subquery
  (let* ((q1 (first (asql.sql:parse-sql-all
                     "SELECT t1.id, s.y FROM t1, LATERAL (SELECT t1.x + 1 AS y) s")))
         (c1 (prepare-query q1 db nil nil)))
    (assert-eq c1 '("id" "y") "comma lateral cols"))
  ;; 2. JOIN LATERAL ON true
  (let* ((q2 (first (asql.sql:parse-sql-all
                     "SELECT t1.id, s.y FROM t1 JOIN LATERAL (SELECT t1.x * 2 AS y) s ON true")))
         (c2 (prepare-query q2 db nil nil)))
    (assert-eq c2 '("id" "y") "join lateral cols"))
  ;; 3. Nested join LATERAL referencing outer left table
  (let* ((q3 (first (asql.sql:parse-sql-all
                     "SELECT t1.id, s.sumv FROM t1, (t2 JOIN LATERAL (SELECT t1.x + t2.z AS sumv) s ON true)")))
         (c3 (prepare-query q3 db nil nil)))
    (assert-eq c3 '("id" "sumv") "nested lateral cols"))
  ;; 4. Standalone TVF-REF
  (let* ((q4 (first (asql.sql:parse-sql-all
                     "SELECT g FROM generate_series(1, 3) AS g")))
         (c4 (prepare-query q4 db nil nil)))
    (assert-eq c4 '("g") "standalone tvf cols"))
  ;; 5. Implicitly lateral TVF-REF referencing left table
  (let* ((q5 (first (asql.sql:parse-sql-all
                     "SELECT t1.id, g FROM t1, generate_series(1, t1.x) AS g")))
         (c5 (prepare-query q5 db nil nil)))
    (assert-eq c5 '("id" "g") "implicit lateral tvf cols"))
  ;; 6. Non-LATERAL subquery referencing left table must still fail 42703
  (let ((q6 (first (asql.sql:parse-sql-all
                    "SELECT t1.id, s.y FROM t1, (SELECT t1.x + 1 AS y) s"))))
    (assert-sqlstate (lambda () (prepare-query q6 db nil nil))
                     "42703" "non-lateral cross-ref rejected"))
  ;; 7. Non-LATERAL sibling inside a right join subtree that ALSO contains a LATERAL
  ;;    descendant must still fail 42703 (P1 regression guard)
  (let ((q7 (first (asql.sql:parse-sql-all
                    "SELECT t1.id, bad.y, s.ok FROM t1, ((SELECT t1.x AS y) bad JOIN LATERAL (SELECT t1.x AS ok) s ON true)"))))
    (assert-sqlstate (lambda () (prepare-query q7 db nil nil))
                     "42703" "non-lateral sibling in lateral join subtree rejected"))
  ;; 8. User-defined CTE named __asql_gs_p must NOT falsely unlock LATERAL scope (P2 regression guard)
  (let ((q8 (first (asql.sql:parse-sql-all
                    "SELECT t1.id, s.y FROM t1, (WITH __asql_gs_p AS (SELECT t1.x AS y) SELECT y FROM __asql_gs_p) s"))))
    (assert-sqlstate (lambda () (prepare-query q8 db nil nil))
                     "42703" "user __asql_gs_p CTE rejected"))
  ;; 9. EXPLAIN works on LATERAL query
  (let ((res (exec-sql db "EXPLAIN SELECT t1.id, s.y FROM t1, LATERAL (SELECT t1.x + 1 AS y) s")))
    (assert-true (not (null (exec-result-rows res))) "explain lateral rows"))
  (format t "OK LATERAL_TVF~%"))
'''
        )
        self.assertIn("OK LATERAL_TVF", out)

    def test_sqlite_dialect_parity(self):
        out = _run_lisp(
            HELPERS
            + '''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE plain_t (id INTEGER PRIMARY KEY, v TEXT)")
  (assert-unsupported
   (lambda ()
     (exec-create-table db (asql.sql:make-stmt-create-table
                            :name "p" :columns nil :if-not-exists nil
                            :partition-by '(:strategy :range :keys ("id")))))
   "sqlite partition-by")
  (assert-unsupported
   (lambda ()
     (exec-create-table db (asql.sql:make-stmt-create-table
                            :name "p1" :columns nil :if-not-exists nil
                            :partition-of "p"
                            :partition-bound '(:kind :from-to :from (0) :to (10)))))
   "sqlite partition-of")
  (assert-unsupported
   (lambda ()
     (exec-statement-1 db (asql.sql:make-stmt-attach-partition
                           :parent "p" :child "p1"
                           :bound '(:kind :from-to :from (0) :to (10)))
                       nil))
   "sqlite attach-partition")
  (assert-unsupported
   (lambda ()
     (exec-statement-1 db (asql.sql:make-stmt-detach-partition
                           :parent "p" :child "p1")
                       nil))
   "sqlite detach-partition")
  (assert-unsupported
   (lambda ()
     (exec-statement-1 db (asql.sql:make-stmt-create-function
                           :name "f" :args nil :return-type "int"
                           :language "sql" :body "SELECT 1")
                       nil))
   "sqlite create-function")
  (assert-unsupported
   (lambda ()
     (exec-statement-1 db (asql.sql:make-stmt-drop-function :name "f") nil))
   "sqlite drop-function")
  (format t "OK SQLITE_PARITY~%"))
''',
            dialect="sqlite",
        )
        self.assertIn("OK SQLITE_PARITY", out)


if __name__ == "__main__":
    unittest.main()
