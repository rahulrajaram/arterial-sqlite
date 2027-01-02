#!/usr/bin/env python3
"""Wave 48 S237 tests: PostgreSQL 17.12 UPDATE multi-column subquery SET in engine.lisp.

Tests the locked S235 contract directly via AST construction:
  (:multi-col (col1 col2 ...) <subquery-expr>)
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
        f'(let ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'      (db (open-db ":memory:")))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (ex (sql) (exec-statement-1 db (p1 sql) nil))\n'
        f'         (qrows (sql)\n'
        f'           (exec-result-rows (ex sql)))\n'
        f'         (mk-subq (sql)\n'
        f'           (asql.sql::make-subquery-expr :query (p1 sql)))\n'
        f'         (mk-update (tbl sets &key alias where from returning ctes)\n'
        f'           (asql.sql::make-stmt-update\n'
        f'            :table tbl :alias alias :sets sets\n'
        f'            :where (when where (asql.sql::stmt-select-where\n'
        f'                                (p1 (format nil "SELECT 1 WHERE ~A" where))))\n'
        f'            :from (when from (asql.sql::stmt-select-from\n'
        f'                              (p1 (format nil "SELECT 1 FROM ~A" from))))\n'
        f'            :returning (when returning (asql.sql::stmt-select-columns\n'
        f'                                        (p1 (format nil "SELECT ~A" returning))))\n'
        f'            :ctes ctes))\n'
        f'         (val-str (v)\n'
        f'           (cond ((sql-null-p v) "NULL")\n'
        f'                 ((floatp v) (format nil "~,1F" v))\n'
        f'                 (t (format nil "~A" v))))\n'
        f'         (fmt-rows (rows)\n'
        f'           (format nil "~{{~A~^;~}}"\n'
        f'                   (mapcar (lambda (r)\n'
        f'                             (format nil "~{{~A~^,~}}"\n'
        f'                                     (mapcar #\'val-str r)))\n'
        f'                           rows)))\n'
        f'         (capture-err (label fn)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (format t "KV:~A:OK~%" label))\n'
        f'             (sql-unsupported-error (e)\n'
        f'               (format t "KV:~A:UNSUPPORTED:~A~%" label (asql-error-message e)))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (format t "KV:~A:ERR:~A:~A~%" label (asql-error-code e) (asql-error-message e))))))\n'
        f'{expr}\n'
        f'  ))\n'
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
            f"Arterial failed (rc={proc.returncode}):\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


def _parse_kv(stdout: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for line in stdout.splitlines():
        if line.startswith("KV:"):
            _, k, v = line.split(":", 2)
            out[k] = v
    return out


class TestPgW48S237Engine(unittest.TestCase):
    def test_sqlite_dialect_rejects_multi_col_subquery(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t (a int, b int)")
    (ex "INSERT INTO t VALUES (1, 2)")
    (capture-err "tbl"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("a" "b") (mk-subq "SELECT 3, 4"))))
          nil)))
    (ex "CREATE VIEW v AS SELECT a, b FROM t")
    (capture-err "view"
      (lambda ()
        (exec-statement-1 db
          (mk-update "v" (list (list :multi-col '("a" "b") (mk-subq "SELECT 3, 4"))))
          nil)))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="sqlite"))
        self.assertTrue(kv["tbl"].startswith("UNSUPPORTED:"), kv["tbl"])
        self.assertTrue(kv["view"].startswith("UNSUPPORTED:"), kv["view"])

    def test_validation_errors_42703_42701_42000_42601_42p01(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t (a int, b int, c text, g int GENERATED ALWAYS AS (a + b) STORED)")
    (ex "INSERT INTO t (a, b, c) VALUES (1, 2, 'x')")
    (capture-err "missing_col"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("a" "nope") (mk-subq "SELECT 1, 2"))))
          nil)))
    (capture-err "dup_within"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("a" "a") (mk-subq "SELECT 1, 2"))))
          nil)))
    (capture-err "dup_missing"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("nope" "nope") (mk-subq "SELECT 1, 2"))))
          nil)))
    (capture-err "dup_multi_plain"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("c" "b") (mk-subq "SELECT 'y', 9"))
                               (cons "b" (asql.sql:make-lit-expr :value 5))))
          nil)))
    (capture-err "dup_plain_multi"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (cons "a" (asql.sql:make-lit-expr :value 5))
                               (list :multi-col '("b" "a") (mk-subq "SELECT 9, 8"))))
          nil)))
    (capture-err "dup_multi_multi"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("a" "b") (mk-subq "SELECT 1, 2"))
                               (list :multi-col '("b" "c") (mk-subq "SELECT 3, 'z'"))))
          nil)))
    (capture-err "gen_col"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("a" "g") (mk-subq "SELECT 1, 2"))))
          nil)))
    (capture-err "non_subq"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("a" "b") (asql.sql:make-lit-expr :value 1))))
          nil)))
    (capture-err "empty_cols"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col nil (mk-subq "SELECT 1"))))
          nil)))
    (capture-err "arity_match"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("a" "b") (mk-subq "SELECT 1"))))
          nil)))
    (capture-err "arity_zero_rows"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("a" "b") (mk-subq "SELECT 1")))
                     :where "1 = 0")
          nil)))
    (capture-err "bad_table_zero_rows"
      (lambda ()
        (exec-statement-1 db
          (mk-update "t" (list (list :multi-col '("a" "b") (mk-subq "SELECT 1, 2 FROM no_such_tbl")))
                     :where "1 = 0")
          nil)))
    (format t "KV:after:~A~%" (fmt-rows (qrows "SELECT a, b, c, g FROM t")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertTrue(kv["missing_col"].startswith("ERR:42703:"), kv["missing_col"])
        self.assertTrue(kv["dup_within"].startswith("ERR:42701:"), kv["dup_within"])
        self.assertIn("multiple assignments to same column", kv["dup_within"])
        self.assertTrue(kv["dup_missing"].startswith("ERR:42703:"), kv["dup_missing"])
        self.assertTrue(kv["dup_multi_plain"].startswith("ERR:42701:"), kv["dup_multi_plain"])
        self.assertTrue(kv["dup_plain_multi"].startswith("ERR:42701:"), kv["dup_plain_multi"])
        self.assertTrue(kv["dup_multi_multi"].startswith("ERR:42701:"), kv["dup_multi_multi"])
        self.assertTrue(kv["gen_col"].startswith("ERR:42000:"), kv["gen_col"])
        self.assertTrue(kv["non_subq"].startswith("ERR:42601:"), kv["non_subq"])
        self.assertTrue(kv["empty_cols"].startswith("ERR:42601:"), kv["empty_cols"])
        self.assertTrue(kv["arity_match"].startswith("ERR:42601:"), kv["arity_match"])
        self.assertTrue(kv["arity_zero_rows"].startswith("ERR:42601:"), kv["arity_zero_rows"])
        self.assertTrue(kv["bad_table_zero_rows"].startswith("ERR:42P01:"), kv["bad_table_zero_rows"])
        self.assertEqual(kv["after"], "1,2,x,3")

    def test_pg_update_sql_uncorr_corr_zero_and_multi_row(self) -> None:
        expr = r'''
    (ex "CREATE TABLE update_test (a int DEFAULT 10, b int, c text)")
    (ex "INSERT INTO update_test VALUES (5, 10, 'foo')")
    (ex "INSERT INTO update_test VALUES (10, 15, NULL)")
    (ex "INSERT INTO update_test VALUES (10, 41, 'car')")
    (ex "INSERT INTO update_test VALUES (100, 20, 'bar')")
    ;; uncorrelated sub-select (update.sql:65)
    (let ((res (exec-statement-1 db
                 (mk-update "update_test"
                            (list (list :multi-col '("b" "a")
                                        (mk-subq "SELECT a, b FROM update_test WHERE b = 41 AND c = 'car'")))
                            :where "a = 100 AND b = 20")
                 nil)))
      (format t "KV:uncorr_tag:~A~%" (exec-result-tag res)))
    (format t "KV:after_uncorr:~A~%"
            (fmt-rows (qrows "SELECT a, b, c FROM update_test ORDER BY a, b")))
    ;; correlated sub-select (update.sql:70) with IS NOT DISTINCT FROM and alias o
    (let ((res (exec-statement-1 db
                 (mk-update "update_test"
                            (list (list :multi-col '("b" "a")
                                        (mk-subq "SELECT a+1, b FROM update_test i WHERE i.a = o.a AND i.b = o.b AND i.c IS NOT DISTINCT FROM o.c")))
                            :alias "o")
                 nil)))
      (format t "KV:corr_tag:~A~%" (exec-result-tag res)))
    (format t "KV:after_corr:~A~%"
            (fmt-rows (qrows "SELECT a, b, c FROM update_test ORDER BY a, b")))
    ;; fail, multiple rows supplied (update.sql:75) -> 21000, atomic rollback
    (capture-err "multi_row"
      (lambda ()
        (exec-statement-1 db
          (mk-update "update_test"
                     (list (list :multi-col '("b" "a")
                                 (mk-subq "SELECT a+1, b FROM update_test"))))
          nil)))
    ;; conditional multi-row: row 1 returns 1 row, row 2 returns 2 rows -> atomic rollback!
    (ex "INSERT INTO update_test VALUES (10, 6, 'dup'), (10, 6, 'dup')")
    (capture-err "partial_multi_row"
      (lambda ()
        (exec-statement-1 db
          (mk-update "update_test"
                     (list (list :multi-col '("b" "a")
                                 (mk-subq "SELECT a+99, b+99 FROM update_test i WHERE i.a = o.a")))
                     :alias "o")
          nil)))
    (format t "KV:after_partial_err:~A~%"
            (fmt-rows (qrows "SELECT a, b, c FROM update_test ORDER BY a, b, c")))
    ;; 0 rows returned -> ALL target columns set to NULL (update.sql:77)
    (exec-statement-1 db
      (mk-update "update_test"
                 (list (list :multi-col '("b" "a")
                             (mk-subq "SELECT a+1, b FROM update_test WHERE a = 1000")))
                 :where "a = 15")
      nil)
    (format t "KV:after_zero_row:~A~%"
            (fmt-rows (qrows "SELECT a, b, c FROM update_test WHERE c IS NULL")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["uncorr_tag"], "UPDATE 1")
        self.assertEqual(kv["after_uncorr"], "5,10,foo;10,15,NULL;10,41,car;41,10,bar")
        self.assertEqual(kv["corr_tag"], "UPDATE 4")
        self.assertEqual(kv["after_corr"], "10,6,foo;10,42,bar;15,11,NULL;41,11,car")
        self.assertTrue(kv["multi_row"].startswith("ERR:21000:"), kv["multi_row"])
        self.assertIn("more than one row returned", kv["multi_row"])
        self.assertTrue(kv["partial_multi_row"].startswith("ERR:21000:"), kv["partial_multi_row"])
        self.assertEqual(
            kv["after_partial_err"],
            "10,6,dup;10,6,dup;10,6,foo;10,42,bar;15,11,NULL;41,11,car",
        )
        self.assertEqual(kv["after_zero_row"], "NULL,NULL,NULL")

    def test_single_eval_per_row_mixed_default_and_values_cte(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t (id int PRIMARY KEY, a float8, b float8, c text DEFAULT 'def')")
    (ex "INSERT INTO t VALUES (1, 0, 0, 'x'), (2, 0, 0, 'y'), (3, 0, 0, 'z')")
    ;; Prove subquery is evaluated ONCE per matched row (exact count + identical v,v per row)
    (let* ((orig-fn (symbol-function 'exec-select))
           (calls 0))
      (unwind-protect
           (progn
             (setf (symbol-function 'exec-select)
                   (lambda (stmt d p outer)
                     (incf calls)
                     (funcall orig-fn stmt d p outer)))
             (exec-statement-1 db
               (mk-update "t"
                          (list (list :multi-col '("a" "b")
                                      (mk-subq "SELECT v, v FROM (SELECT random() AS v) s"))
                                (cons "c" :default)))
               nil))
        (setf (symbol-function 'exec-select) orig-fn))
      (let ((rows (qrows "SELECT id, a, b, c FROM t ORDER BY id")))
        ;; 3 outer rows * (1 outer exec-select + 1 inner derived-table exec-select) = 6
        ;; If evaluated per-column it would be 12!
        (format t "KV:calls:~D~%" calls)
        (format t "KV:same_per_row:~A~%"
                (if (every (lambda (r) (and (= (second r) (third r))
                                            (string= (fourth r) "def")))
                           rows)
                    "yes" "no"))))
    ;; PK fast-path safety: WHERE id = 1 with :multi-col using VALUES subquery
    (exec-statement-1 db
      (mk-update "t"
                 (list (list :multi-col '("a" "b") (mk-subq "VALUES (77, 88)")))
                 :where "id = 1")
      nil)
    (format t "KV:after_values:~A~%" (fmt-rows (qrows "SELECT id, a, b, c FROM t WHERE id = 1")))
    ;; WITH CTE subquery + RETURNING
    (let ((res (exec-statement-1 db
                 (mk-update "t"
                            (list (list :multi-col '("a" "b")
                                        (mk-subq "WITH cte AS (SELECT 100 AS x, 200 AS y) SELECT x, y FROM cte")))
                            :where "id = 2"
                            :returning "id, a, b")
                 nil)))
      (format t "KV:cte_ret:~A~%" (fmt-rows (exec-result-rows res))))
    ;; UNION subquery
    (exec-statement-1 db
      (mk-update "t"
                 (list (list :multi-col '("a" "b")
                             (mk-subq "SELECT 5, 6 UNION SELECT 5, 6")))
                 :where "id = 2")
      nil)
    (format t "KV:after_union:~A~%" (fmt-rows (qrows "SELECT id, a, b FROM t WHERE id = 2")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["calls"], "6")
        self.assertEqual(kv["same_per_row"], "yes")
        self.assertEqual(kv["after_values"], "1,77.0,88.0,def")
        self.assertEqual(kv["cte_ret"], "2,100.0,200.0")
        self.assertEqual(kv["after_union"], "2,5.0,6.0")

    def test_constraints_coercion_from_returning_and_rollback(self) -> None:
        expr = r'''
    (ex "CREATE TABLE p (id int PRIMARY KEY)")
    (ex "INSERT INTO p VALUES (1), (2)")
    (ex "CREATE TABLE c (id int PRIMARY KEY, a int NOT NULL, f float8, fk int REFERENCES p(id), CHECK (a > 0))")
    (ex "INSERT INTO c VALUES (1, 10, 1.0, 1), (2, 20, 2.0, 2)")
    (setf (asql-db-foreign-keys db) t)
    ;; 0-row subquery setting NOT NULL column a to NULL -> 23502 rollback
    (capture-err "not_null_zero_row"
      (lambda ()
        (exec-statement-1 db
          (mk-update "c"
                     (list (list :multi-col '("a" "f")
                                 (mk-subq "SELECT 99, 9.5 WHERE o.id = 1")))
                     :alias "o")
          nil)))
    ;; CHECK failure on row 2 -> 23514 rollback
    (capture-err "check_fail"
      (lambda ()
        (exec-statement-1 db
          (mk-update "c"
                     (list (list :multi-col '("a" "f")
                                 (mk-subq "SELECT CASE WHEN o.id = 1 THEN 50 ELSE -5 END, 3.0")))
                     :alias "o")
          nil)))
    ;; UNIQUE/PK failure -> 23505 rollback
    (capture-err "unique_fail"
      (lambda ()
        (exec-statement-1 db
          (mk-update "c"
                     (list (list :multi-col '("id" "a")
                                 (mk-subq "SELECT 1, 99")))
                     :where "id = 2")
          nil)))
    ;; FK failure -> 23503 rollback
    (capture-err "fk_fail"
      (lambda ()
        (exec-statement-1 db
          (mk-update "c"
                     (list (list :multi-col '("a" "fk")
                                 (mk-subq "SELECT 99, 999")))
                     :where "id = 2")
          nil)))
    ;; Type coercion error (22P02) on row 2 -> rollback
    (capture-err "coerce_fail"
      (lambda ()
        (exec-statement-1 db
          (mk-update "c"
                     (list (list :multi-col '("a" "f")
                                 (mk-subq "SELECT CASE WHEN o.id = 1 THEN '50' ELSE 'oops' END, 7")))
                     :alias "o")
          nil)))
    (format t "KV:unchanged:~A~%" (fmt-rows (qrows "SELECT id, a, f, fk FROM c ORDER BY id")))
    ;; UPDATE ... FROM ... RETURNING reflects coerced values (int 7 -> float 7.0, '50' -> 50)
    (let ((res (exec-statement-1 db
                 (mk-update "c"
                            (list (list :multi-col '("a" "f")
                                        (mk-subq "SELECT '50', v.y")))
                            :from "(VALUES (1, 7)) AS v(x, y)"
                            :where "c.id = v.x"
                            :returning "c.id, c.a, c.f, v.y")
                 nil)))
      (format t "KV:from_ret:~A~%" (fmt-rows (exec-result-rows res))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertTrue(kv["not_null_zero_row"].startswith("ERR:23502:"), kv["not_null_zero_row"])
        self.assertTrue(kv["check_fail"].startswith("ERR:23514:"), kv["check_fail"])
        self.assertTrue(kv["unique_fail"].startswith("ERR:23505:"), kv["unique_fail"])
        self.assertTrue(kv["fk_fail"].startswith("ERR:23503:"), kv["fk_fail"])
        self.assertTrue(kv["coerce_fail"].startswith("ERR:22P02:"), kv["coerce_fail"])
        self.assertEqual(kv["unchanged"], "1,10,1.0,1;2,20,2.0,2")
        self.assertEqual(kv["from_ret"], "1,50,7.0,7")

    def test_triggers_and_upsert_multi_col(self) -> None:
        expr = r'''
    (ex "CREATE TABLE trg_t (id int PRIMARY KEY, a int, b int)")
    (ex "CREATE TABLE trg_log (old_a int, new_a int, new_b int)")
    (ex "INSERT INTO trg_t VALUES (1, 10, 20), (2, 30, 40)")
    (ex "CREATE TRIGGER tr_upd AFTER UPDATE OF a ON trg_t BEGIN INSERT INTO trg_log VALUES (OLD.a, NEW.a, NEW.b); END")
    ;; Atomic 21000 rollback with triggers: row 1 returns 1 row, row 2 returns 2 rows -> zero log rows!
    (capture-err "trg_21000"
      (lambda ()
        (exec-statement-1 db
          (mk-update "trg_t"
                     (list (list :multi-col '("b" "a")
                                 (mk-subq "SELECT i.a+1, i.b+1 FROM trg_t i WHERE (o.id = 1 AND i.id = 1) OR o.id = 2")))
                     :alias "o")
          nil)))
    (format t "KV:log_after_err:~A~%" (fmt-rows (qrows "SELECT old_a, new_a, new_b FROM trg_log")))
    (format t "KV:tbl_after_err:~A~%" (fmt-rows (qrows "SELECT id, a, b FROM trg_t ORDER BY id")))
    ;; Successful correlated swap with AFTER UPDATE OF a trigger & RETURNING
    (let ((res (exec-statement-1 db
                 (mk-update "trg_t"
                            (list (list :multi-col '("b" "a")
                                        (mk-subq "SELECT i.a+1, i.b FROM trg_t i WHERE i.id = o.id")))
                            :alias "o"
                            :returning "id, a, b")
                 nil)))
      (format t "KV:trg_ret:~A~%" (fmt-rows (exec-result-rows res))))
    (format t "KV:log_after_ok:~A~%" (fmt-rows (qrows "SELECT old_a, new_a, new_b FROM trg_log ORDER BY old_a")))
    ;; ON CONFLICT (a) DO UPDATE SET (b, a) = (SELECT ...)
    (ex "CREATE TABLE up_t (a int PRIMARY KEY, b text)")
    (ex "INSERT INTO up_t VALUES (1, 'Boo'), (3, 'Zoo')")
    (let* ((ins (p1 "INSERT INTO up_t VALUES (1, 'Bar') ON CONFLICT(a) DO UPDATE SET b = 'tmp' RETURNING a, b")))
      (setf (asql.sql::stmt-insert-upsert-sets ins)
            (list (list :multi-col '("b" "a") (mk-subq "SELECT 'Foo', 1"))))
      (let ((res (exec-statement-1 db ins nil)))
        (format t "KV:upsert_uncorr:~A~%" (fmt-rows (exec-result-rows res)))))
    (let* ((ins (p1 "INSERT INTO up_t VALUES (1, 'Baz'), (3, 'Zaz') ON CONFLICT(a) DO UPDATE SET b = 'tmp' RETURNING a, b")))
      (setf (asql.sql::stmt-insert-upsert-sets ins)
            (list (list :multi-col '("b" "a")
                        (mk-subq "SELECT i.b || ', Correlated', i.a FROM up_t i WHERE i.a = up_t.a"))))
      (let ((res (exec-statement-1 db ins nil)))
        (format t "KV:upsert_corr:~A~%" (fmt-rows (exec-result-rows res)))))
    ;; S235 (:target-elems ...) guard raises 42P10 instead of bogus 42703 / crash
    (capture-err "target_elems_guard"
      (lambda ()
        (let ((ins (p1 "INSERT INTO up_t VALUES (9, 'X') ON CONFLICT(a) DO NOTHING")))
          (setf (asql.sql::stmt-insert-upsert-target ins)
                (list :target-elems
                      (list (list :expr (asql.sql:make-col-expr :name "a") :collation nil :opclass nil))
                      :where nil))
          (exec-statement-1 db ins nil))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertTrue(kv["trg_21000"].startswith("ERR:21000:"), kv["trg_21000"])
        self.assertEqual(kv["log_after_err"], "")
        self.assertEqual(kv["tbl_after_err"], "1,10,20;2,30,40")
        self.assertEqual(kv["trg_ret"], "1,20,11;2,40,31")
        self.assertEqual(kv["log_after_ok"], "10,20,11;30,40,31")
        self.assertEqual(kv["upsert_uncorr"], "1,Foo")
        self.assertEqual(kv["upsert_corr"], "1,Foo, Correlated;3,Zoo, Correlated")
        self.assertTrue(kv["target_elems_guard"].startswith("ERR:42P10:"), kv["target_elems_guard"])

    def test_astra_audit_regressions(self) -> None:
        expr = r'''
    ;; 1. P1: No-conflict UPSERT still validates multi-col subquery arity (42601)
    (ex "CREATE TABLE au_up (a int PRIMARY KEY, b text)")
    (ex "INSERT INTO au_up VALUES (1, 'keep')")
    (capture-err "upsert_no_conflict_arity"
      (lambda ()
        (let ((ins (p1 "INSERT INTO au_up VALUES (99, 'new') ON CONFLICT(a) DO UPDATE SET b = 'tmp'")))
          (setf (asql.sql::stmt-insert-upsert-sets ins)
                (list (list :multi-col '("b" "a") (mk-subq "SELECT 'only_one'"))))
          (exec-statement-1 db ins nil))))
    (format t "KV:upsert_rows:~A~%" (fmt-rows (qrows "SELECT a, b FROM au_up ORDER BY a")))

    ;; 2. P1: Trigger deleting a later planned row must NOT resurrect/duplicate it
    (ex "CREATE TABLE au_del (id int PRIMARY KEY, a int, b int)")
    (ex "INSERT INTO au_del VALUES (1, 10, 20), (2, 30, 40)")
    (ex "CREATE TRIGGER tr_del_next AFTER UPDATE OF a ON au_del WHEN OLD.id = 1 BEGIN DELETE FROM au_del WHERE id = 2; END")
    (let ((res (exec-statement-1 db
                 (mk-update "au_del"
                            (list (list :multi-col '("a" "b")
                                        (mk-subq "SELECT o.a+1, o.b+1")))
                            :alias "o"
                            :returning "id, a, b")
                 nil)))
      (format t "KV:del_tag:~A~%" (exec-result-tag res))
      (format t "KV:del_ret:~A~%" (fmt-rows (exec-result-rows res))))
    (format t "KV:del_rows:~A~%" (fmt-rows (qrows "SELECT id, a, b FROM au_del ORDER BY id")))

    ;; 3. P1: UPDATE ... FROM ... RETURNING 1/0 leaves table untouched
    (ex "CREATE TABLE au_ret (id int PRIMARY KEY, a int, b int)")
    (ex "INSERT INTO au_ret VALUES (1, 10, 20)")
    (capture-err "from_ret_div0"
      (lambda ()
        (exec-statement-1 db
          (mk-update "au_ret"
                     (list (list :multi-col '("a" "b") (mk-subq "SELECT 99, 88")))
                     :from "(VALUES (1)) AS v(x)"
                     :where "au_ret.id = v.x"
                     :returning "1 / 0")
          nil)))
    (format t "KV:ret_rows:~A~%" (fmt-rows (qrows "SELECT id, a, b FROM au_ret ORDER BY id")))

    ;; 4. P2: Dotted (:multi-col . 17) and non-query subquery payload raise 42601 cleanly
    (capture-err "dotted_entry"
      (lambda ()
        (exec-statement-1 db
          (mk-update "au_ret" (list (cons :multi-col 17)))
          nil)))
    (capture-err "bad_subq_payload"
      (lambda ()
        (exec-statement-1 db
          (mk-update "au_ret"
                     (list (list :multi-col '("a" "b")
                                 (asql.sql::make-subquery-expr :query 42))))
          nil)))

    ;; 5. P2: Plain-only duplicate target column in PG mode raises 42701
    (capture-err "pg_plain_dup"
      (lambda ()
        (exec-statement-1 db
          (mk-update "au_ret"
                     (list (cons "a" (asql.sql:make-lit-expr :value 1))
                           (cons "a" (asql.sql:make-lit-expr :value 2))))
          nil)))

    ;; 6. P2: Triggered UPDATE ... FROM ... RETURNING calls build-from on stmt-update-from exactly once
    (ex "CREATE TABLE au_bf (id int PRIMARY KEY, a int, b int)")
    (ex "INSERT INTO au_bf VALUES (1, 5, 6)")
    (ex "CREATE TRIGGER tr_bf AFTER UPDATE OF a ON au_bf BEGIN UPDATE au_ret SET b = b WHERE id = 999; END")
    (let* ((orig-bf (symbol-function 'build-from))
           (stmt-bf (mk-update "au_bf"
                               (list (list :multi-col '("a" "b") (mk-subq "SELECT 7, 8")))
                               :from "(VALUES (1)) AS v(x)"
                               :where "au_bf.id = v.x"
                               :returning "au_bf.id, au_bf.a, au_bf.b"))
           (target-from (asql.sql::stmt-update-from stmt-bf))
           (bf-calls 0))
      (unwind-protect
           (progn
             (setf (symbol-function 'build-from)
                   (lambda (f d p &optional g)
                     (when (eq f target-from)
                       (incf bf-calls))
                     (funcall orig-bf f d p g)))
             (exec-statement-1 db stmt-bf nil))
        (setf (symbol-function 'build-from) orig-bf))
      (format t "KV:bf_calls:~D~%" bf-calls))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertTrue(kv["upsert_no_conflict_arity"].startswith("ERR:42601:"), kv["upsert_no_conflict_arity"])
        self.assertEqual(kv["upsert_rows"], "1,keep")
        self.assertEqual(kv["del_tag"], "UPDATE 1")
        self.assertEqual(kv["del_ret"], "1,11,21")
        self.assertEqual(kv["del_rows"], "1,11,21")
        self.assertTrue(kv["from_ret_div0"].startswith("ERR:22012:"), kv["from_ret_div0"])
        self.assertEqual(kv["ret_rows"], "1,10,20")
        self.assertTrue(kv["dotted_entry"].startswith("ERR:42601:"), kv["dotted_entry"])
        self.assertTrue(kv["bad_subq_payload"].startswith("ERR:42601:"), kv["bad_subq_payload"])
        self.assertTrue(kv["pg_plain_dup"].startswith("ERR:42701:"), kv["pg_plain_dup"])
        self.assertEqual(kv["bf_calls"], "1")


if __name__ == "__main__":
    unittest.main()
