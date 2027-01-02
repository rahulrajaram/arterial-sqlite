#!/usr/bin/env python3
"""Wave 49 S240 tests: PostgreSQL 17.12 ON CONFLICT arbiter index matching.

Tests full arbiter matching in src/exec/engine.lisp:
  - resolve-upsert-target (plain columns + S235 :target-elems/:where specs)
  - row-unique-index-conflict (exact inferred (:arbiter ...) index list)
  - order-independent / duplicate arbiter elems
  - collation & opclass narrowing + cross-match prevention
  - case-sensitive AST equality & fail-closed unknown/subquery nodes
  - conservative partial-index predicate implication
  - 42P10 fail-closed behavior & SQLite dialect preservation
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
        f'         (qrows (sql) (exec-result-rows (ex sql)))\n'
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
        f'         (arbiter-names (spec)\n'
        f'           (if (and (consp spec) (eq (car spec) :arbiter))\n'
        f'               (sort (mapcar #\'asql-index-name (getf (cdr spec) :indexes)) #\'string<)\n'
        f'               spec))\n'
        f'         (capture-err (label fn)\n'
        f'           (handler-case\n'
        f'               (let ((v (funcall fn)))\n'
        f'                 (format t "KV:~A:OK:~A~%" label v))\n'
        f'             (sql-unsupported-error (e)\n'
        f'               (format t "KV:~A:UNSUPPORTED:~A~%" label (asql-error-message e)))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (format t "KV:~A:ERR:~A:~A~%" label (asql-error-code e) (asql-error-message e)))))\n'
        f'         (resolve-sql (sql)\n'
        f'           (let* ((st (p1 sql))\n'
        f'                  (tbl (find-table db (asql.sql::stmt-insert-table st)))\n'
        f'                  (alias (or (asql.sql::stmt-insert-alias st)\n'
        f'                             (asql.sql::stmt-insert-table st))))\n'
        f'             (resolve-upsert-target tbl\n'
        f'                                    (asql.sql::stmt-insert-upsert-target st)\n'
        f'                                    db\n'
        f'                                    (asql.sql::stmt-insert-upsert-action st)\n'
        f'                                    alias))))\n'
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


def _parse_kv(out: str) -> dict[str, str]:
    kv: dict[str, str] = {}
    for line in out.splitlines():
        if line.startswith("KV:"):
            _, k, v = line.split(":", 2)
            kv[k] = v
    return kv


class TestPgW49S240ArbiterMatching(unittest.TestCase):
    def test_expression_and_partial_index_runtime(self) -> None:
        expr = r'''
    (ex "CREATE TABLE insertconflicttest(key int4, fruit text)")

    ;; Expression index tests (insert_conflict.sql:167-177)
    (ex "CREATE UNIQUE INDEX expr_key_index ON insertconflicttest(lower(fruit))")
    (ex "INSERT INTO insertconflicttest VALUES (20, 'Quince') ON CONFLICT (lower(fruit)) DO UPDATE SET fruit = excluded.fruit")
    (ex "INSERT INTO insertconflicttest VALUES (21, 'quince') ON CONFLICT (lower(fruit), lower(fruit)) DO UPDATE SET fruit = excluded.fruit")
    (format t "KV:expr_rows:~A~%" (fmt-rows (qrows "SELECT key, fruit FROM insertconflicttest ORDER BY key")))
    (capture-err "expr_fail_upper"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (22, 'Apricot') ON CONFLICT (upper(fruit)) DO UPDATE SET fruit = excluded.fruit")))
    (capture-err "expr_fail_col"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (23, 'Blackberry') ON CONFLICT (fruit) DO UPDATE SET fruit = excluded.fruit")))
    (ex "DROP INDEX expr_key_index")
    (ex "DELETE FROM insertconflicttest")

    ;; Composite expression index + tricky superset (insert_conflict.sql:182-197)
    (ex "CREATE UNIQUE INDEX expr_comp_key_index ON insertconflicttest(key, lower(fruit))")
    (ex "CREATE UNIQUE INDEX tricky_expr_comp_key_index ON insertconflicttest(key, lower(fruit), upper(fruit))")
    (format t "KV:comp_match:~{~A~^,~}~%"
      (arbiter-names (resolve-sql "INSERT INTO insertconflicttest VALUES (26, 'Fig') ON CONFLICT (lower(fruit), key, lower(fruit), key) DO UPDATE SET fruit = excluded.fruit")))
    (ex "INSERT INTO insertconflicttest VALUES (24, 'Plum') ON CONFLICT (key, lower(fruit)) DO UPDATE SET fruit = excluded.fruit")
    (ex "INSERT INTO insertconflicttest VALUES (25, 'Peach') ON CONFLICT (lower(fruit), key) DO UPDATE SET fruit = excluded.fruit")
    (ex "INSERT INTO insertconflicttest VALUES (24, 'plum') ON CONFLICT (lower(fruit), key, lower(fruit), key) DO UPDATE SET fruit = excluded.fruit")
    (format t "KV:comp_rows:~A~%" (fmt-rows (qrows "SELECT key, fruit FROM insertconflicttest ORDER BY key")))
    (capture-err "comp_fail_upper"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (27, 'Prune') ON CONFLICT (key, upper(fruit)) DO UPDATE SET fruit = excluded.fruit")))
    (capture-err "comp_fail_fruit"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (28, 'Redcurrant') ON CONFLICT (fruit, key) DO UPDATE SET fruit = excluded.fruit")))
    (capture-err "comp_fail_key"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (29, 'Nectarine') ON CONFLICT (key) DO UPDATE SET fruit = excluded.fruit")))
    (ex "DROP INDEX expr_comp_key_index")
    (ex "DROP INDEX tricky_expr_comp_key_index")
    (ex "DELETE FROM insertconflicttest")

    ;; Partial unique index inference (insert_conflict.sql:220-232)
    (ex "CREATE UNIQUE INDEX partial_key_index ON insertconflicttest(key) WHERE fruit LIKE '%berry'")
    (ex "INSERT INTO insertconflicttest VALUES (23, 'Blackberry') ON CONFLICT (key) WHERE fruit LIKE '%berry' DO UPDATE SET fruit = excluded.fruit")
    (ex "INSERT INTO insertconflicttest VALUES (23, 'Strawberry') ON CONFLICT (key) WHERE fruit LIKE '%berry' DO UPDATE SET fruit = excluded.fruit")
    (ex "INSERT INTO insertconflicttest AS t VALUES (23, 'Blackberry') ON CONFLICT (key) WHERE fruit LIKE '%berry' AND t.fruit = 'inconsequential' DO NOTHING")
    (ex "INSERT INTO insertconflicttest VALUES (23, 'Apple') ON CONFLICT (key) WHERE fruit LIKE '%berry' DO UPDATE SET fruit = excluded.fruit")
    (format t "KV:partial_rows:~A~%" (fmt-rows (qrows "SELECT key, fruit FROM insertconflicttest ORDER BY key, fruit")))
    (capture-err "partial_no_where"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (23, 'Blackberry') ON CONFLICT (key) DO UPDATE SET fruit = excluded.fruit")))
    (capture-err "partial_or_where"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (23, 'Blackberry') ON CONFLICT (key) WHERE fruit LIKE '%berry' OR fruit = 'consequential' DO NOTHING")))
    (capture-err "partial_wrong_col"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (23, 'Blackberry') ON CONFLICT (fruit) WHERE fruit LIKE '%berry' DO UPDATE SET fruit = excluded.fruit")))
    (capture-err "partial_wrong_qual"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (23, 'Blackberry') ON CONFLICT (key) WHERE other.fruit LIKE '%berry' DO NOTHING")))
    (capture-err "partial_aliased_away"
      (lambda () (ex "INSERT INTO insertconflicttest AS t VALUES (23, 'Blackberry') ON CONFLICT (key) WHERE insertconflicttest.fruit LIKE '%berry' DO NOTHING")))
    (capture-err "partial_missing_col"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (23, 'Blackberry') ON CONFLICT (key) WHERE nosuchcol LIKE '%berry' DO NOTHING")))
    (capture-err "partial_missing_target_col"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (23, 'Blackberry') ON CONFLICT (nosuchcol) WHERE fruit LIKE '%berry' DO NOTHING")))
    ;; Unrelated partial index collision MUST NOT be swallowed (23505)
    (ex "CREATE UNIQUE INDEX partial_other_index ON insertconflicttest(key) WHERE fruit = 'Apple'")
    (capture-err "partial_non_inferred_23505"
      (lambda () (ex "INSERT INTO insertconflicttest VALUES (23, 'Apple') ON CONFLICT (key) WHERE fruit LIKE '%berry' DO NOTHING")))
    (ex "DROP INDEX partial_other_index")
    (ex "DROP INDEX partial_key_index")

    ;; Planner-style expressions & predicate implication (insert_conflict.sql:276-292)
    (ex "CREATE TABLE insertconflict (a bigint, b bigint)")
    (ex "CREATE UNIQUE INDEX insertconflicti1 ON insertconflict(coalesce(a, 0))")
    (ex "CREATE UNIQUE INDEX insertconflicti2 ON insertconflict(b) WHERE coalesce(a, 1) > 0")
    (ex "INSERT INTO insertconflict VALUES (1, 2) ON CONFLICT (coalesce(a, 0)) DO NOTHING")
    (ex "INSERT INTO insertconflict VALUES (1, 2) ON CONFLICT (b) WHERE coalesce(a, 1) > 0 DO NOTHING")
    (ex "INSERT INTO insertconflict VALUES (1, 2) ON CONFLICT (b) WHERE coalesce(a, 1) > 1 DO NOTHING")
    (ex "INSERT INTO insertconflict VALUES (1, 2) ON CONFLICT (b) WHERE 1 < coalesce(a, 1) DO NOTHING")
    (format t "KV:ic_rows:~A~%" (fmt-rows (qrows "SELECT a, b FROM insertconflict ORDER BY a, b")))
    (capture-err "ic_weaker_ge"
      (lambda () (ex "INSERT INTO insertconflict VALUES (1, 2) ON CONFLICT (b) WHERE coalesce(a, 1) >= 0 DO NOTHING")))
    (capture-err "ic_weaker_ne"
      (lambda () (ex "INSERT INTO insertconflict VALUES (1, 2) ON CONFLICT (b) WHERE coalesce(a, 1) > -1 DO NOTHING")))
    (capture-err "ic_non_matching_expr"
      (lambda () (ex "INSERT INTO insertconflict VALUES (1, 2) ON CONFLICT (coalesce(a, 1)) DO NOTHING")))

    ;; Non-partial unique index accepts any target WHERE
    (ex "CREATE TABLE np_t (k int PRIMARY KEY, v text)")
    (ex "INSERT INTO np_t VALUES (1, 'old')")
    (ex "INSERT INTO np_t VALUES (1, 'new') ON CONFLICT (k) WHERE v = 'new' DO UPDATE SET v = excluded.v")
    (format t "KV:np_rows:~A~%" (fmt-rows (qrows "SELECT k, v FROM np_t")))

    ;; Non-unique index MUST fail closed (42P10)
    (ex "CREATE TABLE nu_t (k int, v text)")
    (ex "CREATE INDEX nu_idx ON nu_t (lower(v))")
    (capture-err "non_unique_42p10"
      (lambda () (ex "INSERT INTO nu_t VALUES (1, 'a') ON CONFLICT (lower(v)) DO NOTHING")))

    ;; Partitioned table with reordered columns (use execute-sql to route through %pg-exec-partition-insert)
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE pt_s240 (a int PRIMARY KEY, b text)") :range '("a"))
    (execute-sql db "CREATE TABLE pt_s240_1 (b text, a int PRIMARY KEY)")
    (exec-pg-attach-partition
     db "pt_s240" "pt_s240_1" (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (execute-sql db "INSERT INTO pt_s240 (a, b) VALUES (1, 'old')")
    (execute-sql db "INSERT INTO pt_s240 (a, b) VALUES (1, 'new') ON CONFLICT (a) WHERE b = 'new' DO UPDATE SET b = excluded.b")
    (format t "KV:pt_rows:~A~%" (fmt-rows (exec-result-rows (execute-sql db "SELECT a, b FROM pt_s240_1"))))
    ;; Remap re-resolves leaf indexes (never copies parent asql-index object onto leaf)
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE pte (a int, b text)") :range '("a"))
    (execute-sql db "CREATE TABLE pte_1 (b text, a int)")
    (exec-pg-attach-partition
     db "pte" "pte_1" (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (execute-sql db "CREATE UNIQUE INDEX pte_expr_ix ON pte (a, lower(b))")
    (execute-sql db "CREATE UNIQUE INDEX pte_1_expr_ix ON pte_1 (lower(b), a)")
    (let* ((pt (find-table db "pte"))
           (lt (find-table db "pte_1"))
           (resolved (resolve-upsert-target
                      pt
                      (asql.sql::stmt-insert-upsert-target
                       (p1 "INSERT INTO pte VALUES (1, 'X') ON CONFLICT (a, lower(b)) DO NOTHING"))
                      db :nothing "pte"))
           (remapped (%pg-remap-upsert-clauses
                      pt lt (list (list resolved :nothing nil nil)) db))
           (lixs (getf (cdr (first (first remapped))) :indexes)))
      (format t "KV:remap_expr_ix:~{~A~^,~}~%" (mapcar #'asql-index-name lixs)))
    ;; Fail closed when leaf lacks matching expression index (and without db)
    (execute-sql db "DROP INDEX pte_1_expr_ix")
    (capture-err "remap_missing_leaf_ix"
      (lambda ()
        (let* ((pt (find-table db "pte"))
               (lt (find-table db "pte_1"))
               (resolved (resolve-upsert-target
                          pt
                          (asql.sql::stmt-insert-upsert-target
                           (p1 "INSERT INTO pte VALUES (1, 'X') ON CONFLICT (a, lower(b)) DO NOTHING"))
                          db :nothing "pte")))
          (%pg-remap-upsert-clauses pt lt (list (list resolved :nothing nil nil)) db))))
    (capture-err "remap_no_db"
      (lambda ()
        (let* ((pt (find-table db "pte"))
               (lt (find-table db "pte_1"))
               (resolved (resolve-upsert-target
                          pt
                          (asql.sql::stmt-insert-upsert-target
                           (p1 "INSERT INTO pte VALUES (1, 'X') ON CONFLICT (a, lower(b)) DO NOTHING"))
                          db :nothing "pte")))
          (%pg-remap-upsert-clauses pt lt (list (list resolved :nothing nil nil))))))
    ;; Reordered leaf + partial index: matching predicate ok, weaker predicate fails closed (42P10)
    (execute-sql db "DROP INDEX pte_expr_ix")
    (execute-sql db "CREATE UNIQUE INDEX pte_part_ix ON pte (a) WHERE a > 0")
    (execute-sql db "CREATE UNIQUE INDEX pte_1_part_weak ON pte_1 (a) WHERE a > 10")
    (capture-err "remap_partial_weak"
      (lambda ()
        (let* ((pt (find-table db "pte"))
               (lt (find-table db "pte_1"))
               (resolved (resolve-upsert-target
                          pt
                          (asql.sql::stmt-insert-upsert-target
                           (p1 "INSERT INTO pte VALUES (1, 'X') ON CONFLICT (a) WHERE a > 0 DO NOTHING"))
                          db :nothing "pte")))
          (%pg-remap-upsert-clauses pt lt (list (list resolved :nothing nil nil)) db))))
    (execute-sql db "DROP INDEX pte_1_part_weak")
    (execute-sql db "CREATE UNIQUE INDEX pte_1_part_ok ON pte_1 (a) WHERE a > 0")
    (let* ((pt (find-table db "pte"))
           (lt (find-table db "pte_1"))
           (resolved (resolve-upsert-target
                      pt
                      (asql.sql::stmt-insert-upsert-target
                       (p1 "INSERT INTO pte VALUES (1, 'X') ON CONFLICT (a) WHERE a > 0 DO NOTHING"))
                      db :nothing "pte"))
           (remapped (%pg-remap-upsert-clauses
                      pt lt (list (list resolved :nothing nil nil)) db)))
      (format t "KV:remap_partial_ok:~{~A~^,~}~%"
              (mapcar #'asql-index-name (getf (cdr (first (first remapped))) :indexes))))
    ;; Invalid qualifier in compound WHERE rejected on BOTH non-partial and partial indexes (42P01)
    (ex "CREATE TABLE qchk (a int PRIMARY KEY, b int)")
    (capture-err "bad_qual_non_partial"
      (lambda () (ex "INSERT INTO qchk AS x VALUES (1, 2) ON CONFLICT (a) WHERE x.b > 0 AND qchk.b > 10 DO NOTHING")))
    (ex "CREATE TABLE qchk_p (a int, b int)")
    (ex "CREATE UNIQUE INDEX qchk_p_ix ON qchk_p (a) WHERE b > 0")
    (capture-err "bad_qual_partial"
      (lambda () (ex "INSERT INTO qchk_p AS x VALUES (1, 2) ON CONFLICT (a) WHERE x.b > 0 AND qchk_p.b > 10 DO NOTHING")))
    (capture-err "bad_qual_target_elem"
      (lambda () (ex "INSERT INTO qchk VALUES (1, 2) ON CONFLICT (other.a) DO NOTHING")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["expr_rows"], "20,quince")
        self.assertTrue(kv["expr_fail_upper"].startswith("ERR:42P10:"), kv["expr_fail_upper"])
        self.assertTrue(kv["expr_fail_col"].startswith("ERR:42P10:"), kv["expr_fail_col"])
        self.assertEqual(kv["comp_match"], "expr_comp_key_index")
        self.assertEqual(kv["comp_rows"], "24,plum;25,Peach")
        self.assertTrue(kv["comp_fail_upper"].startswith("ERR:42P10:"), kv["comp_fail_upper"])
        self.assertTrue(kv["comp_fail_fruit"].startswith("ERR:42P10:"), kv["comp_fail_fruit"])
        self.assertTrue(kv["comp_fail_key"].startswith("ERR:42P10:"), kv["comp_fail_key"])
        self.assertEqual(kv["partial_rows"], "23,Apple;23,Strawberry")
        self.assertTrue(kv["partial_no_where"].startswith("ERR:42P10:"), kv["partial_no_where"])
        self.assertTrue(kv["partial_or_where"].startswith("ERR:42P10:"), kv["partial_or_where"])
        self.assertTrue(kv["partial_wrong_col"].startswith("ERR:42P10:"), kv["partial_wrong_col"])
        self.assertTrue(kv["partial_wrong_qual"].startswith("ERR:42P01:"), kv["partial_wrong_qual"])
        self.assertTrue(kv["partial_aliased_away"].startswith("ERR:42P01:"), kv["partial_aliased_away"])
        self.assertTrue(kv["partial_missing_col"].startswith("ERR:42703:"), kv["partial_missing_col"])
        self.assertTrue(kv["partial_missing_target_col"].startswith("ERR:42703:"), kv["partial_missing_target_col"])
        self.assertTrue(kv["partial_non_inferred_23505"].startswith("ERR:23505:"), kv["partial_non_inferred_23505"])
        self.assertEqual(kv["ic_rows"], "1,2")
        self.assertTrue(kv["ic_weaker_ge"].startswith("ERR:42P10:"), kv["ic_weaker_ge"])
        self.assertTrue(kv["ic_weaker_ne"].startswith("ERR:42P10:"), kv["ic_weaker_ne"])
        self.assertTrue(kv["ic_non_matching_expr"].startswith("ERR:42P10:"), kv["ic_non_matching_expr"])
        self.assertEqual(kv["np_rows"], "1,new")
        self.assertTrue(kv["non_unique_42p10"].startswith("ERR:42P10:"), kv["non_unique_42p10"])
        self.assertEqual(kv["pt_rows"], "1,new")
        self.assertEqual(kv["remap_expr_ix"], "pte_1_expr_ix")
        self.assertTrue(kv["remap_missing_leaf_ix"].startswith("ERR:42P10:"), kv["remap_missing_leaf_ix"])
        self.assertTrue(kv["remap_no_db"].startswith("ERR:42P10:"), kv["remap_no_db"])
        self.assertTrue(kv["remap_partial_weak"].startswith("ERR:42P10:"), kv["remap_partial_weak"])
        self.assertEqual(kv["remap_partial_ok"], "pte_1_part_ok")
        self.assertTrue(kv["bad_qual_non_partial"].startswith("ERR:42P01:"), kv["bad_qual_non_partial"])
        self.assertTrue(kv["bad_qual_partial"].startswith("ERR:42P01:"), kv["bad_qual_partial"])
        self.assertTrue(kv["bad_qual_target_elem"].startswith("ERR:42P01:"), kv["bad_qual_target_elem"])

    def test_collation_opclass_and_cross_match(self) -> None:
        expr = r'''
    (ex "CREATE TABLE ict(key int4, fruit text)")
    (let* ((tbl (find-table db "ict"))
           (ih (db-index-hash-for-table db "ict"))
           (lower-fruit (asql.sql::make-func-expr
                         :name "lower"
                         :args (list (asql.sql::make-col-expr :name "fruit"))))
           (upper-fruit (asql.sql::make-func-expr
                         :name "upper"
                         :args (list (asql.sql::make-col-expr :name "fruit")))))
      (setf (gethash "op_index_key" ih)
            (make-asql-index :name "op_index_key" :table "ict"
                             :columns '("key" "fruit") :unique t
                             :key-colls '(nil nil)
                             :key-opclasses '(nil "text_pattern_ops")))
      (setf (gethash "collation_index_key" ih)
            (make-asql-index :name "collation_index_key" :table "ict"
                             :columns '("key" "fruit") :unique t
                             :key-colls '(nil "C")
                             :key-opclasses '(nil nil)))
      (setf (gethash "both_index_key" ih)
            (make-asql-index :name "both_index_key" :table "ict"
                             :columns '("key" "fruit") :unique t
                             :key-colls '(nil "C")
                             :key-opclasses '(nil "text_pattern_ops")))
      (setf (gethash "both_index_expr_key" ih)
            (make-asql-index :name "both_index_expr_key" :table "ict"
                             :columns nil :unique t
                             :key-exprs (list (asql.sql::make-col-expr :name "key") lower-fruit)
                             :key-colls '(nil "C")
                             :key-opclasses '(nil "text_pattern_ops")))
      (labels ((infer (sql)
                 (format nil "~{~A~^,~}" (arbiter-names (resolve-sql sql)))))
        (format t "KV:m23:~A~%" (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (key, fruit) DO NOTHING"))
        (format t "KV:m24:~A~%" (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (fruit, key, fruit, key) DO NOTHING"))
        (format t "KV:m25:~A~%" (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (lower(fruit), key, lower(fruit), key) DO NOTHING"))
        (format t "KV:m32:~A~%" (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (key, fruit text_pattern_ops) DO NOTHING"))
        (format t "KV:m35:~A~%" (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (key, fruit COLLATE \"C\") DO NOTHING"))
        (format t "KV:m38:~A~%" (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (fruit COLLATE \"C\" text_pattern_ops, key) DO NOTHING"))
        (format t "KV:m41:~A~%" (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (lower(fruit) COLLATE \"C\", key, key) DO NOTHING"))
        (format t "KV:m56:~A~%" (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (fruit, key, fruit text_pattern_ops, key) DO NOTHING"))
        (format t "KV:m57:~A~%" (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (lower(fruit) COLLATE \"C\" text_pattern_ops, key, key) DO NOTHING"))
        (format t "KV:m_pgcat:~A~%" (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (fruit pg_catalog.text_pattern_ops, key) DO NOTHING"))
        (capture-err "m_other_schema"
          (lambda () (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (fruit myschema.text_pattern_ops, key) DO NOTHING")))
        (capture-err "m_binary_vs_c"
          (lambda () (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (key, fruit COLLATE \"BINARY\" text_pattern_ops) DO NOTHING")))
        (capture-err "m_posix_none"
          (lambda () (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (key, fruit COLLATE \"POSIX\") DO NOTHING")))
        ;; Row conflict check uses ONLY the inferred subset (non-inferred index raises 23505)
        (ex "INSERT INTO ict VALUES (1, 'Apple')")
        (ex "INSERT INTO ict VALUES (1, 'Apple') ON CONFLICT (key, fruit COLLATE \"C\") DO NOTHING")
        ;; Clear and test cross-match prevention (insert_conflict.sql:67-72)
        (clrhash ih)
        (setf (gethash "cross_match" ih)
              (make-asql-index :name "cross_match" :table "ict"
                               :columns nil :unique t
                               :key-exprs (list lower-fruit upper-fruit)
                               :key-colls '("C" nil)
                               :key-opclasses '(nil "text_pattern_ops")))
        (capture-err "cross_fail"
          (lambda () (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (lower(fruit) text_pattern_ops, upper(fruit) COLLATE \"C\") DO NOTHING")))
        (format t "KV:cross_ok:~A~%"
          (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (lower(fruit) COLLATE \"C\", upper(fruit) text_pattern_ops) DO NOTHING"))
        ;; Same-expr duplicate keys cannot cross-match either
        (clrhash ih)
        (setf (gethash "dup_cross" ih)
              (make-asql-index :name "dup_cross" :table "ict"
                               :columns nil :unique t
                               :key-exprs (list (asql.sql::make-col-expr :name "fruit")
                                                (asql.sql::make-col-expr :name "fruit"))
                               :key-colls '("C" nil)
                               :key-opclasses '(nil "text_pattern_ops")))
        (capture-err "dup_cross_fail"
          (lambda () (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (fruit COLLATE \"C\" text_pattern_ops) DO NOTHING")))
        ;; Mismatched metadata lengths and inconsistent collate-expr fail closed
        (clrhash ih)
        (setf (gethash "bad_len" ih)
              (make-asql-index :name "bad_len" :table "ict"
                               :columns '("key" "fruit") :unique t
                               :key-colls '("C")))
        (capture-err "bad_len_fail"
          (lambda () (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (key, fruit) DO NOTHING")))
        (clrhash ih)
        (setf (gethash "bad_coll_mismatch" ih)
              (make-asql-index :name "bad_coll_mismatch" :table "ict"
                               :columns nil :unique t
                               :key-exprs (list (asql.sql::make-collate-expr
                                                 :arg (asql.sql::make-col-expr :name "fruit")
                                                 :collation "POSIX"))
                               :key-colls '("C")))
        (capture-err "bad_coll_mismatch_fail"
          (lambda () (infer "INSERT INTO ict VALUES (0, 'x') ON CONFLICT (fruit) DO NOTHING")))
        ;; Non-matching (:arbiter :indexes nil) in row-unique-index-conflict MUST NOT scan all indexes
        (clrhash ih)
        (setf (gethash "other_uniq" ih)
              (make-asql-index :name "other_uniq" :table "ict"
                               :columns '("key") :unique t))
        (let ((r (row-unique-index-conflict tbl (vector 1 "Apple") (asql-table-rows tbl) db nil
                                            '(:arbiter :constraints nil :indexes nil))))
          (format t "KV:empty_arbiter_hit:~A~%" (if r "HIT" "NIL")))
        ;; Explicit default btree opclasses inferred from declared PG column types
        (ex "CREATE TABLE def_op (k int4 PRIMARY KEY, s text UNIQUE, n bigint UNIQUE, c char(4) UNIQUE)")
        (capture-err "def_op_int4_ok"
          (lambda () (ex "INSERT INTO def_op VALUES (1, 'a', 10, 'abcd') ON CONFLICT (k pg_catalog.int4_ops) DO NOTHING")))
        (capture-err "def_op_int8_fail"
          (lambda () (ex "INSERT INTO def_op VALUES (1, 'a', 10, 'abcd') ON CONFLICT (k pg_catalog.int8_ops) DO NOTHING")))
        (capture-err "def_op_text_ok"
          (lambda () (ex "INSERT INTO def_op VALUES (1, 'a', 10, 'abcd') ON CONFLICT (s text_ops) DO NOTHING")))
        (capture-err "def_op_text_pat_fail"
          (lambda () (ex "INSERT INTO def_op VALUES (1, 'a', 10, 'abcd') ON CONFLICT (s text_pattern_ops) DO NOTHING")))
        (capture-err "def_op_bigint_ok"
          (lambda () (ex "INSERT INTO def_op VALUES (1, 'a', 10, 'abcd') ON CONFLICT (n int8_ops) DO NOTHING")))
        (capture-err "def_op_bpchar_ok"
          (lambda () (ex "INSERT INTO def_op VALUES (1, 'a', 10, 'abcd') ON CONFLICT (c pg_catalog.bpchar_ops) DO NOTHING")))
        (capture-err "def_op_char_text_fail"
          (lambda () (ex "INSERT INTO def_op VALUES (1, 'a', 10, 'abcd') ON CONFLICT (c text_ops) DO NOTHING")))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["m23"], "both_index_key,collation_index_key,op_index_key")
        self.assertEqual(kv["m24"], "both_index_key,collation_index_key,op_index_key")
        self.assertEqual(kv["m25"], "both_index_expr_key")
        self.assertEqual(kv["m32"], "both_index_key,op_index_key")
        self.assertEqual(kv["m35"], "both_index_key,collation_index_key")
        self.assertEqual(kv["m38"], "both_index_key")
        self.assertEqual(kv["m41"], "both_index_expr_key")
        self.assertEqual(kv["m56"], "both_index_key,op_index_key")
        self.assertEqual(kv["m57"], "both_index_expr_key")
        self.assertEqual(kv["m_pgcat"], "both_index_key,op_index_key")
        self.assertTrue(kv["m_other_schema"].startswith("ERR:42P10:"), kv["m_other_schema"])
        self.assertEqual(kv["m_binary_vs_c"], "OK:op_index_key")
        self.assertTrue(kv["m_posix_none"].startswith("ERR:42P10:"), kv["m_posix_none"])
        self.assertTrue(kv["cross_fail"].startswith("ERR:42P10:"), kv["cross_fail"])
        self.assertEqual(kv["cross_ok"], "cross_match")
        self.assertTrue(kv["dup_cross_fail"].startswith("ERR:42P10:"), kv["dup_cross_fail"])
        self.assertTrue(kv["bad_len_fail"].startswith("ERR:42P10:"), kv["bad_len_fail"])
        self.assertTrue(kv["bad_coll_mismatch_fail"].startswith("ERR:42P10:"), kv["bad_coll_mismatch_fail"])
        self.assertEqual(kv["empty_arbiter_hit"], "NIL")
        self.assertTrue(kv["def_op_int4_ok"].startswith("OK:"), kv["def_op_int4_ok"])
        self.assertTrue(kv["def_op_int8_fail"].startswith("ERR:42P10:"), kv["def_op_int8_fail"])
        self.assertTrue(kv["def_op_text_ok"].startswith("OK:"), kv["def_op_text_ok"])
        self.assertTrue(kv["def_op_text_pat_fail"].startswith("ERR:42P10:"), kv["def_op_text_pat_fail"])
        self.assertTrue(kv["def_op_bigint_ok"].startswith("OK:"), kv["def_op_bigint_ok"])
        self.assertTrue(kv["def_op_bpchar_ok"].startswith("OK:"), kv["def_op_bpchar_ok"])
        self.assertTrue(kv["def_op_char_text_fail"].startswith("ERR:42P10:"), kv["def_op_char_text_fail"])

    def test_ast_equality_implication_and_sqlite_parity(self) -> None:
        pg_expr = r'''
    (let* ((a (asql.sql::make-col-expr :name "a"))
           (lit-big (asql.sql::make-lit-expr :value "Berry"))
           (lit-sml (asql.sql::make-lit-expr :value "berry"))
           (lit-i1 (asql.sql::make-lit-expr :value 1))
           (lit-f1 (asql.sql::make-lit-expr :value 1.0d0))
           (lit-t  (asql.sql::make-lit-expr :value 1 :bool-p t))
           (lit-neg1 (asql.sql::make-unary-expr :op :neg :arg (asql.sql::make-lit-expr :value 1)))
           (lit-neg2 (asql.sql::make-unary-expr :op :neg :arg (asql.sql::make-lit-expr :value 2)))
           (lit-15 (asql.sql::make-lit-expr :value 1.5d0))
           (lit-0  (asql.sql::make-lit-expr :value 0)))
      (format t "KV:case_str:~A~%" (%pg-arbiter-expr-equal-p lit-big lit-sml))
      (format t "KV:int_vs_flt:~A~%" (%pg-arbiter-expr-equal-p lit-i1 lit-f1))
      (format t "KV:bool_vs_int:~A~%" (%pg-arbiter-expr-equal-p lit-t lit-i1))
      (format t "KV:gt_neg:~A~%"
        (%pg-predicate-implies-p (asql.sql::make-binary-expr :op :gt :left a :right lit-neg1)
                                 (asql.sql::make-binary-expr :op :gt :left a :right lit-neg2)
                                 nil nil))
      (format t "KV:gt_flt_int:~A~%"
        (%pg-predicate-implies-p (asql.sql::make-binary-expr :op :gt :left a :right lit-15)
                                 (asql.sql::make-binary-expr :op :gt :left a :right lit-i1)
                                 nil nil))
      (format t "KV:huge_eq_not_ne:~A~%"
        (%pg-predicate-implies-p
         (asql.sql::make-binary-expr :op :eq :left a :right (asql.sql::make-lit-expr :value 9007199254740993))
         (asql.sql::make-binary-expr :op :ne :left a :right (asql.sql::make-lit-expr :value 9007199254740992))
         nil nil))
      (format t "KV:ge_not_gt:~A~%"
        (%pg-predicate-implies-p (asql.sql::make-binary-expr :op :ge :left a :right lit-i1)
                                 (asql.sql::make-binary-expr :op :gt :left a :right lit-i1)
                                 nil nil))
      (format t "KV:gt_ne_same:~A~%"
        (%pg-predicate-implies-p (asql.sql::make-binary-expr :op :gt :left a :right lit-i1)
                                 (asql.sql::make-binary-expr :op :ne :left a :right lit-i1)
                                 nil nil))
      (format t "KV:gt_not_ne_hi:~A~%"
        (%pg-predicate-implies-p (asql.sql::make-binary-expr :op :gt :left a :right lit-0)
                                 (asql.sql::make-binary-expr :op :ne :left a :right lit-i1)
                                 nil nil))
      (format t "KV:nested_coll:~A~%"
        (%pg-arbiter-expr-equal-p
         (asql.sql::make-collate-expr :arg (asql.sql::make-collate-expr :arg a :collation "POSIX") :collation "C")
         (asql.sql::make-collate-expr :arg a :collation "C")))
      (format t "KV:or_implies_or:~A~%"
        (%pg-predicate-implies-p
         (asql.sql::make-binary-expr :op :or
           :left (asql.sql::make-binary-expr :op :gt :left a :right (asql.sql::make-lit-expr :value 5))
           :right (asql.sql::make-binary-expr :op :lt :left a :right lit-neg2))
         (asql.sql::make-binary-expr :op :or
           :left (asql.sql::make-binary-expr :op :gt :left a :right lit-0)
           :right (asql.sql::make-binary-expr :op :lt :left a :right lit-neg1))
         nil nil))
      (capture-err "empty_elems"
        (lambda ()
          (ex "CREATE TABLE emp_t (a int PRIMARY KEY)")
          (resolve-upsert-target (find-table db "emp_t")
                                 '(:target-elems nil :where nil) db :nothing)))
      (capture-err "malformed_elem"
        (lambda ()
          (resolve-upsert-target (find-table db "emp_t")
                                 '(:target-elems ((:collation "C")) :where nil) db :nothing)))
      (capture-err "malformed_coll_type"
        (lambda ()
          (resolve-upsert-target (find-table db "emp_t")
                                 (list :target-elems
                                       (list (list :expr a :collation 123 :opclass nil))
                                       :where nil)
                                 db :nothing)))
      (capture-err "malformed_op_type"
        (lambda ()
          (resolve-upsert-target (find-table db "emp_t")
                                 (list :target-elems
                                       (list (list :expr a :collation nil :opclass :bad))
                                       :where nil)
                                 db :nothing)))
      (capture-err "dotted_elem"
        (lambda ()
          (resolve-upsert-target (find-table db "emp_t")
                                 (list :target-elems
                                       (list (cons :expr (cons a (cons :collation "C"))))
                                       :where nil)
                                 db :nothing)))
      (capture-err "circular_elems"
        (lambda ()
          (let ((cyc (list (list :expr a :collation nil :opclass nil))))
            (setf (cdr cyc) cyc)
            (resolve-upsert-target (find-table db "emp_t")
                                   (list :target-elems cyc :where nil)
                                   db :nothing))))
      (format t "KV:nan_safe:~A~%"
        (multiple-value-bind (v ok)
            (%pg-numeric-literal-value (asql.sql::make-lit-expr :value #+sbcl (sb-int:with-float-traps-masked (:invalid) (/ 0.0d0 0.0d0)) #-sbcl :null))
          (declare (ignore v))
          ok)))
'''
        kv = _parse_kv(_run_lisp(pg_expr, dialect="pg"))
        self.assertEqual(kv["case_str"], "NIL")
        self.assertEqual(kv["int_vs_flt"], "NIL")
        self.assertEqual(kv["bool_vs_int"], "NIL")
        self.assertEqual(kv["gt_neg"], "T")
        self.assertEqual(kv["gt_flt_int"], "NIL")
        self.assertEqual(kv["huge_eq_not_ne"], "NIL")
        self.assertEqual(kv["ge_not_gt"], "NIL")
        self.assertEqual(kv["gt_ne_same"], "T")
        self.assertEqual(kv["gt_not_ne_hi"], "NIL")
        self.assertEqual(kv["nested_coll"], "NIL")
        self.assertEqual(kv["or_implies_or"], "T")
        self.assertTrue(kv["empty_elems"].startswith("ERR:42601:"), kv["empty_elems"])
        self.assertTrue(kv["malformed_elem"].startswith("ERR:42P10:"), kv["malformed_elem"])
        self.assertTrue(kv["malformed_coll_type"].startswith("ERR:42P10:"), kv["malformed_coll_type"])
        self.assertTrue(kv["malformed_op_type"].startswith("ERR:42P10:"), kv["malformed_op_type"])
        self.assertTrue(kv["dotted_elem"].startswith("ERR:42P10:"), kv["dotted_elem"])
        self.assertTrue(kv["circular_elems"].startswith("ERR:42P10:"), kv["circular_elems"])
        self.assertEqual(kv["nan_safe"], "NIL")

        sq_expr = r'''
    (ex "CREATE TABLE sq_t (a INTEGER, b INTEGER PRIMARY KEY)")
    (let ((tbl (find-table db "sq_t")))
      (format t "KV:sq_any:~S~%" (resolve-upsert-target tbl :any db :update))
      (format t "KV:sq_cols:~A~%" (resolve-upsert-target tbl '("b") db :update))
      (capture-err "sq_elems"
        (lambda ()
          (resolve-upsert-target tbl
                                 (list :target-elems
                                       (list (list :expr (asql.sql::make-col-expr :name "b")
                                                   :collation nil :opclass nil))
                                       :where nil)
                                 db :nothing))))
'''
        sq_kv = _parse_kv(_run_lisp(sq_expr, dialect="sqlite"))
        self.assertEqual(sq_kv["sq_any"], ":ANY")
        self.assertEqual(sq_kv["sq_cols"], "(1)")
        self.assertTrue(sq_kv["sq_elems"].startswith("ERR:42601:"), sq_kv["sq_elems"])


if __name__ == "__main__":
    unittest.main()
