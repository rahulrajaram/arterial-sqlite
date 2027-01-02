#!/usr/bin/env python3
"""Wave 34 S138 tests: DROP TYPE in stmt-touches-temp-p & s12_25 0A000 gate.

Covers src/exec/engine-ddl-core.lisp:
1. PR #36 fix in stmt-touches-temp-p for %stmt-drop-type-p:
   - pg_temp.foo and temp.foo return T (even if absent / IF EXISTS)
   - unqualified foo returns T when it resolves to a TEMP composite type
     (including when shadowing a permanent public.foo)
   - public.foo returns NIL even when a TEMP type of the same name exists
   - unqualified permanent type returns NIL
   - mixed DROP TYPE (one temp, one perm) returns NIL from stmt-touches-temp-p
     (matching DROP TABLE / TRUNCATE `every` semantics) and is rewritten by
     %tx-rewrite-drop-type-perm so only the permanent target is logged/replayed
   - nonexistent unqualified type returns NIL
2. Isolated transaction BEGIN -> CREATE TEMP TYPE -> DROP TYPE -> COMMIT:
   - Shadowing a permanent type with a TEMP type and dropping the unqualified
     name in an isolated TX commits cleanly and preserves the permanent type
     on the shared DB
   - Dropping pg_temp.<name> in an isolated TX commits cleanly without 42704
   - Dropping public.<name> in an isolated TX replays and drops the permanent
     type on the shared DB
   - Mixed DROP TYPE pg_temp.t, public.p drops pg_temp.t locally AND replays
     only DROP TYPE public.p on shared (without 42704)
   - Mixed DROP TYPE t, p (unqualified shadowing temp t + perm p) drops temp t
     locally, preserves permanent t on shared, AND replays DROP TYPE p on shared
3. Architectural 0A000 gate for s12_25 (INSERT INTO perm_view SELECT FROM v_tmp
   inside an isolated TX) remains enforced.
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


_HELPER_PREFIX = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-false (cond msg)
           (when cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-sqlstate (fn expected msg)
           (let ((got nil))
             (handler-case (funcall fn)
               (sql-runtime-error (e)
                 (setq got (asql.util:asql-error-code e))))
             (unless (and got (string= got expected))
               (error "ASSERT-FAIL: ~A (expected ~A got ~S)" msg expected got))))
         (exec-sql (db sql)
           (let ((res nil))
             (dolist (s (asql.sql::parse-sql-all sql))
               (setq res (exec-statement db s nil)))
             res))
         (make-isolated-session (shared)
           (let ((db (%make-asql-db
                      :tables (asql-db-tables shared)
                      :indexes (asql-db-indexes shared)
                      :dirty-tables (make-hash-table :test 'equal)
                      :dirty-indexes (make-hash-table :test 'equal)
                      :layout (make-hash-table :test 'equal)
                      :btree-roots (make-hash-table :test 'equal)
                      :path (asql-db-path shared))))
             (setf (asql-db-pager db) (asql-db-pager shared)
                   (asql-db-wal db) (asql-db-wal shared)
                   (asql-db-shared db) shared)
             db)))
'''


class TestW34S138DdlTx(unittest.TestCase):
    def test_stmt_touches_temp_p_drop_type(self) -> None:
        expr = _HELPER_PREFIX + r'''
  (let* ((db (open-db ":memory:")))
    (exec-sql db "CREATE TYPE perm_only AS (a INT)")
    (exec-sql db "CREATE TYPE shadowed_t AS (a INT)")
    (exec-sql db "CREATE TEMP TYPE shadowed_t AS (b TEXT)")
    (exec-sql db "CREATE TEMP TYPE temp_only AS (c INT)")

    (let ((st-pg-temp-missing (asql.sql::make-stmt-drop-type :names '("pg_temp.no_such") :if-exists t))
          (st-temp-missing (asql.sql::make-stmt-drop-type :names '("temp.no_such") :if-exists t))
          (st-temp-only (asql.sql::make-stmt-drop-type :names '("temp_only")))
          (st-shadowed-unqual (asql.sql::make-stmt-drop-type :names '("shadowed_t")))
          (st-shadowed-public (asql.sql::make-stmt-drop-type :names '("public.shadowed_t")))
          (st-perm-only (asql.sql::make-stmt-drop-type :names '("perm_only")))
          (st-mixed (asql.sql::make-stmt-drop-type :names '("pg_temp.temp_only" "perm_only")))
          (st-mixed-unqual (asql.sql::make-stmt-drop-type :names '("temp_only" "perm_only")))
          (st-nonexistent (asql.sql::make-stmt-drop-type :names '("no_such_type"))))
      (assert-true (stmt-touches-temp-p db st-pg-temp-missing) "pg_temp.no_such")
      (assert-true (stmt-touches-temp-p db st-temp-missing) "temp.no_such")
      (assert-true (stmt-touches-temp-p db st-temp-only) "unqualified temp_only")
      (assert-true (stmt-touches-temp-p db st-shadowed-unqual) "shadowed unqualified")
      (assert-false (stmt-touches-temp-p db st-shadowed-public) "public.shadowed_t")
      (assert-false (stmt-touches-temp-p db st-perm-only) "perm_only")
      (assert-false (stmt-touches-temp-p db st-mixed) "mixed pg_temp + perm uses every")
      (assert-false (stmt-touches-temp-p db st-mixed-unqual) "mixed unqual temp + perm uses every")
      (assert-false (stmt-touches-temp-p db st-nonexistent) "nonexistent unqualified"))
    (format t "TOUCHES_TEMP_DROP_TYPE_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("TOUCHES_TEMP_DROP_TYPE_OK", out)

    def test_isolated_tx_drop_temp_type_commit_preserves_perm(self) -> None:
        expr = _HELPER_PREFIX + r'''
  (let* ((shared (open-db ":memory:"))
         (sess (make-isolated-session shared)))
    (exec-sql shared "CREATE TYPE shared_t AS (a INT)")
    (exec-sql shared "CREATE TYPE drop_me AS (a INT)")
    (assert-true (find-composite-type shared "shared_t") "shared_t exists initially")
    (assert-true (find-composite-type shared "drop_me") "drop_me exists initially")

    ;; Case 1: Create temp type shadowing shared_t, drop unqualified inside isolated TX, COMMIT.
    (exec-sql sess "BEGIN")
    (assert-true (db-isolated-p sess) "session is isolated after BEGIN")
    (exec-sql sess "CREATE TEMP TYPE shared_t AS (b TEXT)")
    (exec-sql sess "DROP TYPE shared_t")
    (exec-sql sess "CREATE TEMP TYPE only_tmp AS (c INT)")
    (exec-sql sess "DROP TYPE pg_temp.only_tmp")
    (assert-false (some (lambda (e) (%stmt-drop-type-p (first e))) (asql-db-txlog sess))
                  "temp DROP TYPE statements must not be recorded in txlog")
    (exec-sql sess "COMMIT")
    ;; Permanent shared_t MUST still exist in shared DB.
    (assert-true (find-composite-type shared "shared_t")
                 "permanent shared_t preserved after dropping shadowing temp type")
    (assert-false (asql-type-temp (find-composite-type shared "shared_t"))
                  "shared_t in shared DB is permanent")

    ;; Case 2: Dropping public.drop_me in an isolated TX MUST be logged in txlog
    ;; and replayed to drop it on shared on COMMIT (when present in sess catalog).
    (setf (gethash "drop_me" (db-main-types sess))
          (gethash "drop_me" (db-main-types shared)))
    (exec-sql sess "BEGIN")
    (exec-sql sess "CREATE TEMP TYPE drop_me AS (x INT)")
    (exec-sql sess "DROP TYPE public.drop_me")
    (assert-true (some (lambda (e) (%stmt-drop-type-p (first e))) (asql-db-txlog sess))
                 "permanent DROP TYPE public.drop_me must be recorded in txlog")
    (exec-sql sess "COMMIT")
    (assert-false (find-composite-type shared "drop_me")
                  "permanent drop_me dropped on shared after COMMIT")

    ;; Case 3: Mixed DROP TYPE pg_temp.mix_tmp, public.mix_perm inside isolated TX.
    (exec-sql shared "CREATE TYPE mix_perm AS (a INT)")
    (setf (gethash "mix_perm" (db-main-types sess))
          (gethash "mix_perm" (db-main-types shared)))
    (exec-sql sess "BEGIN")
    (exec-sql sess "CREATE TEMP TYPE mix_tmp AS (x INT)")
    (exec-sql sess "DROP TYPE pg_temp.mix_tmp, public.mix_perm")
    (let ((dt-entries (remove-if-not (lambda (e) (%stmt-drop-type-p (first e)))
                                     (asql-db-txlog sess))))
      (assert-true (= (length dt-entries) 1) "mixed DROP TYPE logs 1 entry")
      (assert-true (equal (asql.sql::stmt-drop-type-names (first (first dt-entries)))
                          '("public.mix_perm"))
                   "mixed qualified DROP TYPE logs only public.mix_perm"))
    (exec-sql sess "COMMIT")
    (assert-false (find-composite-type shared "mix_perm")
                  "mix_perm dropped on shared after mixed qualified DROP TYPE COMMIT")

    ;; Case 4: Mixed unqualified DROP TYPE shared_t, mix_perm2 (shared_t shadowed by TEMP).
    (exec-sql shared "CREATE TYPE mix_perm2 AS (a INT)")
    (setf (gethash "mix_perm2" (db-main-types sess))
          (gethash "mix_perm2" (db-main-types shared)))
    (exec-sql sess "BEGIN")
    (exec-sql sess "CREATE TEMP TYPE shared_t AS (x INT)")
    (exec-sql sess "DROP TYPE shared_t, mix_perm2")
    (let ((dt-entries (remove-if-not (lambda (e) (%stmt-drop-type-p (first e)))
                                     (asql-db-txlog sess))))
      (assert-true (= (length dt-entries) 1) "mixed unqualified DROP TYPE logs 1 entry")
      (assert-true (equal (asql.sql::stmt-drop-type-names (first (first dt-entries)))
                          '("mix_perm2"))
                   "mixed unqualified DROP TYPE logs only mix_perm2"))
    (exec-sql sess "COMMIT")
    (assert-true (find-composite-type shared "shared_t")
                 "permanent shared_t preserved after mixed unqualified DROP TYPE COMMIT")
    (assert-false (find-composite-type shared "mix_perm2")
                  "mix_perm2 dropped on shared after mixed unqualified DROP TYPE COMMIT")

    (format t "ISOLATED_TX_DROP_TYPE_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("ISOLATED_TX_DROP_TYPE_OK", out)

    def test_s12_25_perm_view_insert_from_temp_in_tx_stays_0a000(self) -> None:
        expr = _HELPER_PREFIX + r'''
  (let* ((shared (open-db ":memory:"))
         (sess (make-isolated-session shared)))
    (exec-sql shared "CREATE TABLE s12_perm_log (id INT, note TEXT)")
    (exec-sql shared "CREATE VIEW v_perm_log AS SELECT id, note FROM s12_perm_log")
    (exec-sql sess "CREATE TEMP TABLE t_src (id INT, note TEXT)")
    (exec-sql sess "INSERT INTO t_src VALUES (1, 'tmp1')")
    (exec-sql sess "CREATE TEMP VIEW v_tmp AS SELECT id, UPPER(note) AS unote FROM t_src")
    (exec-sql sess "BEGIN")
    (assert-sqlstate
     (lambda () (exec-sql sess "INSERT INTO v_perm_log SELECT id, unote FROM v_tmp"))
     "0A000"
     "s12_25 perm view INSERT from temp view in isolated TX")
    (exec-sql sess "ROLLBACK")
    (format t "S12_25_GATE_0A000_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("S12_25_GATE_0A000_OK", out)


if __name__ == "__main__":
    unittest.main()
