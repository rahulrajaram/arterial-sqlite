#!/usr/bin/env python3
"""Wave 35 S142 tests: DDL Domain Dispatch & Isolated-TX Guard.

Covers src/exec/engine-ddl-core.lisp:
1. Standalone load safety (fboundp/funcall guards before S141 AST merges).
2. Predicates: %stmt-create-domain-p, %stmt-drop-domain-p, stmt-schema-mutating-p,
   tx-replayable-p, stmt-declares-temp-p, stmt-touches-temp-p (including
   pg_temp./temp./shadowed/public./perm/mixed/nonexistent).
3. exec-statement-1 dispatch to exec-create-domain and exec-drop-domains-multi
   in PostgreSQL dialect (temp, not-null, default, default-text, checks,
   if-exists, cascade).
4. Isolated transaction replay safety for DROP DOMAIN:
   - Shadowing temp domain dropped unqualified preserves perm domain on shared.
   - pg_temp.<name> drop is not logged in txlog.
   - public.<name> drop is logged and replayed on shared on COMMIT.
   - Mixed qualified & unqualified DROP DOMAIN rewrites txlog to perm-only.
   - Stale *tx-drop-domain-perm-names* cache is cleared on commit/rollback.
5. Dialect guard: CREATE DOMAIN and DROP DOMAIN raise sql-unsupported-error
   in SQLite dialect.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg", stub_ast: bool = False) -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    stub_block = _STUB_AST if stub_ast else ""
    driver = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f'{stub_block}'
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


# Defines the exact S141 AST contract at top level only when not yet loaded (standalone mode).
_STUB_AST = r'''
(in-package #:asql.sql)
(unless (fboundp 'stmt-create-domain-p)
  (defstruct stmt-create-domain
    name base-type temp not-null default default-text checks)
  (defstruct stmt-drop-domain
    names if-exists cascade))
'''

_HELPER_PREFIX = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-false (cond msg)
           (when cond (error "ASSERT-FAIL: ~A" msg)))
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


class TestW35S142DomainDispatch(unittest.TestCase):
    def test_standalone_guards_without_s141_ast(self) -> None:
        """Before stubs are defined, non-domain statements must evaluate cleanly."""
        expr = r'''
(let ((st (first (asql.sql::parse-sql-all "CREATE TABLE t (a INT)"))))
  (when (%stmt-create-domain-p st) (error "non-domain matched create-domain"))
  (when (%stmt-drop-domain-p st) (error "non-domain matched drop-domain"))
  (unless (stmt-schema-mutating-p st) (error "CREATE TABLE not schema-mutating"))
  (format t "STANDALONE_GUARDS_OK~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("STANDALONE_GUARDS_OK", out)

    def test_predicates_and_stmt_touches_temp_p(self) -> None:
        expr = _HELPER_PREFIX + r'''
  (let* ((db (open-db ":memory:"))
         (cd-perm (funcall 'asql.sql::make-stmt-create-domain
                           :name "posint" :base-type "int4" :not-null t))
         (cd-temp (funcall 'asql.sql::make-stmt-create-domain
                           :name "t_dom" :base-type "text" :temp t))
         (dd-pg-temp-missing (funcall 'asql.sql::make-stmt-drop-domain
                                      :names '("pg_temp.no_such") :if-exists t))
         (dd-temp-missing (funcall 'asql.sql::make-stmt-drop-domain
                                   :names '("temp.no_such") :if-exists t))
         (dd-temp-only (funcall 'asql.sql::make-stmt-drop-domain :names '("temp_only")))
         (dd-shadowed-unqual (funcall 'asql.sql::make-stmt-drop-domain :names '("shadowed_d")))
         (dd-shadowed-public (funcall 'asql.sql::make-stmt-drop-domain :names '("public.shadowed_d")))
         (dd-perm-only (funcall 'asql.sql::make-stmt-drop-domain :names '("perm_only")))
         (dd-mixed (funcall 'asql.sql::make-stmt-drop-domain :names '("pg_temp.temp_only" "perm_only")))
         (dd-mixed-unqual (funcall 'asql.sql::make-stmt-drop-domain :names '("temp_only" "perm_only")))
         (dd-nonexistent (funcall 'asql.sql::make-stmt-drop-domain :names '("no_such_dom"))))
    (assert-true (%stmt-create-domain-p cd-perm) "%stmt-create-domain-p")
    (assert-true (%stmt-drop-domain-p dd-perm-only) "%stmt-drop-domain-p")
    (assert-true (stmt-schema-mutating-p cd-perm) "create-domain schema-mutating")
    (assert-true (stmt-schema-mutating-p dd-perm-only) "drop-domain schema-mutating")
    (assert-true (tx-replayable-p cd-perm) "create-domain tx-replayable")
    (assert-true (tx-replayable-p dd-perm-only) "drop-domain tx-replayable")
    (assert-false (stmt-declares-temp-p cd-perm) "perm create-domain not temp")
    (assert-true (stmt-declares-temp-p cd-temp) "temp create-domain is temp")
    (assert-true (stmt-touches-temp-p db cd-temp) "temp create-domain touches temp")
    (assert-false (stmt-touches-temp-p db cd-perm) "perm create-domain does not touch temp")

    (exec-create-domain db "perm_only" "int4")
    (exec-create-domain db "shadowed_d" "int4")
    (exec-create-domain db "shadowed_d" "text" :temp t)
    (exec-create-domain db "temp_only" "int4" :temp t)

    (assert-true (stmt-touches-temp-p db dd-pg-temp-missing) "pg_temp.no_such")
    (assert-true (stmt-touches-temp-p db dd-temp-missing) "temp.no_such")
    (assert-true (stmt-touches-temp-p db dd-temp-only) "unqualified temp_only")
    (assert-true (stmt-touches-temp-p db dd-shadowed-unqual) "shadowed unqualified")
    (assert-false (stmt-touches-temp-p db dd-shadowed-public) "public.shadowed_d")
    (assert-false (stmt-touches-temp-p db dd-perm-only) "perm_only")
    (assert-false (stmt-touches-temp-p db dd-mixed) "mixed pg_temp + perm uses every")
    (assert-false (stmt-touches-temp-p db dd-mixed-unqual) "mixed unqual temp + perm uses every")
    (assert-false (stmt-touches-temp-p db dd-nonexistent) "nonexistent unqualified")
    (format t "PREDICATES_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg", stub_ast=True)
        self.assertIn("PREDICATES_OK", out)

    def test_dispatch_and_isolated_tx_replay(self) -> None:
        expr = _HELPER_PREFIX + r'''
  (let* ((shared (open-db ":memory:"))
         (sess (make-isolated-session shared)))
    ;; Direct dispatch: CREATE DOMAIN with all AST attributes
    (let ((res (exec-statement
                shared
                (funcall 'asql.sql::make-stmt-create-domain
                         :name "posint" :base-type "int4"
                         :not-null t :default 1 :default-text "1"
                         :checks '(("pos" "VALUE > 0")))
                nil)))
      (assert-true (and (exec-result-p res)
                        (string= (exec-result-tag res) "CREATE DOMAIN"))
                   "CREATE DOMAIN tag"))
    (let ((dom (find-domain shared "posint")))
      (assert-true dom "posint created")
      (assert-true (asql-domain-not-null dom) "posint not-null")
      (assert-true (equal (asql-domain-default-text dom) "1") "posint default-text")
      (assert-true (equal (asql-domain-checks dom) '(("pos" "VALUE > 0"))) "posint checks"))

    ;; Setup perm domains on shared
    (exec-create-domain shared "shared_d" "int4")
    (exec-create-domain shared "drop_me" "int4")

    ;; Case 1: Shadowing temp domain dropped unqualified inside isolated TX -> preserves perm on shared
    (exec-sql sess "BEGIN")
    (assert-true (db-isolated-p sess) "session isolated")
    (exec-statement sess
                    (funcall 'asql.sql::make-stmt-create-domain
                             :name "shared_d" :base-type "text" :temp t)
                    nil)
    (exec-statement sess
                    (funcall 'asql.sql::make-stmt-drop-domain :names '("shared_d"))
                    nil)
    (exec-statement sess
                    (funcall 'asql.sql::make-stmt-create-domain
                             :name "only_tmp" :base-type "int4" :temp t)
                    nil)
    (exec-statement sess
                    (funcall 'asql.sql::make-stmt-drop-domain :names '("pg_temp.only_tmp"))
                    nil)
    (assert-false (some (lambda (e) (%stmt-drop-domain-p (first e))) (asql-db-txlog sess))
                  "temp DROP DOMAIN not in txlog")
    (exec-sql sess "COMMIT")
    (assert-true (find-domain shared "shared_d") "permanent shared_d preserved")
    (assert-false (asql-domain-temp (find-domain shared "shared_d")) "shared_d in shared is perm")

    ;; Case 2: Dropping public.drop_me replays on shared on COMMIT
    (setf (gethash "drop_me" (db-main-domains sess))
          (gethash "drop_me" (db-main-domains shared)))
    (exec-sql sess "BEGIN")
    (exec-statement sess
                    (funcall 'asql.sql::make-stmt-create-domain
                             :name "drop_me" :base-type "text" :temp t)
                    nil)
    (exec-statement sess
                    (funcall 'asql.sql::make-stmt-drop-domain :names '("public.drop_me"))
                    nil)
    (assert-true (some (lambda (e) (%stmt-drop-domain-p (first e))) (asql-db-txlog sess))
                 "permanent DROP DOMAIN public.drop_me in txlog")
    (exec-sql sess "COMMIT")
    (assert-false (find-domain shared "drop_me") "drop_me dropped on shared")

    ;; Case 3: Mixed qualified DROP DOMAIN pg_temp.mix_tmp, public.mix_perm
    (exec-create-domain shared "mix_perm" "int4")
    (setf (gethash "mix_perm" (db-main-domains sess))
          (gethash "mix_perm" (db-main-domains shared)))
    (exec-sql sess "BEGIN")
    (exec-statement sess
                    (funcall 'asql.sql::make-stmt-create-domain
                             :name "mix_tmp" :base-type "int4" :temp t)
                    nil)
    (exec-statement sess
                    (funcall 'asql.sql::make-stmt-drop-domain
                             :names '("pg_temp.mix_tmp" "public.mix_perm"))
                    nil)
    (let ((dd-entries (remove-if-not (lambda (e) (%stmt-drop-domain-p (first e)))
                                     (asql-db-txlog sess))))
      (assert-true (= (length dd-entries) 1) "mixed DROP DOMAIN logs 1 entry")
      (assert-true (equal (funcall 'asql.sql::stmt-drop-domain-names
                                   (first (first dd-entries)))
                          '("public.mix_perm"))
                   "mixed qualified logs only public.mix_perm"))
    (exec-sql sess "COMMIT")
    (assert-false (find-domain shared "mix_perm") "mix_perm dropped on shared")

    ;; Case 4: Mixed unqualified DROP DOMAIN shared_d, mix_perm2 (shared_d shadowed by TEMP)
    (exec-create-domain shared "mix_perm2" "int4")
    (setf (gethash "shared_d" (db-main-domains sess))
          (gethash "shared_d" (db-main-domains shared)))
    (setf (gethash "mix_perm2" (db-main-domains sess))
          (gethash "mix_perm2" (db-main-domains shared)))
    (exec-sql sess "BEGIN")
    (exec-statement sess
                    (funcall 'asql.sql::make-stmt-create-domain
                             :name "shared_d" :base-type "text" :temp t)
                    nil)
    (exec-statement sess
                    (funcall 'asql.sql::make-stmt-drop-domain
                             :names '("shared_d" "mix_perm2"))
                    nil)
    (let ((dd-entries (remove-if-not (lambda (e) (%stmt-drop-domain-p (first e)))
                                     (asql-db-txlog sess))))
      (assert-true (= (length dd-entries) 1) "mixed unqual logs 1 entry")
      (assert-true (equal (funcall 'asql.sql::stmt-drop-domain-names
                                   (first (first dd-entries)))
                          '("mix_perm2"))
                   "mixed unqual logs only mix_perm2"))
    (exec-sql sess "COMMIT")
    (assert-true (find-domain shared "shared_d") "shared_d preserved after mixed unqual")
    (assert-false (find-domain shared "mix_perm2") "mix_perm2 dropped after mixed unqual")

    ;; Case 5: Rollback clears stale *tx-drop-domain-perm-names*
    (setf (gethash sess *tx-drop-domain-perm-names*) (cons :stale '("x")))
    (%type-tx-rollback sess)
    (assert-false (gethash sess *tx-drop-domain-perm-names*) "rollback clears cache")
    (format t "DISPATCH_AND_TX_OK~%")))
'''
        out = _run_lisp(expr, dialect="pg", stub_ast=True)
        self.assertIn("DISPATCH_AND_TX_OK", out)

    def test_sqlite_dialect_rejected(self) -> None:
        expr = _HELPER_PREFIX + r'''
  (let ((db (open-db ":memory:"))
        (cd (funcall 'asql.sql::make-stmt-create-domain :name "d1" :base-type "int"))
        (dd (funcall 'asql.sql::make-stmt-drop-domain :names '("d1"))))
    (let ((cd-err nil)
          (dd-err nil))
      (handler-case (exec-statement db cd nil)
        (sql-unsupported-error () (setq cd-err t)))
      (handler-case (exec-statement db dd nil)
        (sql-unsupported-error () (setq dd-err t)))
      (assert-true cd-err "CREATE DOMAIN rejected in sqlite dialect")
      (assert-true dd-err "DROP DOMAIN rejected in sqlite dialect"))
    (format t "SQLITE_GUARD_OK~%")))
'''
        out = _run_lisp(expr, dialect="sqlite", stub_ast=True)
        self.assertIn("SQLITE_GUARD_OK", out)


if __name__ == "__main__":
    unittest.main()
