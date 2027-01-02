#!/usr/bin/env python3
"""Wave 58 S277 tests: PG parser unlocks (transactions + aggregate ORDER BY).

Covers:
1. Combined SET TRANSACTION modes & [NOT] DEFERRABLE captured in parse-tx-modes:
   - Single ISOLATION LEVEL or READ ONLY/WRITE keeps legacy stmt-set AST.
   - Combined modes or [NOT] DEFERRABLE emit (:set-transaction :isolation ... :read-only ... :deferrable ...)
     under (and (postgres-dialect-p) *pg-enable-next-ast*).
   - parse-tx-modes returns 4th value (:deferrable | :not-deferrable | NIL).
   - BEGIN / START TRANSACTION preserves legacy 6-element plist when DEFERRABLE omitted,
     and appends :deferrable when present under PG *pg-enable-next-ast*.
2. COMMIT/END/ROLLBACK/ABORT [WORK|TRANSACTION] AND [NO] CHAIN:
   - AND CHAIN emits (:commit-chain) / (:rollback-chain).
   - AND NO CHAIN emits ordinary stmt-commit / stmt-rollback.
3. In-call ORDER BY on unknown/user-defined aggregates (aggregates:651..763, 901):
   - Non-builtin functions (aggfstr, aggfns, custom) parse with :order-by and fail with
     runtime 42883 when executed instead of parse-time 42601.
   - Queries with USING ~<~ advance past the ORDER BY gate to 0A000.
   - Known scalar builtins (UPPER, COALESCE, ABS, LOWER) keep strict 42601.
4. Flag-off (*pg-enable-next-ast* nil) preserves legacy 0A000 / 42601.
5. SQLite dialect remains fail-closed and unchanged.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")
PG17_SQL_DIR = "/workspace/.agent-state/arterial-sql/pg17-regress/sql"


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
        f'(in-package #:asql.sql)\n'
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
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


def _lisp_escape(s: str) -> str:
    return s.replace("\\", "\\\\").replace('"', '\\"')


def _read_sql_stmt(filename: str, start_line: int) -> str:
    path = os.path.join(PG17_SQL_DIR, filename)
    with open(path) as f:
        lines = f.read().splitlines()
    buf = []
    for i in range(start_line - 1, len(lines)):
        line = lines[i]
        buf.append(line)
        if ";" in line:
            break
    stmt = "\n".join(buf).strip()
    semi = stmt.find(";")
    if semi >= 0:
        stmt = stmt[:semi]
    return stmt.strip()


class TestW58S277Parser(unittest.TestCase):
    def test_set_transaction_modes_and_begin_deferrable(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err (sql expected-code msg)
           (let ((code nil))
             (handler-case (parse-sql sql)
               (sql-unsupported-error (e) (setq code (asql-error-code e)))
               (sql-syntax-error (e) (setq code (asql-error-code e))))
             (assert-equal code expected-code msg))))
  ;; Single isolation / read-only modes keep legacy stmt-set
  (let ((st (parse-sql "SET TRANSACTION ISOLATION LEVEL SERIALIZABLE")))
    (assert-true (stmt-set-p st) "single iso is stmt-set")
    (assert-equal (stmt-set-name st) "transaction_isolation" "single iso name")
    (assert-equal (stmt-set-value st) "serializable" "single iso val"))
  (let ((st (parse-sql "SET TRANSACTION READ ONLY")))
    (assert-true (stmt-set-p st) "single ro is stmt-set")
    (assert-equal (stmt-set-name st) "transaction_read_only" "single ro name")
    (assert-equal (stmt-set-value st) "on" "single ro val"))
  (let ((st (parse-sql "SET TRANSACTION READ WRITE")))
    (assert-true (stmt-set-p st) "single rw is stmt-set")
    (assert-equal (stmt-set-value st) "off" "single rw val"))

  ;; Combined modes (transactions.sql:63) and [NOT] DEFERRABLE
  (assert-equal (parse-sql "SET TRANSACTION ISOLATION LEVEL SERIALIZABLE, READ ONLY, DEFERRABLE")
                '(:set-transaction :isolation "serializable" :read-only :read-only :deferrable :deferrable)
                "tx:63 combined")
  (assert-equal (parse-sql "SET TRANSACTION ISOLATION LEVEL REPEATABLE READ, READ WRITE")
                '(:set-transaction :isolation "repeatable read" :read-only :read-write :deferrable nil)
                "combined iso+rw")
  (assert-equal (parse-sql "SET TRANSACTION READ ONLY, NOT DEFERRABLE")
                '(:set-transaction :isolation nil :read-only :read-only :deferrable :not-deferrable)
                "ro + not deferrable")
  (assert-equal (parse-sql "SET TRANSACTION DEFERRABLE")
                '(:set-transaction :isolation nil :read-only nil :deferrable :deferrable)
                "deferrable alone")
  (assert-equal (parse-sql "SET TRANSACTION NOT DEFERRABLE")
                '(:set-transaction :isolation nil :read-only nil :deferrable :not-deferrable)
                "not deferrable alone")
  ;; Space-separated without commas, last wins for repeated modes
  (assert-equal (parse-sql "SET TRANSACTION READ ONLY READ WRITE DEFERRABLE NOT DEFERRABLE")
                '(:set-transaction :isolation nil :read-only :read-write :deferrable :not-deferrable)
                "last wins")

  ;; BEGIN / START TRANSACTION deferrable capture
  (let ((st (parse-sql "START TRANSACTION READ WRITE")))
    (assert-equal (stmt-begin-mode st) '(:lock :deferred :isolation nil :read-only :read-write)
                  "begin without deferrable keeps 6-elt plist"))
  (let ((st (parse-sql "START TRANSACTION ISOLATION LEVEL REPEATABLE READ, READ WRITE, DEFERRABLE")))
    (assert-equal (stmt-begin-mode st)
                  '(:lock :deferred :isolation "repeatable read" :read-only :read-write :deferrable :deferrable)
                  "tx:449 start deferrable"))
  (let ((st (parse-sql "START TRANSACTION ISOLATION LEVEL SERIALIZABLE, READ WRITE, NOT DEFERRABLE")))
    (assert-equal (stmt-begin-mode st)
                  '(:lock :deferred :isolation "serializable" :read-only :read-write :deferrable :not-deferrable)
                  "tx:504 start not deferrable"))

  ;; Syntax errors
  (assert-err "SET TRANSACTION" "42601" "empty SET TRANSACTION")
  (assert-err "SET TRANSACTION READ BOGUS" "42601" "invalid READ mode")
  (assert-err "SET TRANSACTION ISOLATION LEVEL BOGUS" "42601" "invalid isolation")
  (format t "SET_TX_OK~%"))
'''
        self.assertIn("SET_TX_OK", _run_lisp(expr))

    def test_tx_and_chain(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err (sql expected-code msg)
           (let ((code nil))
             (handler-case (parse-sql sql)
               (sql-unsupported-error (e) (setq code (asql-error-code e)))
               (sql-syntax-error (e) (setq code (asql-error-code e))))
             (assert-equal code expected-code msg))))
  ;; AND CHAIN
  (assert-equal (parse-sql "COMMIT AND CHAIN") '(:commit-chain) "commit and chain")
  (assert-equal (parse-sql "COMMIT WORK AND CHAIN") '(:commit-chain) "commit work and chain")
  (assert-equal (parse-sql "COMMIT TRANSACTION AND CHAIN") '(:commit-chain) "commit tx and chain")
  (assert-equal (parse-sql "END AND CHAIN") '(:commit-chain) "end and chain")
  (assert-equal (parse-sql "END WORK AND CHAIN") '(:commit-chain) "end work and chain")
  (assert-equal (parse-sql "ROLLBACK AND CHAIN") '(:rollback-chain) "rollback and chain")
  (assert-equal (parse-sql "ROLLBACK WORK AND CHAIN") '(:rollback-chain) "rollback work and chain")
  (assert-equal (parse-sql "ROLLBACK TRANSACTION AND CHAIN") '(:rollback-chain) "rollback tx and chain")
  (assert-equal (parse-sql "ABORT AND CHAIN") '(:rollback-chain) "abort and chain")
  (assert-equal (parse-sql "ABORT TRANSACTION AND CHAIN") '(:rollback-chain) "abort tx and chain")
  ;; AND NO CHAIN -> ordinary commit/rollback
  (assert-true (stmt-commit-p (parse-sql "COMMIT AND NO CHAIN")) "commit and no chain")
  (assert-true (stmt-commit-p (parse-sql "END WORK AND NO CHAIN")) "end work and no chain")
  (assert-true (stmt-rollback-p (parse-sql "ROLLBACK AND NO CHAIN")) "rollback and no chain")
  (assert-true (stmt-rollback-p (parse-sql "ABORT TRANSACTION AND NO CHAIN")) "abort tx and no chain")
  ;; ROLLBACK TO SAVEPOINT still works
  (let ((st (parse-sql "ROLLBACK TO SAVEPOINT sp1")))
    (assert-true (stmt-rollback-to-p st) "rollback to sp")
    (assert-equal (stmt-rollback-to-name st) "sp1" "rollback to sp name"))
  ;; Invalid syntax
  (assert-err "COMMIT AND" "42601" "commit and missing chain")
  (assert-err "COMMIT AND NO" "42601" "commit and no missing chain")
  (assert-err "ROLLBACK AND" "42601" "rollback and missing chain")
  (assert-err "ROLLBACK TO SAVEPOINT sp1 AND CHAIN" "42601" "rollback to sp and chain")
  (format t "CHAIN_OK~%"))
'''
        self.assertIn("CHAIN_OK", _run_lisp(expr))

    def test_agg_in_call_order_by_and_pg17_regress(self) -> None:
        # Select statements from aggregates.sql without USING ~<~
        ok_parse_lines = [653, 656, 668, 718, 726, 733, 759, 761, 763, 765]
        # Note: line numbers in pg17-regress/sql/aggregates.sql (wave57.json uses start line offset by -2)
        exec_42883_lines = [653, 656, 668, 759, 761, 763, 765]
        using_0a000_lines = [662, 665, 671, 740, 747]

        checks = [
            '(labels ((assert-true (cond msg) (unless cond (error "ASSERT-FAIL: ~A" msg)))',
            '         (assert-equal (a b msg) (unless (equal a b) (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))',
            '         (assert-err (sql expected-code msg)',
            '           (let ((code nil))',
            '             (handler-case (parse-sql sql)',
            '               (sql-unsupported-error (e) (setq code (asql-error-code e)))',
            '               (sql-syntax-error (e) (setq code (asql-error-code e))))',
            '             (assert-equal code expected-code msg))))',
            '  ;; Known scalar builtins keep strict 42601',
            '  (assert-err "SELECT UPPER(tag ORDER BY tag) FROM t" "42601" "upper order by")',
            '  (assert-err "SELECT COALESCE(1, 2 ORDER BY 1)" "42601" "coalesce order by")',
            '  (assert-err "SELECT ABS(1 ORDER BY 1)" "42601" "abs order by")',
            '  (assert-err "SELECT LOWER(x ORDER BY x) FROM t" "42601" "lower order by")',
            '  ;; Custom/unknown aggregate ORDER BY parses cleanly',
            '  (let* ((st (parse-sql "SELECT my_agg(a, b ORDER BY b DESC) FROM t"))',
            '         (fn (select-item-expr (first (stmt-select-columns st)))))',
            '    (assert-true (func-expr-p fn) "my_agg func-expr")',
            '    (assert-equal (length (func-expr-order-by fn)) 1 "my_agg order-by len")',
            '    (assert-equal (order-item-dir (first (func-expr-order-by fn))) :desc "my_agg order-by dir"))',
        ]
        if os.path.isdir(PG17_SQL_DIR):
            for ln in ok_parse_lines:
                sql = _lisp_escape(_read_sql_stmt("aggregates.sql", ln))
                checks.append(f'  (assert-true (not (null (parse-sql "{sql}"))) "aggregates:{ln} parse")')
            for ln in using_0a000_lines:
                sql = _lisp_escape(_read_sql_stmt("aggregates.sql", ln))
                checks.append(f'  (assert-err "{sql}" "0A000" "aggregates:{ln} USING 0A000")')
            # Execute the non-view SELECTs and verify 42883 runtime error
            checks.append('  (let ((db (asql.exec:open-db ":memory:")))')
            for ln in exec_42883_lines:
                sql = _lisp_escape(_read_sql_stmt("aggregates.sql", ln))
                checks.append(
                    f'    (let ((code nil))'
                    f'      (handler-case (asql.exec:execute-sql db "{sql}")'
                    f'        (asql.util:sql-runtime-error (e) (setq code (asql.util:asql-error-code e))))'
                    f'      (assert-equal code "42883" "aggregates:{ln} runtime 42883"))'
                )
            checks.append('    (asql.exec:close-db db))')
            # transactions.sql:63 real query
            tx63 = _lisp_escape(_read_sql_stmt("transactions.sql", 63))
            checks.append(
                f'  (assert-equal (parse-sql "{tx63}")'
                f'                \'(:set-transaction :isolation "serializable" :read-only :read-only :deferrable :deferrable)'
                f'                "transactions.sql:63")'
            )
        checks.append('  (format t "AGG_ORDER_OK~%"))')
        self.assertIn("AGG_ORDER_OK", _run_lisp("\n".join(checks)))

    def test_flag_off_and_sqlite_unchanged(self) -> None:
        pg_flag_off = r'''
(let ((*pg-enable-next-ast* nil))
  (labels ((assert-err (sql expected-code msg)
             (let ((code nil))
               (handler-case (parse-sql sql)
                 (sql-unsupported-error (e) (setq code (asql-error-code e)))
                 (sql-syntax-error (e) (setq code (asql-error-code e))))
               (unless (equal code expected-code)
                 (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg code expected-code)))))
    (assert-err "SET TRANSACTION ISOLATION LEVEL SERIALIZABLE, READ ONLY, DEFERRABLE" "0A000" "flag-off combined set tx")
    (assert-err "SET TRANSACTION DEFERRABLE" "0A000" "flag-off deferrable")
    (assert-err "COMMIT AND CHAIN" "0A000" "flag-off commit chain")
    (assert-err "ROLLBACK AND CHAIN" "0A000" "flag-off rollback chain")
    (assert-err "SELECT aggfns(distinct a,b,c order by b) FROM t" "42601" "flag-off aggfns order by")
    (format t "FLAG_OFF_OK~%")))
'''
        self.assertIn("FLAG_OFF_OK", _run_lisp(pg_flag_off, dialect="pg"))

        sqlite_expr = r'''
(labels ((assert-err (sql expected-code msg)
           (let ((code nil))
             (handler-case (parse-sql sql)
               (sql-unsupported-error (e) (setq code (asql-error-code e)))
               (sql-syntax-error (e) (setq code (asql-error-code e))))
             (unless (equal code expected-code)
               (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg code expected-code)))))
  (assert-err "SET TRANSACTION ISOLATION LEVEL SERIALIZABLE, READ ONLY" "0A000" "sqlite combined set tx")
  (assert-err "SET TRANSACTION DEFERRABLE" "42601" "sqlite deferrable")
  (assert-err "COMMIT AND CHAIN" "42601" "sqlite commit and chain")
  (assert-err "COMMIT AND NO CHAIN" "42601" "sqlite commit and no chain")
  (assert-err "ROLLBACK AND CHAIN" "42601" "sqlite rollback and chain")
  (assert-err "SELECT aggfns(a ORDER BY a) FROM t" "42601" "sqlite aggfns order by")
  (format t "SQLITE_OK~%"))
'''
        self.assertIn("SQLITE_OK", _run_lisp(sqlite_expr, dialect="sqlite"))


if __name__ == "__main__":
    unittest.main()
