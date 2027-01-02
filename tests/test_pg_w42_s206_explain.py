#!/usr/bin/env python3
"""Unit tests for Wave 42 (S206): PostgreSQL tableoid system column resolution
in prepare-resolve-col (src/exec/explain.lisp).

Covers:
- PG unqualified tableoid on single table resolves cleanly
- PG qualified t.tableoid resolves cleanly (single table and JOIN with alias)
- PG case-insensitive TABLEOID resolves cleanly
- PG unqualified tableoid across a multi-table JOIN raises 42702
- PG tableoid with no FROM clause and bogus qualifier raise 42703
- PG INSERT/UPDATE/DELETE ... RETURNING tableoid resolve in explain-prepare
- SQLite dialect parity: tableoid and t.tableoid still raise 42703
"""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or "/fast/tmp/arterial-c56/arterial"


def _run_lisp(form: str, dialect: str = "pg", timeout: int = 30) -> str:
    env = os.environ.copy()
    env.pop("ASQL_MODE", None)
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_DIALECT"] = dialect
    load_path = str(REPO_ROOT / "load.lisp")
    expr = f'(load "{load_path}") {form}'
    proc = subprocess.run(
        [ARTERIAL_BIN, "eval", "-p", expr],
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial eval failed (rc={proc.returncode})\n"
            f"STDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    for line in proc.stdout.splitlines():
        if line.startswith("RESULT:"):
            return line[len("RESULT:") :]
    raise AssertionError(
        f"no RESULT: line in output\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
    )


@unittest.skipUnless(
    bool(ARTERIAL_BIN and (shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))),
    "arterial binary unavailable",
)
class TestPgW42S206ExplainTableoid(unittest.TestCase):
    def test_pg_tableoid_resolution_matrix(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE t (id INT, v TEXT);")
  (asql.exec:execute-sql db "CREATE TABLE u (id INT, w TEXT);")
  (flet ((prep-status (sql)
           (handler-case
               (let ((stmt (first (asql.exec::parse-sql-text sql))))
                 (asql.exec::explain-prepare db stmt nil)
                 "OK")
             (asql.exec::sql-runtime-error (e)
               (asql.exec::asql-error-code e)))))
    (format t "RESULT:~{~A~^|~}~%"
            (list
             (prep-status "SELECT tableoid, id FROM t")
             (prep-status "SELECT t.tableoid, id FROM t")
             (prep-status "SELECT TABLEOID FROM t")
             (prep-status "SELECT a.tableoid, b.tableoid FROM t a JOIN u b ON a.id = b.id")
             (prep-status "SELECT tableoid FROM t a JOIN u b ON a.id = b.id")
             (prep-status "SELECT tableoid")
             (prep-status "SELECT nope.tableoid FROM t")
             (prep-status "INSERT INTO t VALUES (1, 'a') RETURNING tableoid")
             (prep-status "UPDATE t SET v = 'b' WHERE id = 1 RETURNING tableoid")
             (prep-status "DELETE FROM t WHERE id = 1 RETURNING t.tableoid")))))
'''
        expected = "OK|OK|OK|OK|42702|42703|42703|OK|OK|OK"
        self.assertEqual(_run_lisp(form, dialect="pg"), expected)

    def test_pg_explain_query_plan_with_tableoid(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE t (id INT, v TEXT);")
  (let* ((inner (first (asql.exec::parse-sql-text
                        "SELECT tableoid::regclass, id FROM t")))
         (res (asql.exec::exec-explain-pg db inner nil '(("COSTS" "OFF")))))
    (format t "RESULT:~A~%" (caar (asql.exec::exec-result-rows res)))))
'''
        self.assertEqual(_run_lisp(form, dialect="pg"), "Seq Scan on t")

    def test_pg_non_tableoid_syscol_still_rejected(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE t (id INT);")
  (let ((code (handler-case
                  (progn
                    (asql.exec::explain-prepare
                     db (first (asql.exec::parse-sql-text "SELECT bogus_col FROM t")) nil)
                    "OK")
                (asql.exec::sql-runtime-error (e)
                  (asql.exec::asql-error-code e)))))
    (format t "RESULT:~A~%" code)))
'''
        self.assertEqual(_run_lisp(form, dialect="pg"), "42703")

    def test_sqlite_dialect_rejects_tableoid(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :sqlite)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE t (id INT);")
  (flet ((prep-status (sql)
           (handler-case
               (let ((stmt (first (asql.exec::parse-sql-text sql))))
                 (asql.exec::explain-prepare db stmt nil)
                 "OK")
             (asql.exec::sql-runtime-error (e)
               (asql.exec::asql-error-code e)))))
    (format t "RESULT:~A|~A~%"
            (prep-status "SELECT tableoid FROM t")
            (prep-status "SELECT t.tableoid FROM t"))))
'''
        self.assertEqual(_run_lisp(form, dialect="sqlite"), "42703|42703")


if __name__ == "__main__":
    unittest.main()
