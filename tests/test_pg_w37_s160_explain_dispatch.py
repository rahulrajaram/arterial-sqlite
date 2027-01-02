#!/usr/bin/env python3
"""Unit tests for Wave 37 (S160): EXPLAIN options dispatch in src/exec/explain.lisp.

Verifies the fboundp-guarded dispatch in exec-explain (standalone before S159
merges and when asql.sql::stmt-explain-options is bound), EXPLAIN () empty
options handling (:empty and nil), EXPLAIN (COSTS OFF) across SELECT/WITH/
INSERT/UPDATE/DELETE, and SQLite EXPLAIN parity.
"""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""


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
class TestPgW37S160ExplainDispatch(unittest.TestCase):
    def test_empty_options_keyword_parsed_as_defaults(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres))
  (let ((opts (asql.exec::parse-pg-explain-options :empty)))
    (format t "RESULT:~A|~A|~A|~A~%"
            (asql.exec::pg-explain-options-costs opts)
            (asql.exec::pg-explain-options-analyze opts)
            (asql.exec::pg-explain-options-verbose opts)
            (asql.exec::pg-explain-options-format opts))))
'''
        self.assertEqual(_run_lisp(form), "T|NIL|NIL|TEXT")

    def test_dispatch_standalone_without_s159_accessor(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (let ((r1 (asql.exec:execute-sql db "EXPLAIN SELECT 1"))
        (r2 (asql.exec:execute-sql db "EXPLAIN QUERY PLAN SELECT 1")))
    (format t "RESULT:~A|~{~A~^,~}|~{~A~^,~}~%"
            (fboundp 'asql.sql::stmt-explain-options)
            (asql.exec::exec-result-columns r1)
            (asql.exec::exec-result-columns r2))))
'''
        out = _run_lisp(form)
        # NIL when run standalone before S159, T when merged with S159.
        self.assertIn(out.split("|", 1)[0], ("NIL", "T"))
        self.assertEqual(
            out.split("|", 1)[1],
            "addr,opcode,p1,p2,p3,p4,p5,comment|id,parent,notused,detail",
        )

    def test_dispatch_to_exec_explain_pg_when_accessor_bound(self) -> None:
        form = r'''
(let ((db (asql.exec:open-db ":memory:"))
      (sym 'asql.sql::stmt-explain-options)
      (had-fn (fboundp 'asql.sql::stmt-explain-options))
      (old-fn (when (fboundp 'asql.sql::stmt-explain-options)
                (symbol-function 'asql.sql::stmt-explain-options)))
      (current-opts nil))
  (asql.exec:execute-sql db "CREATE TABLE t (id INT PRIMARY KEY, name TEXT);")
  (asql.exec:execute-sql db "CREATE INDEX idx_t_name ON t (name);")
  (let ((inner (first (asql.exec::parse-sql-text "SELECT id FROM t WHERE name = 'alice'"))))
    (unwind-protect
        (progn
          (setf (fdefinition sym) (lambda (s) (declare (ignore s)) current-opts))
          (let* ((stmt (asql.sql::make-stmt-explain :inner inner :query-plan nil))
                 (r-pg-off (let ((asql.util:*sql-dialect* :postgres))
                             (setq current-opts '(("COSTS" "OFF")))
                             (asql.exec::exec-explain db stmt nil)))
                 (r-pg-empty (let ((asql.util:*sql-dialect* :postgres))
                               (setq current-opts :empty)
                               (asql.exec::exec-explain db stmt nil)))
                 (r-pg-nil (let ((asql.util:*sql-dialect* :postgres))
                             (setq current-opts nil)
                             (asql.exec::exec-explain db stmt nil)))
                 (r-sqlite (let ((asql.util:*sql-dialect* :sqlite))
                             (setq current-opts '(("COSTS" "OFF")))
                             (asql.exec::exec-explain db stmt nil))))
            (format t "RESULT:OFF_COLS=~{~A~^,~};OFF_ROW=~A;EMPTY_COLS=~{~A~^,~};EMPTY_ROW=~A;NIL_COLS=~{~A~^,~};SQLITE_COLS=~{~A~^,~}~%"
                    (asql.exec::exec-result-columns r-pg-off)
                    (caar (asql.exec::exec-result-rows r-pg-off))
                    (asql.exec::exec-result-columns r-pg-empty)
                    (caar (asql.exec::exec-result-rows r-pg-empty))
                    (asql.exec::exec-result-columns r-pg-nil)
                    (asql.exec::exec-result-columns r-sqlite))))
      (if had-fn
          (setf (fdefinition sym) old-fn)
          (fmakunbound sym)))))
'''
        raw = _run_lisp(form)
        data = dict(item.split("=", 1) for item in raw.split(";"))
        self.assertEqual(data["OFF_COLS"], "QUERY PLAN")
        self.assertIn("Index Scan using idx_t_name on t", data["OFF_ROW"])
        self.assertNotIn("cost=", data["OFF_ROW"])
        self.assertEqual(data["EMPTY_COLS"], "QUERY PLAN")
        self.assertIn("(cost=", data["EMPTY_ROW"])
        self.assertEqual(data["NIL_COLS"], "addr,opcode,p1,p2,p3,p4,p5,comment")
        self.assertEqual(data["SQLITE_COLS"], "addr,opcode,p1,p2,p3,p4,p5,comment")

    def test_explain_pg_costs_off_and_empty_across_dml_and_queries(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE t (id INT PRIMARY KEY, name TEXT);")
  (asql.exec:execute-sql db "CREATE INDEX idx_t_name ON t (name);")
  (asql.exec:execute-sql db "INSERT INTO t VALUES (1, 'alice'), (2, 'bob');")
  (let ((cases '(("SELECT" . "SELECT id, name FROM t WHERE name = 'alice'")
                 ("WITH" . "WITH cte AS (SELECT id FROM t) SELECT id FROM cte")
                 ("INSERT_VAL" . "INSERT INTO t VALUES (3, 'charlie')")
                 ("INSERT_SEL" . "INSERT INTO t SELECT id + 10, name FROM t")
                 ("UPDATE" . "UPDATE t SET name = 'x' WHERE id = 1")
                 ("DELETE" . "DELETE FROM t WHERE id = 2"))))
    (format t "RESULT:")
    (let ((first-p t))
      (dolist (c cases)
        (let* ((inner (first (asql.exec::parse-sql-text (cdr c))))
               (r-off (asql.exec::exec-explain-pg db inner nil '(("COSTS" "OFF"))))
               (r-empty (asql.exec::exec-explain-pg db inner nil :empty)))
          (unless first-p (format t ";"))
          (setq first-p nil)
          (format t "~A=~A|~A|~A"
                  (car c)
                  (first (asql.exec::exec-result-columns r-off))
                  (caar (asql.exec::exec-result-rows r-off))
                  (caar (asql.exec::exec-result-rows r-empty))))))
    (terpri)))
'''
        raw = _run_lisp(form)
        data = {}
        for item in raw.split(";"):
            k, v = item.split("=", 1)
            data[k] = v.split("|")

        expected_prefixes = {
            "SELECT": "Index Scan using idx_t_name on t",
            "WITH": "Seq Scan on cte",
            "INSERT_VAL": "Insert on t",
            "INSERT_SEL": "Insert on t",
            "UPDATE": "Update on t",
            "DELETE": "Delete on t",
        }
        for key, prefix in expected_prefixes.items():
            col, off_line, empty_line = data[key]
            self.assertEqual(col, "QUERY PLAN")
            self.assertIn(prefix, off_line)
            self.assertNotIn("cost=", off_line)
            self.assertIn(prefix, empty_line)
            self.assertIn("(cost=", empty_line)


if __name__ == "__main__":
    unittest.main()
