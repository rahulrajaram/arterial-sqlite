#!/usr/bin/env python3
"""Unit tests for Wave 36 (S147): PostgreSQL EXPLAIN options and formatters.

Tests the executor/formatter helpers in src/exec/explain.lisp via arterial eval
without modifying src/sql/parser.lisp or src/sql/ast.lisp.  Also verifies that
SQLite EXPLAIN / EXPLAIN QUERY PLAN parity is untouched.
"""

from __future__ import annotations

import json
import os
import pathlib
import shutil
import subprocess
import unittest
import xml.etree.ElementTree as ET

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
    lines = proc.stdout.splitlines()
    # Skip leading load.lisp "T" line and trailing "NIL" / marker if any.
    for line in lines:
        if line.startswith("RESULT:"):
            return line[len("RESULT:") :]
    raise AssertionError(
        f"no RESULT: line in output\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
    )


def _escape_lisp_str(s: str) -> str:
    return s.replace("\\", "\\\\").replace('"', '\\"')


@unittest.skipUnless(
    bool(ARTERIAL_BIN and (shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))),
    "arterial binary unavailable",
)
class TestPgW36S147Explain(unittest.TestCase):
    def test_option_parsing_and_validation(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres))
  (labels ((err-code (opts)
             (handler-case
                 (progn (asql.exec::parse-pg-explain-options opts) "OK")
               (asql.util:sql-runtime-error (e)
                 (asql.util:asql-error-code e)))))
    (let* ((d (asql.exec::parse-pg-explain-options nil))
           (o1 (asql.exec::parse-pg-explain-options '(("COSTS" "OFF") "VERBOSE" ("FORMAT" "JSON"))))
           (o2 (asql.exec::parse-pg-explain-options '("analyze" "buffers" "wal" "settings"))))
      (format t "RESULT:~A|~A|~A|~A|~A|~A|~A|~A|~A|~A|~A|~A|~A|~A|~A|~A~%"
              (asql.exec::pg-explain-options-costs d)
              (asql.exec::pg-explain-options-verbose d)
              (asql.exec::pg-explain-options-format d)
              (asql.exec::pg-explain-options-costs o1)
              (asql.exec::pg-explain-options-verbose o1)
              (asql.exec::pg-explain-options-format o1)
              (asql.exec::pg-explain-options-analyze o2)
              (asql.exec::pg-explain-options-buffers o2)
              (asql.exec::pg-explain-options-wal o2)
              (asql.exec::pg-explain-options-settings o2)
              (asql.exec::pg-explain-options-timing o2)
              (asql.exec::pg-explain-options-summary o2)
              (err-code '("wal"))
              (err-code '(("timing" "on")))
              (err-code '("costs" ("costs" "off")))
              (err-code '(("format" "csv")))))))
'''
        parts = _run_lisp(form).split("|")
        self.assertEqual(
            parts,
            [
                "T",
                "NIL",
                "TEXT",
                "NIL",
                "T",
                "JSON",
                "T",
                "T",
                "T",
                "T",
                "T",
                "T",
                "22023",
                "22023",
                "42601",
                "22023",
            ],
        )

    def test_invalid_bool_and_unknown_option(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres))
  (labels ((err-code (opts)
             (handler-case
                 (progn (asql.exec::parse-pg-explain-options opts) "OK")
               (asql.util:sql-runtime-error (e)
                 (asql.util:asql-error-code e)))))
    (format t "RESULT:~A|~A~%"
            (err-code '(("costs" "maybe")))
            (err-code '("nosuchopt")))))
'''
        self.assertEqual(_run_lisp(form), "22023|42601")

    def test_formats_and_analyze_on_indexed_table(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE t (id INT PRIMARY KEY, name TEXT);")
  (asql.exec:execute-sql db "CREATE INDEX idx_t_name ON t (name);")
  (asql.exec:execute-sql db "INSERT INTO t VALUES (1, 'alice'), (2, 'bob'), (3, 'alice');")
  (let* ((inner (first (asql.exec::parse-sql-text "SELECT id, name FROM t WHERE name = 'alice'")))
         (r-off (asql.exec::exec-explain-pg db inner nil '(("costs" "off"))))
         (r-on (asql.exec::exec-explain-pg db inner nil '(("costs" "on") "verbose")))
         (r-json (asql.exec::exec-explain-pg db inner nil '(("format" "json") "analyze" "buffers" "wal" ("timing" "off"))))
         (r-yaml (asql.exec::exec-explain-pg db inner nil '(("format" "yaml") ("costs" "off") "verbose")))
         (r-xml (asql.exec::exec-explain-pg db inner nil '(("format" "xml") ("costs" "off") "analyze" "summary")))
         (r-seq (asql.exec::exec-explain-pg db (first (asql.exec::parse-sql-text "SELECT id FROM t")) nil '(("costs" "off"))))
         (r-res (asql.exec::exec-explain-pg db (first (asql.exec::parse-sql-text "SELECT 1")) nil '(("costs" "off"))))
         (r-nosummary (asql.exec::exec-explain-pg db inner nil '("analyze" ("summary" "off")))))
    (format t "RESULT:COLS=~{~A~^,~};OFF=~{~A~^\\n~};ON=~{~A~^\\n~};SEQ=~{~A~^\\n~};RES=~{~A~^\\n~};NOSUM=~{~A~^\\n~};JSON=~A;YAML=~{~A~^\\n~};XML=~{~A~^\\n~}~%"
            (asql.exec::exec-result-columns r-off)
            (mapcar #'first (asql.exec::exec-result-rows r-off))
            (mapcar #'first (asql.exec::exec-result-rows r-on))
            (mapcar #'first (asql.exec::exec-result-rows r-seq))
            (mapcar #'first (asql.exec::exec-result-rows r-res))
            (mapcar #'first (asql.exec::exec-result-rows r-nosummary))
            (caar (asql.exec::exec-result-rows r-json))
            (mapcar #'first (asql.exec::exec-result-rows r-yaml))
            (mapcar #'first (asql.exec::exec-result-rows r-xml)))))
'''
        raw = _run_lisp(form)
        data = {}
        for item in raw.split(";"):
            k, v = item.split("=", 1)
            data[k] = v.replace("\\n", "\n")

        self.assertEqual(data["COLS"], "QUERY PLAN")
        self.assertIn("Index Scan using idx_t_name on t", data["OFF"])
        self.assertNotIn("cost=", data["OFF"])
        self.assertIn("(cost=", data["ON"])
        self.assertIn("Output: id, name", data["ON"])
        self.assertEqual(data["SEQ"], "Seq Scan on t")
        self.assertEqual(data["RES"], "Result")
        self.assertIn("actual time=", data["NOSUM"])
        self.assertIn("rows=2", data["NOSUM"])
        self.assertNotIn("Planning Time:", data["NOSUM"])
        self.assertNotIn("Execution Time:", data["NOSUM"])

        parsed_json = json.loads(data["JSON"])
        self.assertIsInstance(parsed_json, list)
        self.assertEqual(len(parsed_json), 1)
        plan = parsed_json[0]["Plan"]
        self.assertEqual(plan["Node Type"], "Index Scan")
        self.assertEqual(plan["Index Name"], "idx_t_name")
        self.assertEqual(plan["Actual Rows"], 2)
        self.assertNotIn("Actual Startup Time", plan)
        self.assertEqual(plan["Shared Hit Blocks"], 0)
        self.assertEqual(plan["WAL Records"], 0)
        self.assertIn("Planning Time", parsed_json[0])
        self.assertIn("Execution Time", parsed_json[0])

        self.assertTrue(data["YAML"].startswith("- Plan:"))
        self.assertIn("Node Type: Index Scan", data["YAML"])
        self.assertIn("Output:", data["YAML"])

        root = ET.fromstring(data["XML"])
        self.assertTrue(root.tag.endswith("explain"))

    def test_prepare_errors_propagated(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE t (id INT);")
  (labels ((run-err (sql)
             (handler-case
                 (let ((inner (first (asql.exec::parse-sql-text sql))))
                   (asql.exec::exec-explain-pg db inner nil '(("costs" "off")))
                   "OK")
               (asql.util:sql-runtime-error (e)
                 (asql.util:asql-error-code e)))))
    (format t "RESULT:~A|~A~%"
            (run-err "SELECT * FROM no_such_table")
            (run-err "SELECT no_such_col FROM t"))))
'''
        self.assertEqual(_run_lisp(form), "42P01|42703")

    def test_sqlite_explain_parity_preserved(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :sqlite)
      (db (asql.exec:open-db ":memory:")))
  (let ((r1 (asql.exec:execute-sql db "EXPLAIN SELECT 1"))
        (r2 (asql.exec:execute-sql db "EXPLAIN QUERY PLAN SELECT 1")))
    (format t "RESULT:~{~A~^,~}|~{~A~^,~}~%"
            (asql.exec::exec-result-columns r1)
            (asql.exec::exec-result-columns r2))))
'''
        self.assertEqual(
            _run_lisp(form, dialect="sqlite"),
            "addr,opcode,p1,p2,p3,p4,p5,comment|id,parent,notused,detail",
        )


if __name__ == "__main__":
    unittest.main()
