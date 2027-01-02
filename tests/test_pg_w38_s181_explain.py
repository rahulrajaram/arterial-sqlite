#!/usr/bin/env python3
"""Unit tests for Wave 38 (S181): PostgreSQL EXPLAIN audit and fixes.

Covers:
- PG whole-row alias reference in explain-prepare (aggregates:848) vs SQLite 42703
- PG TEXT EXPLAIN indentation (0, 2, 8, 14 spaces matching PG 17)
- PG VERBOSE Output: lines for JOIN/WITH/SETOP/VALUES/subquery plans
- FORMAT JSON/YAML/XML structure and Index Cond emission
- EXPLAIN option validation (22023 and 42601)
- EXPLAIN ANALYZE / TIMING OFF / SUMMARY OFF
- SQLite EXPLAIN / EXPLAIN QUERY PLAN parity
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
class TestPgW38S181Explain(unittest.TestCase):
    def test_whole_row_alias_pg_ok_sqlite_err(self) -> None:
        form = r'''
(let ((db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE pagg_test (x INT, y INT);")
  (let* ((inner (first (asql.exec::parse-sql-text
                        "SELECT array_dims(array_agg(s)) FROM (SELECT * FROM pagg_test) s")))
         (pg-res (let ((asql.util:*sql-dialect* :postgres))
                   (asql.exec::exec-explain-pg db inner nil '(("COSTS" "OFF")))))
         (sq-code (let ((asql.util:*sql-dialect* :sqlite))
                    (handler-case
                        (progn (asql.exec::explain-prepare db inner nil) "OK")
                      (asql.exec::sql-runtime-error (e)
                        (asql.exec::asql-error-code e))))))
    (format t "RESULT:~A|~A~%"
            (caar (asql.exec::exec-result-rows pg-res))
            sq-code)))
'''
        out = _run_lisp(form)
        top_row, sq_code = out.split("|", 1)
        self.assertEqual(top_row, "Subquery Scan on s")
        self.assertEqual(sq_code, "42703")

    def test_text_nesting_indentation_matches_pg(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE a (id INT);")
  (asql.exec:execute-sql db "CREATE TABLE b (id INT);")
  (let* ((inner (first (asql.exec::parse-sql-text
                        "SELECT * FROM (SELECT id FROM a) x JOIN b ON x.id = b.id")))
         (res (asql.exec::exec-explain-pg db inner nil '(("VERBOSE" "ON") ("COSTS" "OFF"))))
         (rows (mapcar #'car (asql.exec::exec-result-rows res))))
    (format t "RESULT:~{~A~^\\n~}~%" rows)))
'''
        lines = _run_lisp(form).split("\\n")
        self.assertEqual(lines[0], "Nested Loop")
        self.assertTrue(lines[1].startswith("  Output: "), lines)
        self.assertTrue(lines[2].startswith("  ->  Subquery Scan on x"), lines)
        # Depth 2 arrow must align directly under depth 1 node's property column (8 spaces)
        self.assertTrue(lines[3].startswith("        ->  Seq Scan on a"), lines)

    def test_verbose_output_on_join_and_union(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE j1 (id INT, v TEXT);")
  (asql.exec:execute-sql db "CREATE TABLE j2 (id INT, w TEXT);")
  (let* ((q-join (first (asql.exec::parse-sql-text
                         "SELECT j1.id, j2.w FROM j1 JOIN j2 ON j1.id = j2.id")))
         (q-union (first (asql.exec::parse-sql-text
                          "SELECT id AS c1 FROM j1 UNION ALL SELECT id FROM j2")))
         (r-join (asql.exec::exec-explain-pg db q-join nil '(("VERBOSE" "ON") ("COSTS" "OFF"))))
         (r-union (asql.exec::exec-explain-pg db q-union nil '(("VERBOSE" "ON") ("COSTS" "OFF")))))
    (format t "RESULT:~A||~A~%"
            (second (mapcar #'car (asql.exec::exec-result-rows r-join)))
            (second (mapcar #'car (asql.exec::exec-result-rows r-union))))))
'''
        out = _run_lisp(form)
        join_out, union_out = out.split("||", 1)
        self.assertEqual(join_out, "  Output: id, w")
        self.assertEqual(union_out, "  Output: c1")

    def test_json_yaml_xml_formats_and_index_cond(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE t (id INT PRIMARY KEY, name TEXT);")
  (asql.exec:execute-sql db "CREATE INDEX idx_t_name ON t (name);")
  (let* ((inner (first (asql.exec::parse-sql-text
                        "SELECT id FROM t WHERE name = 'alice'")))
         (r-json (asql.exec::exec-explain-pg db inner nil '(("FORMAT" "JSON") ("COSTS" "OFF"))))
         (r-yaml (asql.exec::exec-explain-pg db inner nil '(("FORMAT" "YAML") ("COSTS" "OFF"))))
         (r-xml  (asql.exec::exec-explain-pg db inner nil '(("FORMAT" "XML") ("COSTS" "OFF")))))
    (format t "RESULT:JSON=~A;;YAML=~{~A~^\\n~};;XML=~{~A~^\\n~}~%"
            (caar (asql.exec::exec-result-rows r-json))
            (mapcar #'car (asql.exec::exec-result-rows r-yaml))
            (mapcar #'car (asql.exec::exec-result-rows r-xml)))))
'''
        raw = _run_lisp(form)
        parts = dict(p.split("=", 1) for p in raw.split(";;"))

        parsed_json = json.loads(parts["JSON"])
        self.assertIsInstance(parsed_json, list)
        self.assertEqual(len(parsed_json), 1)
        plan = parsed_json[0]["Plan"]
        self.assertEqual(plan["Node Type"], "Index Scan")
        self.assertEqual(plan["Index Name"], "idx_t_name")
        self.assertEqual(plan["Index Cond"], "(name = ?)")
        self.assertNotIn("Total Cost", plan)

        yaml_text = parts["YAML"].replace("\\n", "\n")
        self.assertIn("- Plan:", yaml_text)
        self.assertIn("Index Cond:", yaml_text)

        xml_text = parts["XML"].replace("\\n", "\n")
        root = ET.fromstring(xml_text)
        ns = {"e": "http://www.postgresql.org/2009/explain"}
        self.assertEqual(root.findtext(".//e:Node-Type", namespaces=ns), "Index Scan")
        self.assertEqual(root.findtext(".//e:Index-Name", namespaces=ns), "idx_t_name")
        self.assertEqual(root.findtext(".//e:Index-Cond", namespaces=ns), "(name = ?)")

    def test_option_validation_errors(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres))
  (flet ((err-code (opts)
           (handler-case
               (progn (asql.exec::parse-pg-explain-options opts) "OK")
             (asql.exec::sql-runtime-error (e)
               (asql.exec::asql-error-code e)))))
    (format t "RESULT:~A|~A|~A|~A|~A|~A~%"
            (err-code '(("TIMING" "ON")))
            (err-code '(("WAL" "ON")))
            (err-code '(("FORMAT" "CSV")))
            (err-code '(("COSTS" "MAYBE")))
            (err-code '(("BOGUS" "ON")))
            (err-code '(("COSTS" "ON") ("COSTS" "OFF"))))))
'''
        self.assertEqual(_run_lisp(form), "22023|22023|22023|22023|42601|42601")

    def test_analyze_timing_and_summary_flags(self) -> None:
        form = r'''
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE a (id INT);")
  (asql.exec:execute-sql db "INSERT INTO a VALUES (1), (2), (3);")
  (let* ((inner (first (asql.exec::parse-sql-text "SELECT id FROM a")))
         (r-full (asql.exec::exec-explain-pg db inner nil '(("ANALYZE" "ON") ("COSTS" "OFF"))))
         (r-notime (asql.exec::exec-explain-pg db inner nil '(("ANALYZE" "ON") ("TIMING" "OFF") ("SUMMARY" "OFF") ("COSTS" "OFF")))))
    (format t "RESULT:FULL=~{~A~^\\n~};;NOTIME=~{~A~^\\n~}~%"
            (mapcar #'car (asql.exec::exec-result-rows r-full))
            (mapcar #'car (asql.exec::exec-result-rows r-notime)))))
'''
        raw = _run_lisp(form)
        parts = dict(p.split("=", 1) for p in raw.split(";;"))
        full_lines = parts["FULL"].split("\\n")
        notime_lines = parts["NOTIME"].split("\\n")

        self.assertIn("actual time=", full_lines[0])
        self.assertIn("rows=3 loops=1", full_lines[0])
        self.assertTrue(any(l.startswith("Planning Time:") for l in full_lines))
        self.assertTrue(any(l.startswith("Execution Time:") for l in full_lines))

        self.assertNotIn("actual time=", notime_lines[0])
        self.assertIn("(actual rows=3 loops=1)", notime_lines[0])
        self.assertEqual(len(notime_lines), 1)

    def test_sqlite_dialect_parity(self) -> None:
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
