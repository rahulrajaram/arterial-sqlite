#!/usr/bin/env python3
"""Wave 43 (S211): Execution support for recursive CTE SEARCH and CYCLE clauses
in src/exec/select.lisp using S171's cte-def-search-clause and
cte-def-cycle-clause slots."""
from __future__ import annotations

import json
import os
import pathlib
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL") or "arterial"

LISP_HARNESS = r"""
(in-package #:asql.exec)
(setf *sql-dialect* :postgres)

(defun test-json-escape (s)
  (with-output-to-string (out)
    (write-char #\" out)
    (dotimes (i (length s))
      (let ((ch (char s i)))
        (cond ((char= ch #\\) (write-string "\\\\" out))
              ((char= ch #\") (write-string "\\\"" out))
              ((char= ch #\Newline) (write-string "\\n" out))
              ((char= ch #\Return) (write-string "\\r" out))
              ((char= ch #\Tab) (write-string "\\t" out))
              (t (write-char ch out)))))
    (write-char #\" out)))

(defun test-val-json (v)
  (cond ((sql-null-p v) "null")
        ((integerp v) (format nil "~D" v))
        ((floatp v) (format nil "~A" v))
        (t (test-json-escape (sql-to-text v)))))

(defun test-emit-res (name cols rows err-code err-msg)
  (format t "~A~%"
          (with-output-to-string (out)
            (write-string "{\"name\":" out)
            (write-string (test-json-escape name) out)
            (if err-code
                (progn
                  (write-string ",\"error_code\":" out)
                  (write-string (test-json-escape err-code) out)
                  (write-string ",\"error_msg\":" out)
                  (write-string (test-json-escape (or err-msg "")) out))
                (progn
                  (write-string ",\"cols\":[" out)
                  (let ((first t))
                    (dotimes (i (length cols))
                      (unless first (write-char #\, out))
                      (setq first nil)
                      (write-string (test-json-escape (aref cols i)) out)))
                  (write-string "],\"rows\":[" out)
                  (let ((first-r t))
                    (dolist (r rows)
                      (unless first-r (write-char #\, out))
                      (setq first-r nil)
                      (write-char #\[ out)
                      (let ((first-c t))
                        (dotimes (j (length r))
                          (unless first-c (write-char #\, out))
                          (setq first-c nil)
                          (write-string (test-val-json (aref r j)) out)))
                      (write-char #\] out)))
                  (write-char #\] out)))
            (write-char #\} out))))

(defun test-run-cte (name db sql &key search-clause cycle-clause)
  (handler-case
      (let ((stmt (asql.sql:parse-sql sql)))
        (when (and (stmt-with-p stmt) (or search-clause cycle-clause))
          (let ((c (car (stmt-with-ctes stmt))))
            (when search-clause (setf (cte-def-search-clause c) search-clause))
            (when cycle-clause (setf (cte-def-cycle-clause c) cycle-clause))))
        (multiple-value-bind (cols rows) (exec-select stmt db nil nil)
          (test-emit-res name cols rows nil nil)))
    (sql-runtime-error (e)
      (test-emit-res name nil nil (or (asql-error-code e) "ERR") (asql-error-message e)))
    (error (e)
      (test-emit-res name nil nil "CL_ERR" (format nil "~A" e)))))

(defun test-exec-ddl (db sql)
  (execute-sql db sql))

(let ((db (open-db)))
  (test-exec-ddl db "CREATE TABLE graph0(f int, t int, label text)")
  (test-exec-ddl db "INSERT INTO graph0 VALUES (1,2,'a'),(2,3,'b'),(1,3,'c'),(3,4,'d')")
  (test-exec-ddl db "CREATE TABLE graph(f int, t int, label text)")
  (test-exec-ddl db "INSERT INTO graph VALUES (1,2,'a'),(2,3,'b'),(3,1,'c')")
  (test-exec-ddl db "CREATE TABLE g10(f int, t int)")
  (test-exec-ddl db "INSERT INTO g10 VALUES (1,2),(1,10),(2,3),(3,4),(4,5),(5,6),(6,7),(7,8),(8,9),(9,11),(10,12)")

  ;; 1. SEARCH DEPTH FIRST UNION ALL
  (test-run-cte "depth_all" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph0 g UNION ALL SELECT g.* FROM graph0 g, sg WHERE g.f=sg.t) SELECT * FROM sg ORDER BY seq"
    :search-clause '(:mode :depth :cols ("f" "t") :seq-col "seq"))

  ;; 2. SEARCH DEPTH FIRST UNION DISTINCT
  (test-run-cte "depth_dist" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph0 g UNION DISTINCT SELECT g.* FROM graph0 g, sg WHERE g.f=sg.t) SELECT * FROM sg ORDER BY seq"
    :search-clause '(:mode :depth :cols ("f" "t") :seq-col "seq"))

  ;; 3. SEARCH BREADTH FIRST UNION ALL
  (test-run-cte "breadth_all" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph0 g UNION ALL SELECT g.* FROM graph0 g, sg WHERE g.f=sg.t) SELECT * FROM sg ORDER BY seq"
    :search-clause '(:mode :breadth :cols ("f" "t") :seq-col "seq"))

  ;; 4. SEARCH BREADTH FIRST multi-digit numeric ordering
  (test-run-cte "breadth_multidigit" db
    "WITH RECURSIVE sg(f,t) AS (SELECT * FROM g10 g WHERE f=1 UNION ALL SELECT g.* FROM g10 g, sg WHERE g.f=sg.t) SELECT f, t, seq FROM sg ORDER BY seq"
    :search-clause '(:mode :breadth :cols ("f" "t") :seq-col "seq"))

  ;; 5. CYCLE UNION ALL (default 't'/'f')
  (test-run-cte "cycle_all" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :cycle-clause '(:cols ("f" "t") :mark-col "is_cycle" :true-val nil :false-val nil :path-col "path"))

  ;; 6. CYCLE UNION DISTINCT with custom 'Y'/'N'
  (let ((y-expr (asql.sql:make-lit-expr :value "Y"))
        (n-expr (asql.sql:make-lit-expr :value "N")))
    (test-run-cte "cycle_dist" db
      "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION DISTINCT SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg"
      :cycle-clause (list :cols '("f" "t") :mark-col "is_cycle" :true-val y-expr :false-val n-expr :path-col "path")))

  ;; 7. Combined SEARCH DEPTH FIRST + CYCLE
  (test-run-cte "both_depth" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg ORDER BY seq LIMIT 6"
    :search-clause '(:mode :depth :cols ("f" "t") :seq-col "seq")
    :cycle-clause '(:cols ("f" "t") :mark-col "is_cycle" :true-val nil :false-val nil :path-col "path"))

  ;; 8. Combined SEARCH BREADTH FIRST + CYCLE
  (test-run-cte "both_breadth" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg ORDER BY seq LIMIT 6"
    :search-clause '(:mode :breadth :cols ("f" "t") :seq-col "seq")
    :cycle-clause '(:cols ("f" "t") :mark-col "is_cycle" :true-val nil :false-val nil :path-col "path"))

  ;; 9. MOD10 cycle with WHERE NOT is_cycle in recursive arm
  (test-run-cte "mod10_cycle" db
    "WITH RECURSIVE test AS (SELECT 0 AS x UNION ALL SELECT (x + 1) % 10 FROM test WHERE NOT is_cycle) SELECT * FROM test"
    :cycle-clause '(:cols ("x") :mark-col "is_cycle" :true-val nil :false-val nil :path-col "path"))

  ;; 10. Single-column self-loop cycle
  (test-run-cte "single_col_cycle" db
    "WITH RECURSIVE a AS (SELECT 1 AS b UNION ALL SELECT * FROM a) SELECT * FROM a"
    :cycle-clause '(:cols ("b") :mark-col "c" :true-val nil :false-val nil :path-col "p"))

  ;; 11. Infinite recursive SEARCH with outer LIMIT 5
  (test-run-cte "inf_depth_limit5" db
    "WITH RECURSIVE test AS (SELECT 1 AS x UNION ALL SELECT x + 1 FROM test) SELECT * FROM test LIMIT 5"
    :search-clause '(:mode :depth :cols ("x") :seq-col "y"))

  ;; 12. Validation errors
  (test-run-cte "err_search_bad_col" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph0 g UNION ALL SELECT g.* FROM graph0 g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :search-clause '(:mode :depth :cols ("foo" "tar") :seq-col "seq"))

  (test-run-cte "err_search_dup_col" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph0 g UNION ALL SELECT g.* FROM graph0 g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :search-clause '(:mode :depth :cols ("f" "t" "f") :seq-col "seq"))

  (test-run-cte "err_search_seq_exists" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph0 g UNION ALL SELECT g.* FROM graph0 g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :search-clause '(:mode :depth :cols ("f" "t") :seq-col "label"))

  (test-run-cte "err_cycle_bad_col" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :cycle-clause '(:cols ("foo" "tar") :mark-col "is_cycle" :true-val nil :false-val nil :path-col "path"))

  (test-run-cte "err_cycle_dup_col" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :cycle-clause '(:cols ("f" "t" "f") :mark-col "is_cycle" :true-val nil :false-val nil :path-col "path"))

  (test-run-cte "err_cycle_mark_exists" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :cycle-clause '(:cols ("f" "t") :mark-col "label" :true-val nil :false-val nil :path-col "path"))

  (test-run-cte "err_cycle_path_exists" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :cycle-clause '(:cols ("f" "t") :mark-col "is_cycle" :true-val nil :false-val nil :path-col "label"))

  (test-run-cte "err_cycle_mark_eq_path" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :cycle-clause '(:cols ("f" "t") :mark-col "foo" :true-val nil :false-val nil :path-col "foo"))

  (test-run-cte "err_seq_eq_mark" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :search-clause '(:mode :depth :cols ("f" "t") :seq-col "foo")
    :cycle-clause '(:cols ("f" "t") :mark-col "foo" :true-val nil :false-val nil :path-col "path"))

  (test-run-cte "err_seq_eq_path" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg"
    :search-clause '(:mode :depth :cols ("f" "t") :seq-col "foo")
    :cycle-clause '(:cols ("f" "t") :mark-col "is_cycle" :true-val nil :false-val nil :path-col "foo"))

  (let ((t-expr (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "t") :type "boolean"))
        (i-expr (asql.sql:make-lit-expr :value 55)))
    (test-run-cte "err_cycle_type_mismatch" db
      "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph g UNION ALL SELECT g.* FROM graph g, sg WHERE g.f=sg.t) SELECT * FROM sg"
      :cycle-clause (list :cols '("f" "t") :mark-col "is_cycle" :true-val t-expr :false-val i-expr :path-col "path")))

  ;; 13. Nested UNION ALL on RHS of recursive CTE with SEARCH (with.sql:522 -> PG 42601)
  (test-run-cte "err_search_rhs_setop" db
    "WITH RECURSIVE sg(f,t,label) AS (SELECT * FROM graph0 g UNION ALL (SELECT * FROM graph0 g UNION ALL SELECT g.* FROM graph0 g, sg WHERE g.f=sg.t)) SELECT * FROM sg"
    :search-clause '(:mode :depth :cols ("f" "t") :seq-col "seq"))

  (close-db db))
"""

SQLITE_HARNESS = r"""
(in-package #:asql.exec)
(setf *sql-dialect* :sqlite)
(let ((db (open-db)))
  (multiple-value-bind (cols rows)
      (exec-select (asql.sql:parse-sql
                    "WITH RECURSIVE cnt(x) AS (SELECT 1 UNION ALL SELECT x+1 FROM cnt WHERE x < 5) SELECT x FROM cnt")
                   db nil nil)
    (format t "{\"cols\":[~{~S~^,~}],\"rows\":[~{[~{~A~^,~}]~^,~}]}~%"
            (vec-to-list cols)
            (mapcar #'vec-to-list rows)))
  (close-db db))
"""


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN)),
    "arterial binary unavailable",
)
class TestPgW43S211Select(unittest.TestCase):
    results: dict[str, dict] = {}

    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = "/fast/tmp" if os.path.isdir("/fast/tmp") else tempfile.gettempdir()
        workdir = tempfile.mkdtemp(prefix="asql_w43_s211_", dir=base_tmp)
        try:
            script = os.path.join(workdir, "run_s211.lisp")
            with open(script, "w", encoding="utf-8") as f:
                f.write(f'(load "{REPO_ROOT}/load.lisp")\n')
                f.write(LISP_HARNESS)
            env = dict(os.environ)
            env["ASQL_DIALECT"] = "pg"
            env["ASQL_ROOT"] = str(REPO_ROOT) + "/"
            proc = subprocess.run(
                [ARTERIAL_BIN, "run", script],
                env=env,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=60,
            )
            if proc.returncode != 0:
                raise RuntimeError(
                    f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
                )
            for line in proc.stdout.splitlines():
                line = line.strip()
                if line.startswith("{") and line.endswith("}"):
                    rec = json.loads(line)
                    cls.results[rec["name"]] = rec
        finally:
            shutil.rmtree(workdir, ignore_errors=True)

    def _get(self, name: str) -> dict:
        self.assertIn(name, self.results, f"missing result for {name}")
        return self.results[name]

    def test_depth_first_union_all(self) -> None:
        r = self._get("depth_all")
        self.assertNotIn("error_code", r, r)
        self.assertEqual(r["cols"], ["f", "t", "label", "seq"])
        self.assertEqual(
            r["rows"],
            [
                [1, 2, "a", '{"(1,2)"}'],
                [2, 3, "b", '{"(1,2)","(2,3)"}'],
                [3, 4, "d", '{"(1,2)","(2,3)","(3,4)"}'],
                [1, 3, "c", '{"(1,3)"}'],
                [3, 4, "d", '{"(1,3)","(3,4)"}'],
                [2, 3, "b", '{"(2,3)"}'],
                [3, 4, "d", '{"(2,3)","(3,4)"}'],
                [3, 4, "d", '{"(3,4)"}'],
            ],
        )

    def test_depth_first_union_distinct(self) -> None:
        r = self._get("depth_dist")
        self.assertNotIn("error_code", r, r)
        self.assertEqual(r["cols"], ["f", "t", "label", "seq"])
        self.assertEqual(len(r["rows"]), 8)
        self.assertEqual(r["rows"][0], [1, 2, "a", '{"(1,2)"}'])
        self.assertEqual(r["rows"][2], [3, 4, "d", '{"(1,2)","(2,3)","(3,4)"}'])

    def test_breadth_first_union_all(self) -> None:
        r = self._get("breadth_all")
        self.assertNotIn("error_code", r, r)
        self.assertEqual(r["cols"], ["f", "t", "label", "seq"])
        self.assertEqual(
            r["rows"],
            [
                [1, 2, "a", "(0,1,2)"],
                [1, 3, "c", "(0,1,3)"],
                [2, 3, "b", "(0,2,3)"],
                [3, 4, "d", "(0,3,4)"],
                [2, 3, "b", "(1,2,3)"],
                [3, 4, "d", "(1,3,4)"],
                [3, 4, "d", "(1,3,4)"],
                [3, 4, "d", "(2,3,4)"],
            ],
        )

    def test_breadth_first_multidigit_numeric_order(self) -> None:
        r = self._get("breadth_multidigit")
        self.assertNotIn("error_code", r, r)
        seqs = [row[2] for row in r["rows"]]
        # Depth 0: (0,1,2) before (0,1,10) numerically (NOT string order!)
        self.assertEqual(seqs[0], "(0,1,2)")
        self.assertEqual(seqs[1], "(0,1,10)")
        # Depth 8: (9,11) is 8 hops from (1,2)
        self.assertEqual(seqs[-1], "(8,9,11)")

    def test_cycle_union_all(self) -> None:
        r = self._get("cycle_all")
        self.assertNotIn("error_code", r, r)
        self.assertEqual(r["cols"], ["f", "t", "label", "is_cycle", "path"])
        self.assertEqual(
            r["rows"],
            [
                [1, 2, "a", "f", '{"(1,2)"}'],
                [2, 3, "b", "f", '{"(2,3)"}'],
                [3, 1, "c", "f", '{"(3,1)"}'],
                [2, 3, "b", "f", '{"(1,2)","(2,3)"}'],
                [3, 1, "c", "f", '{"(2,3)","(3,1)"}'],
                [1, 2, "a", "f", '{"(3,1)","(1,2)"}'],
                [3, 1, "c", "f", '{"(1,2)","(2,3)","(3,1)"}'],
                [1, 2, "a", "f", '{"(2,3)","(3,1)","(1,2)"}'],
                [2, 3, "b", "f", '{"(3,1)","(1,2)","(2,3)"}'],
                [1, 2, "a", "t", '{"(1,2)","(2,3)","(3,1)","(1,2)"}'],
                [2, 3, "b", "t", '{"(2,3)","(3,1)","(1,2)","(2,3)"}'],
                [3, 1, "c", "t", '{"(3,1)","(1,2)","(2,3)","(3,1)"}'],
            ],
        )

    def test_cycle_union_distinct_custom_marks(self) -> None:
        r = self._get("cycle_dist")
        self.assertNotIn("error_code", r, r)
        self.assertEqual(r["cols"], ["f", "t", "label", "is_cycle", "path"])
        self.assertEqual(len(r["rows"]), 12)
        marks = {row[3] for row in r["rows"]}
        self.assertEqual(marks, {"Y", "N"})
        self.assertEqual(sum(1 for row in r["rows"] if row[3] == "Y"), 3)

    def test_both_depth_and_cycle(self) -> None:
        r = self._get("both_depth")
        self.assertNotIn("error_code", r, r)
        self.assertEqual(r["cols"], ["f", "t", "label", "seq", "is_cycle", "path"])
        self.assertEqual(
            r["rows"],
            [
                [1, 2, "a", '{"(1,2)"}', "f", '{"(1,2)"}'],
                [2, 3, "b", '{"(1,2)","(2,3)"}', "f", '{"(1,2)","(2,3)"}'],
                [3, 1, "c", '{"(1,2)","(2,3)","(3,1)"}', "f", '{"(1,2)","(2,3)","(3,1)"}'],
                [1, 2, "a", '{"(1,2)","(2,3)","(3,1)","(1,2)"}', "t", '{"(1,2)","(2,3)","(3,1)","(1,2)"}'],
                [2, 3, "b", '{"(2,3)"}', "f", '{"(2,3)"}'],
                [3, 1, "c", '{"(2,3)","(3,1)"}', "f", '{"(2,3)","(3,1)"}'],
            ],
        )

    def test_both_breadth_and_cycle(self) -> None:
        r = self._get("both_breadth")
        self.assertNotIn("error_code", r, r)
        self.assertEqual(r["cols"], ["f", "t", "label", "seq", "is_cycle", "path"])
        self.assertEqual(
            r["rows"],
            [
                [1, 2, "a", "(0,1,2)", "f", '{"(1,2)"}'],
                [2, 3, "b", "(0,2,3)", "f", '{"(2,3)"}'],
                [3, 1, "c", "(0,3,1)", "f", '{"(3,1)"}'],
                [1, 2, "a", "(1,1,2)", "f", '{"(3,1)","(1,2)"}'],
                [2, 3, "b", "(1,2,3)", "f", '{"(1,2)","(2,3)"}'],
                [3, 1, "c", "(1,3,1)", "f", '{"(2,3)","(3,1)"}'],
            ],
        )

    def test_mod10_cycle(self) -> None:
        r = self._get("mod10_cycle")
        self.assertNotIn("error_code", r, r)
        self.assertEqual(r["cols"], ["x", "is_cycle", "path"])
        self.assertEqual(len(r["rows"]), 11)
        self.assertEqual(r["rows"][0], [0, "f", "{(0)}"])
        self.assertEqual(r["rows"][9], [9, "f", "{(0),(1),(2),(3),(4),(5),(6),(7),(8),(9)}"])
        self.assertEqual(r["rows"][10], [0, "t", "{(0),(1),(2),(3),(4),(5),(6),(7),(8),(9),(0)}"])

    def test_single_col_self_loop_cycle(self) -> None:
        r = self._get("single_col_cycle")
        self.assertNotIn("error_code", r, r)
        self.assertEqual(r["cols"], ["b", "c", "p"])
        self.assertEqual(
            r["rows"],
            [
                [1, "f", "{(1)}"],
                [1, "t", "{(1),(1)}"],
            ],
        )

    def test_infinite_depth_with_limit_5(self) -> None:
        r = self._get("inf_depth_limit5")
        self.assertNotIn("error_code", r, r)
        self.assertEqual(r["cols"], ["x", "y"])
        self.assertEqual(len(r["rows"]), 5)
        self.assertEqual([row[0] for row in r["rows"]], [1, 2, 3, 4, 5])

    def test_validation_errors(self) -> None:
        expected = {
            "err_search_bad_col": "42601",
            "err_search_dup_col": "42701",
            "err_search_seq_exists": "42601",
            "err_cycle_bad_col": "42601",
            "err_cycle_dup_col": "42701",
            "err_cycle_mark_exists": "42601",
            "err_cycle_path_exists": "42601",
            "err_cycle_mark_eq_path": "42601",
            "err_seq_eq_mark": "42601",
            "err_seq_eq_path": "42601",
            "err_cycle_type_mismatch": "42804",
            "err_search_rhs_setop": "42601",
        }
        for name, code in expected.items():
            r = self._get(name)
            self.assertEqual(r.get("error_code"), code, f"{name}: {r}")

    def test_sqlite_dialect_parity(self) -> None:
        base_tmp = "/fast/tmp" if os.path.isdir("/fast/tmp") else tempfile.gettempdir()
        workdir = tempfile.mkdtemp(prefix="asql_w43_s211_sq_", dir=base_tmp)
        try:
            script = os.path.join(workdir, "run_sqlite.lisp")
            with open(script, "w", encoding="utf-8") as f:
                f.write(f'(load "{REPO_ROOT}/load.lisp")\n')
                f.write(SQLITE_HARNESS)
            env = dict(os.environ)
            env["ASQL_DIALECT"] = "sqlite"
            env["ASQL_ROOT"] = str(REPO_ROOT) + "/"
            proc = subprocess.run(
                [ARTERIAL_BIN, "run", script],
                env=env,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                text=True,
                timeout=60,
            )
            self.assertEqual(proc.returncode, 0, proc.stderr)
            lines = [ln.strip() for ln in proc.stdout.splitlines() if ln.strip().startswith("{")]
            self.assertTrue(lines, proc.stdout)
            rec = json.loads(lines[-1])
            self.assertEqual(rec["cols"], ["x"])
            self.assertEqual(rec["rows"], [[1], [2], [3], [4], [5]])
        finally:
            shutil.rmtree(workdir, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
