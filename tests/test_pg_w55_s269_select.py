#!/usr/bin/env python3
"""Wave 55 (S269): Fix stmt-select-items -> stmt-select-columns crash in the
recursive UNION varbit/bit guard in src/exec/select.lisp."""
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

(defun test-run (name db sql)
  (handler-case
      (let ((stmt (asql.sql:parse-sql sql)))
        (multiple-value-bind (cols rows) (exec-select stmt db nil nil)
          (test-emit-res name cols rows nil nil)))
    (sql-unsupported-error (e)
      (test-emit-res name nil nil (or (asql-error-code e) "0A000") (asql-error-message e)))
    (sql-runtime-error (e)
      (test-emit-res name nil nil (or (asql-error-code e) "ERR") (asql-error-message e)))
    (error (e)
      (test-emit-res name nil nil "XX000" (format nil "~A" e)))))

(let ((db (open-db)))
  ;; Recursive UNION DISTINCT with varbit/bit anchors must raise 0A000.
  (test-run "rec_union_values_varbit" db
            "WITH RECURSIVE t(n) AS (VALUES ('01'::varbit) UNION SELECT n || '10'::varbit FROM t WHERE n < '100'::varbit) SELECT n FROM t")
  (test-run "rec_union_select_varbit" db
            "WITH RECURSIVE t(n) AS (SELECT '01'::varbit UNION SELECT n || '10'::varbit FROM t WHERE n < '100'::varbit) SELECT n FROM t")
  (test-run "rec_union_select_bit_n" db
            "WITH RECURSIVE t(n) AS (SELECT '01'::bit(2) UNION SELECT n FROM t WHERE false) SELECT n FROM t")
  (test-run "rec_union_select_bit_varying" db
            "WITH RECURSIVE t(n) AS (SELECT '01'::bit varying UNION SELECT n FROM t WHERE false) SELECT n FROM t")

  ;; Recursive UNION ALL with varbit is allowed.
  (test-run "rec_union_all_values_varbit" db
            "WITH RECURSIVE t(n) AS (VALUES ('01'::varbit) UNION ALL SELECT n || '10'::varbit FROM t WHERE length(n::text) < 4) SELECT n FROM t")
  (test-run "rec_union_all_select_varbit" db
            "WITH RECURSIVE t(n) AS (SELECT '01'::varbit UNION ALL SELECT n || '10'::varbit FROM t WHERE length(n::text) < 4) SELECT n FROM t")

  ;; Plain WITH RECURSIVE SELECT arms with UNION DISTINCT must not crash with XX000.
  (test-run "rec_union_select_10_minus_n" db
            "WITH RECURSIVE t(n) AS (SELECT 1 UNION SELECT 10 - n FROM t) SELECT * FROM t")
  (test-run "rec_union_select_limit_10" db
            "WITH RECURSIVE t(n) AS (SELECT 1 UNION SELECT n + 1 FROM t) SELECT * FROM t LIMIT 10")
  (test-run "rec_union_select_dups" db
            "WITH RECURSIVE cte(a) AS (SELECT a FROM (VALUES (1), (1)) AS d(a) UNION SELECT a FROM cte) SELECT a FROM cte"))
"""


class TestPgW55S269Select(unittest.TestCase):
    results: dict[str, dict] = {}

    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = "/fast/tmp" if os.path.isdir("/fast/tmp") else tempfile.gettempdir()
        cls.workdir = tempfile.mkdtemp(prefix="asql_w55_s269_", dir=base_tmp)
        script = os.path.join(cls.workdir, "run.lisp")
        with open(script, "w", encoding="utf-8") as f:
            f.write(f'(load "{REPO_ROOT}/load.lisp")\n')
            f.write(LISP_HARNESS)
        env = dict(os.environ)
        env["ASQL_DIALECT"] = "postgres"
        env["ASQL_ROOT"] = str(REPO_ROOT) + "/"
        proc = subprocess.run(
            [ARTERIAL_BIN, "run", script],
            env=env,
            cwd=str(REPO_ROOT),
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"arterial run failed (rc={proc.returncode})\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
            )
        cls.results = {}
        for line in proc.stdout.splitlines():
            line = line.strip()
            if line.startswith("{"):
                obj = json.loads(line)
                cls.results[obj["name"]] = obj

    @classmethod
    def tearDownClass(cls) -> None:
        if hasattr(cls, "workdir") and os.path.isdir(cls.workdir):
            shutil.rmtree(cls.workdir, ignore_errors=True)

    def _get(self, name: str) -> dict:
        self.assertIn(name, self.results, f"missing result for {name}: {list(self.results)}")
        return self.results[name]

    def test_recursive_union_varbit_values_0a000(self) -> None:
        r = self._get("rec_union_values_varbit")
        self.assertEqual(r.get("error_code"), "0A000", r)
        self.assertIn("could not implement recursive UNION", r.get("error_msg", ""), r)

    def test_recursive_union_varbit_select_0a000(self) -> None:
        for name in (
            "rec_union_select_varbit",
            "rec_union_select_bit_n",
            "rec_union_select_bit_varying",
        ):
            with self.subTest(case=name):
                r = self._get(name)
                self.assertEqual(r.get("error_code"), "0A000", r)
                self.assertIn("could not implement recursive UNION", r.get("error_msg", ""), r)

    def test_recursive_union_all_varbit_allowed(self) -> None:
        for name in ("rec_union_all_values_varbit", "rec_union_all_select_varbit"):
            with self.subTest(case=name):
                r = self._get(name)
                self.assertNotIn("error_code", r, r)
                self.assertEqual(r["cols"], ["n"])
                self.assertEqual(r["rows"], [["01"], ["0110"]], r)

    def test_plain_recursive_union_select_arms(self) -> None:
        r1 = self._get("rec_union_select_10_minus_n")
        self.assertNotIn("error_code", r1, r1)
        self.assertEqual(r1["cols"], ["n"])
        self.assertEqual(sorted(row[0] for row in r1["rows"]), [1, 9], r1)

        r2 = self._get("rec_union_select_limit_10")
        self.assertNotIn("error_code", r2, r2)
        self.assertEqual(r2["cols"], ["n"])
        self.assertEqual([row[0] for row in r2["rows"]], list(range(1, 11)), r2)

        r3 = self._get("rec_union_select_dups")
        self.assertNotIn("error_code", r3, r3)
        self.assertEqual(r3["cols"], ["a"])
        self.assertEqual(r3["rows"], [[1]], r3)


if __name__ == "__main__":
    unittest.main()
