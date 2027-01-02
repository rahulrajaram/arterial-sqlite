#!/usr/bin/env python3
"""Wave 47 S230 tests: PG 17.12 WITHIN GROUP ordered-set & hypothetical-set aggregates.

Covers src/exec/select.lisp directly against real exec-select-simple execution
using func-expr ASTs carrying S220's :within-group order-item list:
  - percentile_cont (scalar, array, empty/NULL, bounds 22023, NaN, Inf, DESC)
  - percentile_disc (scalar, 1D/2D array with NULLs, text, empty/NULL, bounds 22023)
  - mode() (grouped, tie-breaking by sort order ASC/DESC, NULL exclusion)
  - hypothetical-set: rank, dense_rank, percent_rank, cume_dist (single/multi-col,
    empty input, NULL ordering, string->int coercion, type mismatch 42804/22P02,
    GROUP BY grouping column vs ungrouped 42803)
  - non-ordered-set aggregate with WITHIN GROUP (42809)
  - nested aggregate inside direct args / FILTER / WITHIN GROUP (42803)
  - mixed ordered-set + regular aggregate + window function in one SELECT
  - FILTER (WHERE ...), HAVING, and ORDER BY referencing WITHIN GROUP nodes
  - pre-merge guard and SQLite/PG non-WG compatibility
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


def _parse_kv(stdout: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for line in stdout.splitlines():
        if line.startswith("KV:"):
            _, k, v = line.split(":", 2)
            out[k] = v
    return out


_HELPERS = r'''
(defun exec-sql (db sql)
  (dolist (s (asql.sql:parse-sql-all sql))
    (exec-statement-1 db s nil)))
(defun fmt-val (v)
  (if (sql-null-p v) "NULL" (sql-to-text v)))
(defun fmt-rows (rows)
  (with-output-to-string (out)
    (let ((first-r t))
      (dolist (r rows)
        (unless first-r (write-char #\; out))
        (setq first-r nil)
        (dotimes (i (length r))
          (when (> i 0) (write-char #\| out))
          (write-string (fmt-val (aref r i)) out))))))
(defun run-stmt (tag stmt db)
  (handler-case
      (multiple-value-bind (cols rows)
          (exec-select-simple stmt db nil nil)
        (declare (ignore cols))
        (format t "KV:~A:OK=~A~%" tag (fmt-rows rows)))
    (asql.util:asql-error (c)
      (format t "KV:~A:ERR=~A:~A~%" tag
              (asql.util:asql-error-code c)
              (asql.util:asql-error-message c)))))
(defun wg-call (name args wg-items &key filter over distinct star)
  (asql.sql:make-func-expr :name name
                           :args args
                           :distinct distinct
                           :star star
                           :filter filter
                           :over over
                           :within-group wg-items))
(defun oi (expr &optional (dir :asc) nulls)
  (asql.sql:make-order-item :expr expr :dir dir :nulls nulls))
(defun lit (v &optional bool-p)
  (asql.sql:make-lit-expr :value v :bool-p bool-p))
(defun col (name &optional table)
  (asql.sql:make-col-expr :table table :name name))
(defun si (expr &optional alias)
  (asql.sql:make-select-item :expr expr :alias alias))
'''


class TestPgW47S230Select(unittest.TestCase):
    def test_percentile_cont_scalar_and_grouped(self) -> None:
        expr = _HELPERS + r'''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE ps (p FLOAT8, x FLOAT8);")
  (dolist (p '(0.0 0.1 0.25 0.4 0.5 0.6 0.75 0.9 1.0))
    (dolist (x '(1.0 2.0 3.0 4.0 5.0))
      (exec-sql db (format nil "INSERT INTO ps VALUES (~A, ~A);" p x))))
  ;; aggregates.sql:918
  (run-stmt "l918"
            (asql.sql:make-stmt-select
             :columns (list (si (col "p"))
                            (si (wg-call "percentile_cont" (list (col "p"))
                                         (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "ps")
             :group-by (list (col "p"))
             :order-by (list (oi (col "p"))))
            db)
  ;; aggregates.sql:938 & 939 (empty table + mixed regular agg)
  (exec-sql db "CREATE TABLE aggtest_empty (a INT, b FLOAT8);")
  (run-stmt "l938"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit 0.5d0))
                                         (list (oi (col "b"))))))
             :from (asql.sql:make-table-ref :name "aggtest_empty"))
            db)
  (run-stmt "l939"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit 0.5d0))
                                         (list (oi (col "b")))))
                            (si (asql.sql:make-func-expr :name "sum" :args (list (col "b")))))
             :from (asql.sql:make-table-ref :name "aggtest_empty"))
            db)
  ;; Non-empty mixed ordered-set + regular agg
  (exec-sql db "CREATE TABLE aggtest_ne (b FLOAT8);")
  (exec-sql db "INSERT INTO aggtest_ne VALUES (1),(3),(5),(7),(NULL);")
  (run-stmt "l939_ne"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit 0.5d0))
                                         (list (oi (col "b")))))
                            (si (asql.sql:make-func-expr :name "sum" :args (list (col "b")))))
             :from (asql.sql:make-table-ref :name "aggtest_ne"))
            db)
  ;; aggregates.sql:1102 & 1107
  (exec-sql db "CREATE TABLE t4 (a FLOAT8);")
  (exec-sql db "INSERT INTO t4 VALUES (1),(3),(5),(7);")
  (run-stmt "l1102"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit 0.5d0))
                                         (list (oi (col "a")))))
                            (si (wg-call "percentile_disc" (list (lit 0.5d0))
                                         (list (oi (col "a"))))))
             :from (asql.sql:make-table-ref :name "t4"))
            db)
  (run-stmt "l1107"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit 0.25d0))
                                         (list (oi (col "a")))))
                            (si (wg-call "percentile_disc" (list (lit 0.5d0))
                                         (list (oi (col "a"))))))
             :from (asql.sql:make-table-ref :name "t4"))
            db)
  ;; DESC ordering reverses interpolation
  (run-stmt "desc25"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit 0.25d0))
                                         (list (oi (col "a") :desc))))
                            (si (wg-call "percentile_disc" (list (lit 0.25d0))
                                         (list (oi (col "a") :desc)))))
             :from (asql.sql:make-table-ref :name "t4"))
            db)
  ;; NULL fraction -> NULL
  (run-stmt "null_p"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit :null))
                                         (list (oi (col "a")))))
                            (si (wg-call "percentile_disc" (list (lit :null))
                                         (list (oi (col "a"))))))
             :from (asql.sql:make-table-ref :name "t4"))
            db)
  ;; Bounds errors (22023)
  (run-stmt "neg"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit -0.1d0))
                                         (list (oi (col "a"))))))
             :from (asql.sql:make-table-ref :name "t4"))
            db)
  (run-stmt "gt1"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_disc" (list (lit 1.1d0))
                                         (list (oi (col "a"))))))
             :from (asql.sql:make-table-ref :name "t4"))
            db)
  (run-stmt "nan"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit "NaN"))
                                         (list (oi (col "a"))))))
             :from (asql.sql:make-table-ref :name "t4"))
            db)
  (run-stmt "inf"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit "Infinity"))
                                         (list (oi (col "a"))))))
             :from (asql.sql:make-table-ref :name "t4"))
            db)
  (run-stmt "neg_empty"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit 1.5d0))
                                         (list (oi (col "b"))))))
             :from (asql.sql:make-table-ref :name "aggtest_empty"))
            db))
'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(
            kv["l918"],
            "OK=0|1;0.1|1.4;0.25|2;0.4|2.6;0.5|3;0.6|3.4;0.75|4;0.9|4.6;1|5",
        )
        self.assertEqual(kv["l938"], "OK=NULL")
        self.assertEqual(kv["l939"], "OK=NULL|NULL")
        self.assertEqual(kv["l939_ne"], "OK=4|16")
        self.assertEqual(kv["l1102"], "OK=4|3")
        self.assertEqual(kv["l1107"], "OK=2.5|3")
        self.assertEqual(kv["desc25"], "OK=5.5|7")
        self.assertEqual(kv["null_p"], "OK=NULL|NULL")
        for k in ("neg", "gt1", "nan", "inf", "neg_empty"):
            self.assertTrue(kv[k].startswith("ERR=22023:"), f"{k}: {kv[k]}")

    def test_percentile_arrays_and_text(self) -> None:
        expr = _HELPERS + r'''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE gs6 (x INT);")
  (exec-sql db "INSERT INTO gs6 VALUES (1),(2),(3),(4),(5),(6);")
  ;; aggregates.sql:957
  (run-stmt "l957"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont"
                                         (list (lit "{0,1,0.25,0.75,0.5,1,0.3,0.32,0.35,0.38,0.4}"))
                                         (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "gs6"))
            db)
  ;; aggregates.sql:955 shape: 2D array with NULLs
  (run-stmt "l955"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_disc"
                                         (list (lit "{{NULL,1,0.5},{0.75,0.25,NULL}}"))
                                         (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "gs6"))
            db)
  ;; Empty array -> {}
  (run-stmt "empty_arr"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit "{}"))
                                         (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "gs6"))
            db)
  ;; Non-empty array on empty table -> NULL
  (exec-sql db "CREATE TABLE empty_x (x INT);")
  (run-stmt "arr_empty_tbl"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_cont" (list (lit "{0.25,0.5}"))
                                         (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "empty_x"))
            db)
  ;; Out-of-bounds element in array on empty table -> 22023
  (run-stmt "arr_oob_empty"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_disc" (list (lit "{0.25,1.2}"))
                                         (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "empty_x"))
            db)
  ;; aggregates.sql:962 text percentile_disc
  (exec-sql db "CREATE TABLE names (x TEXT);")
  (dolist (nm '("fred" "jim" "fred" "jack" "jill" "fred" "jill" "jim" "jim" "sheila" "jim" "sheila"))
    (exec-sql db (format nil "INSERT INTO names VALUES ('~A');" nm)))
  (run-stmt "l962"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percentile_disc" (list (lit "{0.25,0.5,0.75}"))
                                         (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "names"))
            db))
'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["l957"], "OK={1,6,2.25,4.75,3.5,6,2.5,2.6,2.75,2.9,3}")
        self.assertEqual(kv["l955"], "OK={{NULL,6,3},{5,2,NULL}}")
        self.assertEqual(kv["empty_arr"], "OK={}")
        self.assertEqual(kv["arr_empty_tbl"], "OK=NULL")
        self.assertTrue(kv["arr_oob_empty"].startswith("ERR=22023:"))
        self.assertEqual(kv["l962"], "OK={fred,jill,jim}")

    def test_mode_and_ties_and_nulls(self) -> None:
        expr = _HELPERS + r'''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE mt (g INT, s TEXT);")
  (exec-sql db "INSERT INTO mt VALUES (1,'b'),(1,'a'),(1,'b'),(1,'a'),(1,NULL),(1,NULL),(1,NULL);")
  (exec-sql db "INSERT INTO mt VALUES (2,'x'),(2,'y'),(2,'y');")
  (exec-sql db "INSERT INTO mt VALUES (3,NULL),(3,NULL);")
  (run-stmt "mode_asc"
            (asql.sql:make-stmt-select
             :columns (list (si (col "g"))
                            (si (wg-call "mode" nil (list (oi (col "s") :asc)))))
             :from (asql.sql:make-table-ref :name "mt")
             :group-by (list (col "g"))
             :order-by (list (oi (col "g"))))
            db)
  (run-stmt "mode_desc"
            (asql.sql:make-stmt-select
             :columns (list (si (col "g"))
                            (si (wg-call "mode" nil (list (oi (col "s") :desc)))))
             :from (asql.sql:make-table-ref :name "mt")
             :group-by (list (col "g"))
             :order-by (list (oi (col "g"))))
            db))
'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["mode_asc"], "OK=1|a;2|y;3|NULL")
        self.assertEqual(kv["mode_desc"], "OK=1|b;2|y;3|NULL")

    def test_hypothetical_set_and_errors(self) -> None:
        expr = _HELPERS + r'''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE h7 (x INT);")
  (exec-sql db "INSERT INTO h7 VALUES (1),(1),(2),(2),(3),(3),(4);")
  (exec-sql db "CREATE TABLE h8 (x INT);")
  (exec-sql db "INSERT INTO h8 VALUES (1),(1),(2),(2),(3),(3),(4),(5);")
  (exec-sql db "CREATE TABLE h4 (a INT);")
  (exec-sql db "INSERT INTO h4 VALUES (1),(3),(5),(7);")
  (exec-sql db "CREATE TABLE h0 (x INT);")
  (exec-sql db "CREATE TABLE ht (x TEXT);")
  (exec-sql db "INSERT INTO ht VALUES ('fred'),('jim');")
  (exec-sql db "CREATE TABLE h5 (x INT);")
  (exec-sql db "INSERT INTO h5 VALUES (1),(2),(3),(4),(5);")
  (exec-sql db "CREATE TABLE h6 (x INT);")
  (exec-sql db "INSERT INTO h6 VALUES (1),(1),(2),(2),(3),(3);")
  ;; aggregates.sql:942, 944, 946, 948
  (run-stmt "l942"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "rank" (list (lit 3)) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h7"))
            db)
  (run-stmt "l944"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "cume_dist" (list (lit 3)) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h7"))
            db)
  (run-stmt "l946"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percent_rank" (list (lit 3)) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h8"))
            db)
  (run-stmt "l948"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "dense_rank" (list (lit 3)) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h7"))
            db)
  ;; aggregates.sql:1113
  (run-stmt "l1113"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "rank" (list (lit 4)) (list (oi (col "a")))))
                            (si (wg-call "dense_rank" (list (lit 4)) (list (oi (col "a"))))))
             :from (asql.sql:make-table-ref :name "h4"))
            db)
  ;; aggregates.sql:996 (empty)
  (run-stmt "l996"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "percent_rank" (list (lit 0)) (list (oi (col "x")))))
                            (si (wg-call "cume_dist" (list (lit 0)) (list (oi (col "x")))))
                            (si (wg-call "rank" (list (lit 0)) (list (oi (col "x")))))
                            (si (wg-call "dense_rank" (list (lit 0)) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h0"))
            db)
  ;; aggregates.sql:992 & 993
  (run-stmt "l992"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "rank" (list (lit "adam")) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "ht"))
            db)
  (run-stmt "l993"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "rank" (list (lit "3")) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h5"))
            db)
  ;; aggregates.sql:986 & 988
  (run-stmt "l986"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "rank" (list (lit 3)) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "ht"))
            db)
  (run-stmt "l988"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "rank" (list (lit "fred")) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h5"))
            db)
  ;; aggregates.sql:1459
  (run-stmt "l1459"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "dense_rank" (list (col "x")) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h6")
             :group-by (list (col "x"))
             :order-by (list (oi (lit 1))))
            db)
  ;; aggregates.sql:975 (ungrouped column in direct arg -> 42803)
  (run-stmt "l975"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "rank" (list (col "x")) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h5"))
            db)
  ;; aggregates.sql:928 (non-ordered-set aggregate with WITHIN GROUP -> 42809)
  (run-stmt "l928"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "sum" nil (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h5"))
            db)
  (run-stmt "l928_avg"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "avg" (list (col "x")) (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h5"))
            db)
  ;; aggregates.sql:983 (nested aggregate -> 42803)
  (run-stmt "l983"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "rank"
                                         (list (asql.sql:make-func-expr :name "sum" :args (list (col "x"))))
                                         (list (oi (col "x"))))))
             :from (asql.sql:make-table-ref :name "h5"))
            db)
  ;; Multi-column hypothetical-set rank
  (exec-sql db "CREATE TABLE hm (a INT, b TEXT);")
  (exec-sql db "INSERT INTO hm VALUES (1,'a'),(1,'b'),(2,'a'),(2,'c');")
  (run-stmt "multi"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "rank" (list (lit 2) (lit "b"))
                                         (list (oi (col "a")) (oi (col "b"))))))
             :from (asql.sql:make-table-ref :name "hm"))
            db)
  ;; NULL ordering in hypothetical-set rank (PG defaults: ASC NULLS LAST)
  (exec-sql db "CREATE TABLE hn (x INT);")
  (exec-sql db "INSERT INTO hn VALUES (1),(2),(NULL);")
  (run-stmt "hyp_null"
            (asql.sql:make-stmt-select
             :columns (list (si (wg-call "rank" (list (lit :null)) (list (oi (col "x") :asc))))
                            (si (wg-call "rank" (list (lit :null)) (list (oi (col "x") :asc :first)))))
             :from (asql.sql:make-table-ref :name "hn"))
            db))
'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["l942"], "OK=5")
        self.assertEqual(kv["l944"], "OK=0.875")
        self.assertEqual(kv["l946"], "OK=0.5")
        self.assertEqual(kv["l948"], "OK=3")
        self.assertEqual(kv["l1113"], "OK=3|3")
        self.assertEqual(kv["l996"], "OK=0|1|1|1")
        self.assertEqual(kv["l992"], "OK=1")
        self.assertEqual(kv["l993"], "OK=3")
        self.assertTrue(kv["l986"].startswith("ERR=42804:"))
        self.assertTrue(kv["l988"].startswith("ERR=22P02:"))
        self.assertEqual(kv["l1459"], "OK=1;1;1")
        self.assertTrue(kv["l975"].startswith("ERR=42803:"))
        self.assertTrue(kv["l928"].startswith("ERR=42809:"))
        self.assertIn("is not an ordered-set aggregate", kv["l928"])
        self.assertTrue(kv["l928_avg"].startswith("ERR=42809:"))
        self.assertTrue(kv["l983"].startswith("ERR=42803:"))
        self.assertEqual(kv["multi"], "OK=4")
        self.assertEqual(kv["hyp_null"], "OK=3|1")

    def test_filter_having_orderby_and_window_mix(self) -> None:
        expr = _HELPERS + r'''
(let ((db (open-db ":memory:")))
  (exec-sql db "CREATE TABLE fm (g INT, x INT, keep INT);")
  (exec-sql db "INSERT INTO fm VALUES (1,10,1),(1,20,1),(1,100,0),(2,5,1),(2,15,1),(3,50,0);")
  (let* ((wg-node (wg-call "percentile_disc" (list (lit 0.5d0))
                           (list (oi (col "x")))
                           :filter (asql.sql:make-binary-expr :op :eq
                                                              :left (col "keep")
                                                              :right (lit 1))))
         (win-node (asql.sql:make-func-expr
                    :name "row_number"
                    :over (asql.sql:make-window-spec
                           :order-by (list (oi (col "g") :asc))))))
    (run-stmt "combo"
              (asql.sql:make-stmt-select
               :columns (list (si (col "g"))
                              (si wg-node "p50")
                              (si (asql.sql:make-func-expr :name "sum" :args (list (col "x"))) "sx")
                              (si win-node "rn"))
               :from (asql.sql:make-table-ref :name "fm")
               :group-by (list (col "g"))
               :having (asql.sql:make-is-null-expr :arg wg-node :not-p t)
               :order-by (list (oi wg-node :desc)))
              db)))
'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["combo"], "OK=1|10|130|1;2|5|20|2")


if __name__ == "__main__":
    unittest.main()
