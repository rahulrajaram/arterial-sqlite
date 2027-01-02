#!/usr/bin/env python3
"""Wave 57 slice S276 tests for non-USING parenthesized join aliases in src/exec/select.lisp.

Tests the S273 AST contract directly via Lisp AST construction:
  For `(t1 JOIN t2 ON ...) AS tx', S273 sets `(join-ref-using-alias inner) "tx"'
  with `(join-ref-using inner) NIL'.
When `join-ref-using' IS non-NIL, existing `%attach-using-alias-group' handles it.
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
        f'(let ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'      (db (open-db ":memory:")))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (ex (sql) (exec-statement-1 db (p1 sql) nil))\n'
        f'         (parse-expr (sql)\n'
        f'           (when sql\n'
        f'             (asql.sql::stmt-select-where\n'
        f'              (p1 (format nil "SELECT 1 FROM t_dummy WHERE ~A" sql)))))\n'
        f'         (val-str (v)\n'
        f'           (cond ((sql-null-p v) "NULL")\n'
        f'                 ((floatp v) (format nil "~,1F" v))\n'
        f'                 (t (format nil "~A" v))))\n'
        f'         (fmt-cols (cols)\n'
        f'           (format nil "~{{~A~^,~}}" (coerce cols \'list)))\n'
        f'         (fmt-rows (rows)\n'
        f'           (format nil "~{{~A~^;~}}"\n'
        f'                   (mapcar (lambda (r)\n'
        f'                             (format nil "~{{~A~^,~}}"\n'
        f'                                     (mapcar #\'val-str r)))\n'
        f'                           rows)))\n'
        f'         (fmt-res (res)\n'
        f'           (format nil "~A|~A" (fmt-cols (first res)) (fmt-rows (second res))))\n'
        f'         (mk-join (jtype left right &key on using natural using-alias)\n'
        f'           (asql.sql:make-join-ref :type jtype :left left :right right\n'
        f'                                   :on (if (stringp on) (parse-expr on) on)\n'
        f'                                   :using using :natural natural\n'
        f'                                   :using-alias using-alias))\n'
        f'         (mk-sel (cols from &key where group-by having order-by distinct-on)\n'
        f'           (let ((s (p1 (format nil "SELECT ~@[DISTINCT ON (~A) ~]~A FROM t_dummy~@[ WHERE ~A~]~@[ GROUP BY ~A~]~@[ HAVING ~A~]~@[ ORDER BY ~A~]"\n'
        f'                               distinct-on cols where group-by having order-by))))\n'
        f'             (setf (asql.sql::stmt-select-from s) from)\n'
        f'             s))\n'
        f'         (run-s (s)\n'
        f'           (let ((r (exec-statement-1 db s nil)))\n'
        f'             (fmt-res (list (exec-result-columns r) (exec-result-rows r)))))\n'
        f'         (capture (label fn)\n'
        f'           (handler-case\n'
        f'               (let ((res (funcall fn)))\n'
        f'                 (format t "KV:~A:OK:~A~%" label res))\n'
        f'             (sql-unsupported-error (e)\n'
        f'               (format t "KV:~A:UNSUP:~A~%" label (asql-error-message e)))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (format t "KV:~A:ERR:~A:~A~%" label (asql-error-code e) (asql-error-message e))))))\n'
        f'{expr}\n'
        f'  ))\n'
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


class TestPgW57S276ParenJoinAlias(unittest.TestCase):
    def test_paren_join_alias_positive_and_negative_semantics(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t1 (id int, a text)")
    (ex "CREATE TABLE t2 (id int, b text)")
    (ex "CREATE TABLE t3 (x int, c text)")
    (ex "CREATE TABLE e1 (id int, a text)")
    (ex "CREATE TABLE e2 (id int, b text)")
    (ex "INSERT INTO t1 VALUES (1, 'one'), (2, 'two')")
    (ex "INSERT INTO t2 VALUES (1, 'uno'), (3, 'tres')")
    (ex "INSERT INTO t3 VALUES (1, 'ek'), (9, 'nau')")
    (let* ((rt1 (asql.sql:make-table-ref :name "t1"))
           (rt2 (asql.sql:make-table-ref :name "t2"))
           (rt3 (asql.sql:make-table-ref :name "t3"))
           (re1 (asql.sql:make-table-ref :name "e1"))
           (re2 (asql.sql:make-table-ref :name "e2"))
           (j-inner (mk-join :inner rt1 rt2 :on "t1.id = t2.id" :using-alias "tx"))
           (j-left (mk-join :left rt1 rt2 :on "t1.id = t2.id" :using-alias "tx"))
           (j-right (mk-join :right rt1 rt2 :on "t1.id = t2.id" :using-alias "tx"))
           (j-full (mk-join :full rt1 rt2 :on "t1.id = t2.id" :using-alias "tx"))
           (j-cross (mk-join :cross rt1 rt2 :using-alias "tx"))
           (j-nat (mk-join :inner rt1 rt2 :natural t :using-alias "tx"))
           (j-empty (mk-join :inner re1 re2 :on "e1.id = e2.id" :using-alias "tx"))
           (j-self-shadow (mk-join :inner
                                   (asql.sql:make-table-ref :name "t1" :alias "tx")
                                   rt2
                                   :on "tx.id = t2.id"
                                   :using-alias "tx"))
           (j-nested (mk-join :left
                              (mk-join :inner rt1 rt2 :on "t1.id = t2.id" :using-alias "inner_j")
                              rt3
                              :on "inner_j.b = 'uno' AND t3.x = 1"
                              :using-alias "outer_j"))
           (j-nested-bad-on (mk-join :left
                                     (mk-join :inner rt1 rt2 :on "t1.id = t2.id" :using-alias "inner_j")
                                     rt3
                                     :on "t1.id = t3.x"
                                     :using-alias "outer_j"))
           (j-outer-shadow (mk-join :inner
                                    (asql.sql:make-table-ref :name "t1" :alias "x")
                                    (mk-join :inner
                                             (asql.sql:make-table-ref :name "t1" :alias "x")
                                             (asql.sql:make-table-ref :name "t2" :alias "y")
                                             :on "x.id = y.id"
                                             :using-alias "tx")
                                    :on "x.a = tx.a"))
           (j-outer-on-ambig (mk-join :inner rt3 j-inner :on "t3.x = tx.id"))
           (j-outer-on-hidden (mk-join :inner rt3 j-inner :on "t3.x = t1.id")))
      ;; Positive cases
      (capture "qual_cols" (lambda () (run-s (mk-sel "tx.a, tx.b" j-inner))))
      (capture "star" (lambda () (run-s (mk-sel "*" j-inner))))
      (capture "tx_star" (lambda () (run-s (mk-sel "tx.*" j-inner))))
      (capture "unqual_cols" (lambda () (run-s (mk-sel "a, b" j-inner))))
      (capture "where_tx" (lambda () (run-s (mk-sel "tx.a, tx.b" j-inner :where "tx.a = 'one'"))))
      (capture "agg_cnt" (lambda () (run-s (mk-sel "count(*) AS c" j-inner))))
      (capture "gby_tx" (lambda () (run-s (mk-sel "tx.a, count(*) AS c" j-inner :group-by "tx.a" :order-by "tx.a"))))
      (capture "order_alias_id" (lambda () (run-s (mk-sel "tx.a AS id" j-inner :order-by "id"))))
      (capture "left_join" (lambda () (run-s (mk-sel "tx.a, tx.b" j-left :order-by "tx.a"))))
      (capture "right_join" (lambda () (run-s (mk-sel "tx.a, tx.b" j-right :order-by "tx.b"))))
      (capture "full_join" (lambda () (run-s (mk-sel "tx.a, tx.b" j-full :order-by "tx.a NULLS LAST, tx.b"))))
      (capture "cross_cnt" (lambda () (run-s (mk-sel "count(*) AS c" j-cross))))
      (capture "nat_join" (lambda () (run-s (mk-sel "tx.id, tx.a, tx.b" j-nat))))
      (capture "nat_star" (lambda () (run-s (mk-sel "*" j-nat))))
      (capture "self_shadow" (lambda () (run-s (mk-sel "tx.a, tx.b" j-self-shadow))))
      (capture "nested_ok" (lambda () (run-s (mk-sel "outer_j.a, outer_j.b, outer_j.c" j-nested :order-by "outer_j.a"))))
      (capture "outer_shadow" (lambda () (run-s (mk-sel "x.a, tx.b" j-outer-shadow))))
      (capture "empty_ok" (lambda () (run-s (mk-sel "tx.a" j-empty))))
      (capture "empty_star" (lambda () (run-s (mk-sel "tx.*" j-empty))))
      ;; Negative controls: 42P01 hidden inner aliases
      (capture "hid_t1_sel" (lambda () (run-s (mk-sel "t1.a" j-inner))))
      (capture "hid_t2_sel" (lambda () (run-s (mk-sel "t2.b" j-inner))))
      (capture "hid_t1_star" (lambda () (run-s (mk-sel "t1.*" j-inner))))
      (capture "hid_t1_where" (lambda () (run-s (mk-sel "tx.a" j-inner :where "t1.id = 1"))))
      (capture "hid_t1_order" (lambda () (run-s (mk-sel "tx.a" j-inner :order-by "t1.a"))))
      (capture "hid_inner_j" (lambda () (run-s (mk-sel "inner_j.a" j-nested))))
      (capture "hid_outer_on" (lambda () (run-s (mk-sel "outer_j.a" j-nested-bad-on))))
      (capture "hid_sib_on" (lambda () (run-s (mk-sel "tx.a" j-outer-on-hidden))))
      (capture "hid_empty_t1" (lambda () (run-s (mk-sel "e1.a" j-empty))))
      (capture "hid_nat_t1" (lambda () (run-s (mk-sel "t1.a" j-nat))))
      (capture "hid_shadow_y" (lambda () (run-s (mk-sel "y.b" j-outer-shadow))))
      ;; Negative controls: 42702 ambiguous duplicate columns inside tx
      (capture "ambig_tx_id" (lambda () (run-s (mk-sel "tx.id" j-inner))))
      (capture "ambig_unqual_id" (lambda () (run-s (mk-sel "id" j-inner))))
      (capture "ambig_where_tx_id" (lambda () (run-s (mk-sel "tx.a" j-inner :where "tx.id = 1"))))
      (capture "ambig_order_tx_id" (lambda () (run-s (mk-sel "tx.a" j-inner :order-by "tx.id"))))
      (capture "ambig_order_id" (lambda () (run-s (mk-sel "tx.a" j-inner :order-by "id"))))
      (capture "ambig_sib_on" (lambda () (run-s (mk-sel "tx.a" j-outer-on-ambig))))
      (capture "ambig_empty_id" (lambda () (run-s (mk-sel "tx.id" j-empty)))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["qual_cols"], "OK:a,b|one,uno")
        self.assertEqual(kv["star"], "OK:id,a,id,b|1,one,1,uno")
        self.assertEqual(kv["tx_star"], "OK:id,a,id,b|1,one,1,uno")
        self.assertEqual(kv["unqual_cols"], "OK:a,b|one,uno")
        self.assertEqual(kv["where_tx"], "OK:a,b|one,uno")
        self.assertEqual(kv["agg_cnt"], "OK:c|1")
        self.assertEqual(kv["gby_tx"], "OK:a,c|one,1")
        self.assertEqual(kv["order_alias_id"], "OK:id|one")
        self.assertEqual(kv["left_join"], "OK:a,b|one,uno;two,NULL")
        self.assertEqual(kv["right_join"], "OK:a,b|NULL,tres;one,uno")
        self.assertEqual(kv["full_join"], "OK:a,b|one,uno;two,NULL;NULL,tres")
        self.assertEqual(kv["cross_cnt"], "OK:c|4")
        self.assertEqual(kv["nat_join"], "OK:id,a,b|1,one,uno")
        self.assertEqual(kv["nat_star"], "OK:id,a,b|1,one,uno")
        self.assertEqual(kv["self_shadow"], "OK:a,b|one,uno")
        self.assertEqual(kv["nested_ok"], "OK:a,b,c|one,uno,ek")
        self.assertEqual(kv["outer_shadow"], "OK:a,b|one,uno")
        self.assertEqual(kv["empty_ok"], "OK:a|")
        self.assertEqual(kv["empty_star"], "OK:id,a,id,b|")

        for k in (
            "hid_t1_sel",
            "hid_t2_sel",
            "hid_t1_star",
            "hid_t1_where",
            "hid_t1_order",
            "hid_inner_j",
            "hid_outer_on",
            "hid_sib_on",
            "hid_empty_t1",
            "hid_nat_t1",
            "hid_shadow_y",
        ):
            self.assertTrue(kv[k].startswith("ERR:42P01:"), f"{k}: {kv[k]}")

        for k in (
            "ambig_tx_id",
            "ambig_unqual_id",
            "ambig_where_tx_id",
            "ambig_order_tx_id",
            "ambig_order_id",
            "ambig_sib_on",
            "ambig_empty_id",
        ):
            self.assertTrue(kv[k].startswith("ERR:42702:"), f"{k}: {kv[k]}")

    def test_nested_using_and_using_alias_preserved(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t1 (id int, a text)")
    (ex "CREATE TABLE t2 (id int, b text)")
    (ex "CREATE TABLE t3 (x int, c text)")
    (ex "INSERT INTO t1 VALUES (1, 'one'), (2, 'two')")
    (ex "INSERT INTO t2 VALUES (1, 'uno'), (3, 'tres')")
    (ex "INSERT INTO t3 VALUES (1, 'ek')")
    (let* ((rt1 (asql.sql:make-table-ref :name "t1"))
           (rt2 (asql.sql:make-table-ref :name "t2"))
           (rt3 (asql.sql:make-table-ref :name "t3"))
           ;; Existing USING + using-alias stays untouched
           (j-using (mk-join :inner rt1 rt2 :using '("id") :using-alias "u"))
           ;; Nested USING inside non-USING paren-join alias
           (j-nested-u (mk-join :left
                                (mk-join :inner rt1 rt2 :using '("id"))
                                rt3
                                :on "t3.x = id"
                                :using-alias "outer_u"))
           ;; Nested USING ... AS u inside non-USING paren-join alias xx
           (j-nested-ua (mk-join :left
                                 (mk-join :inner rt1 rt2 :using '("id") :using-alias "u")
                                 rt3
                                 :on "u.id = t3.x"
                                 :using-alias "xx")))
      (capture "using_ok" (lambda () (run-s (mk-sel "*, u.*" j-using :where "t1.a = 'one'"))))
      (capture "using_bad" (lambda () (run-s (mk-sel "u.a" j-using))))
      (capture "nested_u_star" (lambda () (run-s (mk-sel "outer_u.*" j-nested-u :order-by "outer_u.id"))))
      (capture "nested_u_hid" (lambda () (run-s (mk-sel "t1.a" j-nested-u))))
      (capture "nested_ua_star" (lambda () (run-s (mk-sel "xx.*" j-nested-ua :order-by "xx.id"))))
      (capture "nested_ua_hid" (lambda () (run-s (mk-sel "u.id" j-nested-ua))))
      (capture "nested_ua_hid_t1" (lambda () (run-s (mk-sel "t1.a" j-nested-ua)))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["using_ok"], "OK:id,a,b,id|1,one,uno,1")
        self.assertTrue(kv["using_bad"].startswith("ERR:42703:"), kv["using_bad"])
        self.assertEqual(kv["nested_u_star"], "OK:id,a,b,x,c|1,one,uno,1,ek")
        self.assertTrue(kv["nested_u_hid"].startswith("ERR:42P01:"), kv["nested_u_hid"])
        self.assertEqual(kv["nested_ua_star"], "OK:id,a,b,x,c|1,one,uno,1,ek")
        self.assertTrue(kv["nested_ua_hid"].startswith("ERR:42P01:"), kv["nested_ua_hid"])
        self.assertTrue(kv["nested_ua_hid_t1"].startswith("ERR:42P01:"), kv["nested_ua_hid_t1"])

    def test_lateral_paren_join_alias_and_correlated_outer_ref(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t1 (id int, a text)")
    (ex "CREATE TABLE t2 (id int, b text)")
    (ex "CREATE TABLE t3 (id int, c text)")
    (ex "CREATE TABLE t4 (id int, d text)")
    (ex "CREATE TABLE e1 (id int, a text)")
    (ex "INSERT INTO t1 VALUES (1, 'one')")
    (ex "INSERT INTO t2 VALUES (1, 'uno')")
    (ex "INSERT INTO t3 VALUES (1, 'ek')")
    (ex "INSERT INTO t4 VALUES (1, 'eins')")
    (let* ((rt1 (asql.sql:make-table-ref :name "t1"))
           (rt2 (asql.sql:make-table-ref :name "t2"))
           (rt3 (asql.sql:make-table-ref :name "t3"))
           (rt4 (asql.sql:make-table-ref :name "t4"))
           (re1 (asql.sql:make-table-ref :name "e1"))
           (lat-sub (p1 "SELECT t1.id AS lid"))
           (lat-sub-e (p1 "SELECT e1.id AS lid"))
           (lat-ref (asql.sql:make-subquery-ref :query lat-sub :alias "s" :lateral t))
           (lat-ref-e (asql.sql:make-subquery-ref :query lat-sub-e :alias "s" :lateral t))
           (j-lat (mk-join :inner rt1 lat-ref :on "true" :using-alias "tx"))
           (j-lat-empty (mk-join :inner re1 lat-ref-e :on "true" :using-alias "tx"))
           (j-lat-empty-bad (mk-join :inner re1 lat-ref :on "true" :using-alias "tx"))
           (j-inner (mk-join :inner rt1 rt2 :on "t1.id = t2.id" :using-alias "tx"))
           ;; Sibling USING join must not suppress ambiguity in tx
           (j-sib-using (mk-join :cross j-inner
                                 (mk-join :inner rt3 rt4 :using '("id"))))
           ;; Sibling USING join with non-overlapping paren-join alias stays unambiguous
           (j-sib-using-ok (mk-join :cross
                                    (mk-join :inner
                                             (asql.sql:make-table-ref :name "t1" :alias "s1")
                                             (asql.sql:make-table-ref :name "t2" :alias "s2")
                                             :on "s1.id = s2.id"
                                             :using-alias "tx")
                                    (mk-join :inner rt3 rt4 :using '("id"))))
           ;; Empty-left lateral WHERE missing alias (42P01) and bad col (42703)
           (lat-ref-empty-where (asql.sql:make-subquery-ref
                                 :query (p1 "SELECT 1 AS lid WHERE missing.id = 1")
                                 :alias "s" :lateral t))
           (lat-ref-empty-col (asql.sql:make-subquery-ref
                               :query (p1 "SELECT e1.nope AS lid")
                               :alias "s" :lateral t))
           (j-lat-empty-where (mk-join :inner re1 lat-ref-empty-where :on "true" :using-alias "tx"))
           (j-lat-empty-col (mk-join :inner re1 lat-ref-empty-col :on "true" :using-alias "tx"))
           ;; Outer t1 (distinct alias/value via outer table) referenced inside subquery
           (corr-sq (mk-sel "o.a" j-inner :where "tx.b = 'uno'"))
           (corr-sq-ambig (mk-sel "tx.id" j-inner))
           (outer-sel (let ((s (p1 "SELECT o.id FROM t1 o")))
                        (setf (asql.sql::stmt-select-columns s)
                              (list (asql.sql:make-select-item
                                     :expr (asql.sql:make-subquery-expr :query corr-sq)
                                     :alias "v")))
                        s))
           (outer-sel-ambig (let ((s (p1 "SELECT o.id FROM t1 o")))
                              (setf (asql.sql::stmt-select-columns s)
                                    (list (asql.sql:make-select-item
                                           :expr (asql.sql:make-subquery-expr :query corr-sq-ambig)
                                           :alias "v")))
                              s))
           ;; Outer t1 (different row value) shadowed by inner t1 inside subquery
           (outer-t1-val (progn
                           (ex "CREATE TABLE o1 (id int, a text)")
                           (ex "INSERT INTO o1 VALUES (9, 'outer_nine')")
                           (let ((s (p1 "SELECT t1.id FROM o1 t1")))
                             (setf (asql.sql::stmt-select-columns s)
                                   (list (asql.sql:make-select-item
                                          :expr (asql.sql:make-subquery-expr
                                                 :query (mk-sel "t1.a" j-inner :where "tx.b = 'uno'"))
                                          :alias "v")))
                             s))))
      (capture "lat_ok" (lambda () (run-s (mk-sel "tx.a, tx.lid" j-lat))))
      (capture "lat_hid" (lambda () (run-s (mk-sel "s.lid" j-lat))))
      (capture "lat_empty" (lambda () (run-s (mk-sel "tx.a, tx.lid" j-lat-empty))))
      (capture "lat_empty_bad" (lambda () (run-s (mk-sel "tx.a, tx.lid" j-lat-empty-bad))))
      (capture "sib_using_ambig" (lambda () (run-s (mk-sel "id" j-sib-using))))
      (capture "sib_using_tx_a" (lambda () (run-s (mk-sel "tx.a, tx.b" j-sib-using-ok))))
      (capture "lat_empty_where_bad" (lambda () (run-s (mk-sel "tx.a, tx.lid" j-lat-empty-where))))
      (capture "lat_empty_col_bad" (lambda () (run-s (mk-sel "tx.a, tx.lid" j-lat-empty-col))))
      (capture "distinct_on_alias" (lambda () (run-s (mk-sel "tx.a AS id" j-inner :distinct-on "id" :order-by "id"))))
      (capture "distinct_on_expr_ambig" (lambda () (run-s (mk-sel "tx.a AS id" j-inner :distinct-on "id + 0" :order-by "id + 0"))))
      (capture "distinct_on_dup_alias" (lambda () (run-s (mk-sel "tx.a AS id, tx.b AS id" j-inner :distinct-on "id" :order-by "id"))))
      (capture "order_id_expr_ambig" (lambda () (run-s (mk-sel "tx.a AS id" j-inner :order-by "id + 0"))))
      (capture "order_dup_alias_diff" (lambda () (run-s (mk-sel "tx.a AS z, tx.b AS z" j-inner :order-by "z"))))
      (capture "order_dup_alias_same" (lambda () (run-s (mk-sel "tx.a AS z, tx.a AS z" j-inner :order-by "z"))))
      (capture "corr_ok" (lambda () (run-s outer-sel)))
      (capture "corr_ambig" (lambda () (run-s outer-sel-ambig)))
      (capture "corr_outer_vs_inner" (lambda () (run-s outer-t1-val))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["lat_ok"], "OK:a,lid|one,1")
        self.assertTrue(kv["lat_hid"].startswith("ERR:42P01:"), kv["lat_hid"])
        self.assertEqual(kv["lat_empty"], "OK:a,lid|")
        self.assertTrue(kv["lat_empty_bad"].startswith("ERR:42P01:"), kv["lat_empty_bad"])
        self.assertTrue(kv["sib_using_ambig"].startswith("ERR:42702:"), kv["sib_using_ambig"])
        self.assertEqual(kv["sib_using_tx_a"], "OK:a,b|one,uno")
        self.assertTrue(kv["lat_empty_where_bad"].startswith("ERR:42P01:"), kv["lat_empty_where_bad"])
        self.assertTrue(kv["lat_empty_col_bad"].startswith("ERR:42703:"), kv["lat_empty_col_bad"])
        self.assertEqual(kv["distinct_on_alias"], "OK:id|one")
        self.assertTrue(kv["distinct_on_expr_ambig"].startswith("ERR:42702:"), kv["distinct_on_expr_ambig"])
        self.assertTrue(kv["distinct_on_dup_alias"].startswith("ERR:42702:"), kv["distinct_on_dup_alias"])
        self.assertIn("DISTINCT ON", kv["distinct_on_dup_alias"])
        self.assertTrue(kv["order_id_expr_ambig"].startswith("ERR:42702:"), kv["order_id_expr_ambig"])
        self.assertTrue(kv["order_dup_alias_diff"].startswith("ERR:42702:"), kv["order_dup_alias_diff"])
        self.assertEqual(kv["order_dup_alias_same"], "OK:z,z|one,one")
        self.assertEqual(kv["corr_ok"], "OK:v|one")
        self.assertTrue(kv["corr_ambig"].startswith("ERR:42702:"), kv["corr_ambig"])
        self.assertEqual(kv["corr_outer_vs_inner"], "OK:v|outer_nine")

    def test_sqlite_mode_unaffected(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t1 (id INTEGER, a TEXT)")
    (ex "CREATE TABLE t2 (id INTEGER, b TEXT)")
    (ex "INSERT INTO t1 VALUES (1, 'one')")
    (ex "INSERT INTO t2 VALUES (1, 'uno')")
    (let* ((rt1 (asql.sql:make-table-ref :name "t1"))
           (rt2 (asql.sql:make-table-ref :name "t2"))
           (j-pja (mk-join :inner rt1 rt2 :on "t1.id = t2.id" :using-alias "tx")))
      (capture "sq_plain" (lambda () (run-s (p1 "SELECT t1.a, t2.b FROM t1 JOIN t2 ON t1.id = t2.id"))))
      (capture "sq_pja_inner_visible" (lambda () (run-s (mk-sel "t1.a, t2.b" j-pja)))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="sqlite"))
        self.assertEqual(kv["sq_plain"], "OK:a,b|one,uno")
        self.assertEqual(kv["sq_pja_inner_visible"], "OK:a,b|one,uno")


if __name__ == "__main__":
    unittest.main()
