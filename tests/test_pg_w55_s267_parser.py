#!/usr/bin/env python3
"""Wave 55 S267 tests: PG parser high-impact batch + BIT/VARBIT typmods.

Covers:
1. CREATE POLICY / DROP POLICY -> (:create-policy ...) / (:drop-policy ...)
2. COMMENT ON -> (:comment-on obj-kind target comment-text)
3. DROP CAST -> (:drop-cast src-type dst-type if-exists cascade-p)
4. GENERATED {ALWAYS | BY DEFAULT} AS IDENTITY [(seq_opts...)] in col-def
5. CHECK (...) NO INHERIT (col-level & table-level) -> (:no-inherit expr)
6. CREATE INDEX ... ON ONLY -> (:create-index-on-only <stmt-create-index>)
7. FOR {UPDATE|NO KEY UPDATE|SHARE|KEY SHARE} [OF ...] [NOWAIT|SKIP LOCKED]
   -> (:for-lock <stmt> ((strength of-tables wait-policy) ...))
8. S265 BIT/VARBIT/BIT VARYING typmods, signed typmod -> 22023, and
   pg_catalog.bit prefix preservation
9. Real PG 17.12 regress lines from /fast/tmp/wave54.json
10. Flag-off (*pg-enable-next-ast* nil) preserves legacy 0A000s
11. SQLite dialect preserves existing fail-closed behavior
12. Invalid syntax raises sql-syntax-error (42601)
"""

from __future__ import annotations

import json
import os
import re
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")
WAVE54_JSON = "/fast/tmp/wave54.json"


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


class TestW55S267Parser(unittest.TestCase):
    def test_create_and_drop_policy(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; 1. Default permissive/all/no roles
  (let ((st (parse-sql "CREATE POLICY p_default ON s.t1")))
    (assert-equal (first st) :create-policy "tag")
    (assert-equal (length st) 8 "arity")
    (assert-equal (nth 1 st) "p_default" "name")
    (assert-equal (nth 2 st) "s.t1" "table")
    (assert-equal (nth 3 st) t "default permissive")
    (assert-equal (nth 4 st) :all "default cmd")
    (assert-equal (nth 5 st) nil "default roles")
    (assert-equal (nth 6 st) nil "default using")
    (assert-equal (nth 7 st) nil "default with-check"))

  ;; 2. AS PERMISSIVE FOR SELECT USING (true)
  (let ((st (parse-sql "CREATE POLICY seeall ON range_parted AS PERMISSIVE FOR SELECT USING (true)")))
    (assert-equal (first st) :create-policy "seeall tag")
    (assert-equal (nth 3 st) t "permissive t")
    (assert-equal (nth 4 st) :select "cmd select")
    (assert-true (not (null (nth 6 st))) "using present")
    (assert-equal (nth 7 st) nil "with-check nil"))

  ;; 3. AS RESTRICTIVE FOR UPDATE TO roles USING (...) WITH CHECK (...)
  (let ((st (parse-sql "CREATE POLICY p_upd ON t AS RESTRICTIVE FOR UPDATE TO alice, PUBLIC, CURRENT_USER, GROUP devs USING (a > 0) WITH CHECK (c % 2 = 0)")))
    (assert-equal (nth 3 st) nil "restrictive nil")
    (assert-equal (nth 4 st) :update "cmd update")
    (assert-equal (nth 5 st) '("alice" "public" "current_user" "devs") "roles")
    (assert-true (not (null (nth 6 st))) "using present")
    (assert-true (not (null (nth 7 st))) "with-check present"))

  ;; 4. FOR INSERT / FOR DELETE / FOR ALL
  (assert-equal (nth 4 (parse-sql "CREATE POLICY p_ins ON t FOR INSERT WITH CHECK (true)")) :insert "insert")
  (assert-equal (nth 4 (parse-sql "CREATE POLICY p_del ON t FOR DELETE USING (true)")) :delete "delete")
  (assert-equal (nth 4 (parse-sql "CREATE POLICY p_all ON t FOR ALL USING (true)")) :all "all")

  ;; 5. Subplan and row cast from wave54 update.sql
  (let ((st (parse-sql "CREATE POLICY policy_range_parted_subplan on range_parted AS RESTRICTIVE for UPDATE USING (true) WITH CHECK ((SELECT range_parted.c <= c1 FROM mintab))")))
    (assert-equal (nth 1 st) "policy_range_parted_subplan" "subplan name")
    (assert-true (not (null (nth 7 st))) "subplan check"))
  (let ((st (parse-sql "CREATE POLICY policy_range_parted_wholerow on range_parted AS RESTRICTIVE for UPDATE USING (true) WITH CHECK (range_parted = row('b', 10, 112, 1, NULL)::range_parted)")))
    (assert-equal (nth 1 st) "policy_range_parted_wholerow" "wholerow name")
    (assert-true (not (null (nth 7 st))) "wholerow check"))

  ;; 6. DROP POLICY
  (assert-equal (parse-sql "DROP POLICY policy_range_parted ON range_parted")
                '(:drop-policy "policy_range_parted" "range_parted" nil)
                "drop policy basic")
  (assert-equal (parse-sql "DROP POLICY IF EXISTS p1 ON s.t1 CASCADE")
                '(:drop-policy "p1" "s.t1" t)
                "drop policy if exists cascade")
  (assert-equal (parse-sql "DROP POLICY p1 ON t1 RESTRICT")
                '(:drop-policy "p1" "t1" nil)
                "drop policy restrict")

  (format t "POLICY_OK~%"))
'''
        self.assertIn("POLICY_OK", _run_lisp(expr))

    def test_comment_on(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  (assert-equal (parse-sql "COMMENT ON CONSTRAINT the_constraint ON constraint_comments_tbl IS 'yes, the comment'")
                '(:comment-on :constraint "the_constraint ON constraint_comments_tbl" "yes, the comment")
                "constraint on tbl")
  (assert-equal (parse-sql "COMMENT ON CONSTRAINT the_constraint ON DOMAIN constraint_comments_dom IS 'yes, another comment'")
                '(:comment-on :constraint "the_constraint ON DOMAIN constraint_comments_dom" "yes, another comment")
                "constraint on domain")
  (assert-equal (parse-sql "COMMENT ON CONSTRAINT constrname ON FKTABLE IS NULL")
                '(:comment-on :constraint "constrname ON FKTABLE" nil)
                "is null")
  (assert-equal (parse-sql "COMMENT ON TABLE s.t IS 'tbl comment'")
                '(:comment-on :table "s.t" "tbl comment")
                "table")
  (assert-equal (parse-sql "COMMENT ON COLUMN s.t.c IS 'col comment'")
                '(:comment-on :column "s.t.c" "col comment")
                "column")
  (assert-equal (parse-sql "COMMENT ON INDEX s.idx IS 'idx'")
                '(:comment-on :index "s.idx" "idx")
                "index")
  (assert-equal (parse-sql "COMMENT ON FUNCTION pkg.fn(int, text) IS 'fn'")
                '(:comment-on :function "pkg.fn(int, text)" "fn")
                "function")
  (assert-equal (parse-sql "COMMENT ON MATERIALIZED VIEW mv IS 'mv'")
                '(:comment-on :materialized-view "mv" "mv")
                "mat view")
  (assert-equal (parse-sql "COMMENT ON OPERATOR CLASS my_op USING btree IS 'opc'")
                '(:comment-on :operator-class "my_op USING btree" "opc")
                "opclass")
  (assert-equal (parse-sql "COMMENT ON TEXT SEARCH CONFIGURATION cfg IS 'tsc'")
                '(:comment-on :text-search-configuration "cfg" "tsc")
                "ts config")
  (assert-equal (parse-sql "COMMENT ON CAST (int4 AS text) IS 'cast comment'")
                '(:comment-on :cast "(int4 AS text)" "cast comment")
                "cast with parens")
  (format t "COMMENT_OK~%"))
'''
        self.assertIn("COMMENT_OK", _run_lisp(expr))

    def test_drop_cast(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  (assert-equal (parse-sql "DROP CAST (fk_acl_enum AS int4)")
                '(:drop-cast "fk_acl_enum" "int4" nil nil)
                "drop cast basic")
  (assert-equal (parse-sql "DROP CAST (fk_err_vch AS int)")
                '(:drop-cast "fk_err_vch" "int" nil nil)
                "drop cast int")
  (assert-equal (parse-sql "DROP CAST IF EXISTS (varchar(10) AS double precision) CASCADE")
                '(:drop-cast "varchar(10)" "double precision" t t)
                "drop cast if exists cascade")
  (assert-equal (parse-sql "DROP CAST (s.a AS s.b) RESTRICT")
                '(:drop-cast "s.a" "s.b" nil nil)
                "drop cast restrict")
  (format t "DROP_CAST_OK~%"))
'''
        self.assertIn("DROP_CAST_OK", _run_lisp(expr))

    def test_generated_identity_and_seq_opts(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; 1. GENERATED ALWAYS AS IDENTITY
  (let* ((st (parse-sql "CREATE TEMP TABLE id_alw1 (i int GENERATED ALWAYS AS IDENTITY)"))
         (cd (first (stmt-create-table-columns st))))
    (assert-true (stmt-create-table-p st) "create table ast")
    (assert-equal (col-def-name cd) "i" "col name")
    (assert-equal (col-def-not-null cd) t "identity implies not null")
    (assert-equal (col-def-generated-expr cd) '(:identity :always nil) "always identity")
    (assert-equal (col-def-generated-text cd) "GENERATED ALWAYS AS IDENTITY" "gen text")
    (assert-equal (col-def-generated-stored-p cd) nil "stored-p nil"))

  ;; 2. GENERATED BY DEFAULT AS IDENTITY (seq opts)
  (let* ((st (parse-sql "CREATE TABLE id_def (i bigint GENERATED BY DEFAULT AS IDENTITY (START WITH 10 INCREMENT BY 2 MAXVALUE 100 NO CYCLE CACHE 5))"))
         (cd (first (stmt-create-table-columns st))))
    (assert-equal (col-def-not-null cd) t "by-default not null")
    (assert-equal (col-def-generated-expr cd)
                  '(:identity :by-default ((:start . 10) (:increment . 2) (:maxvalue . 100) (:cycle . nil) (:cache . 5)))
                  "by-default with seq opts")
    (assert-equal (col-def-generated-stored-p cd) nil "stored-p nil"))

  ;; 3. Regular GENERATED ALWAYS AS (expr) STORED still works unchanged
  (let* ((st (parse-sql "CREATE TABLE gen_t (a int, b int GENERATED ALWAYS AS (a * 2) STORED)"))
         (cd (second (stmt-create-table-columns st))))
    (assert-true (binary-expr-p (col-def-generated-expr cd)) "gen expr still binary-expr")
    (assert-equal (col-def-generated-stored-p cd) t "stored still t"))

  ;; 4. CREATE SEQUENCE regression check (still plist)
  (when (fboundp 'asql.sql::stmt-create-sequence-options)
    (let ((seq (parse-sql "CREATE SEQUENCE s1 START WITH 5 INCREMENT BY 2 NO CYCLE")))
      (assert-equal (funcall 'asql.sql::stmt-create-sequence-options seq)
                    '(:start 5 :increment 2 :cycle nil)
                    "create sequence plist preserved")))

  (format t "IDENTITY_OK~%"))
'''
        self.assertIn("IDENTITY_OK", _run_lisp(expr))

    def test_check_no_inherit_and_index_on_only(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; 1. Column-level CHECK (...) NO INHERIT
  (let* ((st (parse-sql "CREATE TABLE ATACC1 (TEST INT CHECK (TEST > 0) NO INHERIT)"))
         (cd (first (stmt-create-table-columns st)))
         (chk (first (col-def-checks cd))))
    (assert-equal (first chk) :no-inherit "col no-inherit tag")
    (assert-true (binary-expr-p (second chk)) "col inner expr"))

  ;; 2. Plain CHECK (...) unchanged
  (let* ((st (parse-sql "CREATE TABLE t_plain (a int CHECK (a > 0), CHECK (a < 10))"))
         (cd (first (stmt-create-table-columns st))))
    (assert-true (binary-expr-p (first (col-def-checks cd))) "plain col check")
    (assert-true (binary-expr-p (first (stmt-create-table-checks st))) "plain table check"))

  ;; 3. Mixed column CHECK + table CHECK NO INHERIT
  (let* ((st (parse-sql "CREATE TABLE ATACC1 (TEST INT, TEST2 INT CHECK (TEST > 0), CHECK (TEST2 > 10) NO INHERIT)"))
         (cd2 (second (stmt-create-table-columns st)))
         (tchk (first (stmt-create-table-checks st))))
    (assert-true (binary-expr-p (first (col-def-checks cd2))) "cd2 plain check")
    (assert-equal (first tchk) :no-inherit "table no-inherit tag")
    (assert-true (binary-expr-p (second tchk)) "table inner expr"))

  ;; 4. CREATE INDEX ON ONLY (named and unnamed)
  (let ((st (parse-sql "CREATE UNIQUE INDEX t_a_idx ON ONLY t (a)")))
    (assert-equal (first st) :create-index-on-only "on-only tag")
    (let ((inner (second st)))
      (assert-true (stmt-create-index-p inner) "inner stmt-create-index")
      (assert-equal (stmt-create-index-name inner) "t_a_idx" "idx name")
      (assert-equal (stmt-create-index-table inner) "t" "idx table")
      (assert-equal (stmt-create-index-unique inner) t "idx unique")
      (assert-equal (stmt-create-index-columns inner) '("a") "idx cols")))
  (let ((st (parse-sql "create unique index on only parted_conflict_1 (a)")))
    (assert-equal (first st) :create-index-on-only "unnamed on-only tag")
    (let ((inner (second st)))
      (assert-true (stmt-create-index-p inner) "unnamed inner")
      (assert-equal (stmt-create-index-table inner) "parted_conflict_1" "unnamed table")
      (assert-true (stringp (stmt-create-index-name inner)) "generated name")))

  ;; 5. Plain CREATE INDEX unchanged
  (let ((st (parse-sql "CREATE INDEX plain_idx ON t (a)")))
    (assert-true (stmt-create-index-p st) "plain index not wrapped"))

  (format t "NOINH_ONONLY_OK~%"))
'''
        self.assertIn("NOINH_ONONLY_OK", _run_lisp(expr))

    def test_for_locking_clauses(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; 1. Basic FOR UPDATE
  (let ((st (parse-sql "SELECT unique2 FROM onek2 WHERE unique2 = 11 FOR UPDATE")))
    (assert-equal (first st) :for-lock "for-lock tag")
    (assert-true (stmt-select-p (second st)) "inner select")
    (assert-equal (third st) '((:update nil nil)) "update clause"))

  ;; 2. FOR UPDATE OF table
  (let ((st (parse-sql "select t1.*, t2.*, unnamed_join.* from t1 join t2 on (t1.a = t2.a), t3 as unnamed_join for update of unnamed_join")))
    (assert-equal (third st) '((:update ("unnamed_join") nil)) "update of"))

  ;; 3. All strengths, multi-OF, NOWAIT, SKIP LOCKED, multiple clauses
  (let ((st (parse-sql "SELECT * FROM t1, t2 FOR NO KEY UPDATE OF t1 NOWAIT FOR KEY SHARE OF t2 SKIP LOCKED")))
    (assert-equal (third st)
                  '((:no-key-update ("t1") :nowait)
                    (:key-share ("t2") :skip-locked))
                  "multi locking"))
  (assert-equal (third (parse-sql "SELECT * FROM t1 FOR SHARE OF t1, t2 NOWAIT"))
                '((:share ("t1" "t2") :nowait))
                "share of list nowait")

  ;; 4. Inside WITH / EXPLAIN / CREATE VIEW / subquery
  (let ((st (parse-sql "WITH x AS (SELECT * FROM subselect_tbl) SELECT * FROM x FOR UPDATE")))
    (assert-true (stmt-with-p st) "with outer")
    (assert-equal (first (stmt-with-query st)) :for-lock "with inner for-lock"))
  (let ((st (parse-sql "EXPLAIN (costs off) SELECT * FROM t FOR UPDATE")))
    (assert-true (stmt-explain-p st) "explain outer")
    (assert-equal (first (stmt-explain-inner st)) :for-lock "explain inner for-lock"))
  (let ((st (parse-sql "CREATE VIEW v AS SELECT * FROM t1, t2 AS u FOR UPDATE OF u")))
    (assert-true (stmt-create-view-p st) "view outer")
    (assert-true (search "FOR UPDATE OF u" (stmt-create-view-query-text st) :test #'char-equal)
                 "view query-text preserves FOR UPDATE OF u"))
  (let ((st (parse-sql "SELECT * FROM (SELECT f1 FROM subselect_tbl FOR UPDATE) ss")))
    (assert-true (stmt-select-p st) "outer select")
    (let ((from (stmt-select-from st)))
      (assert-true (subquery-ref-p from) "subquery ref")
      (assert-equal (first (subquery-ref-query from)) :for-lock "subquery for-lock")))

  (format t "FORLOCK_OK~%"))
'''
        self.assertIn("FORLOCK_OK", _run_lisp(expr))

    def test_bit_varbit_typmods_and_pg_catalog_prefix(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (cast-ty (sql)
           (cast-expr-type (select-item-expr (first (stmt-select-columns (parse-sql sql)))))))
  (assert-equal (cast-ty "SELECT '101'::bit") "BIT" "bare bit")
  (assert-equal (cast-ty "SELECT '101'::bit(3)") "BIT(3)" "bit(3)")
  (assert-equal (cast-ty "SELECT '101'::bit(-1)") "BIT(-1)" "bit(-1)")
  (assert-equal (cast-ty "SELECT '101'::varbit") "VARBIT" "bare varbit")
  (assert-equal (cast-ty "SELECT '101'::varbit(5)") "VARBIT(5)" "varbit(5)")
  (assert-equal (cast-ty "SELECT '101'::varbit(-2)") "VARBIT(-2)" "varbit(-2)")
  (assert-equal (cast-ty "SELECT '101'::bit varying") "BIT VARYING" "bit varying")
  (assert-equal (cast-ty "SELECT '101'::bit varying(4)") "BIT VARYING(4)" "bit varying(4)")
  (assert-equal (cast-ty "SELECT '101'::bit varying(-3)") "BIT VARYING(-3)" "bit varying(-3)")
  (assert-equal (cast-ty "SELECT '101'::pg_catalog.bit") "pg_catalog.BIT" "pg_catalog.bit")
  (assert-equal (cast-ty "SELECT '101'::pg_catalog.bit(3)") "pg_catalog.BIT(3)" "pg_catalog.bit(3)")
  (assert-equal (cast-ty "SELECT '101'::pg_catalog.bit(-1)") "pg_catalog.BIT(-1)" "pg_catalog.bit(-1)")
  (assert-equal (cast-expr-type (first (func-expr-args (select-item-expr (first (stmt-select-columns (parse-sql "SELECT ARRAY['10'::bit(2)]")))))))
                "BIT(2)" "elem bit(2)")
  (assert-equal (cast-ty "SELECT NULL::pg_catalog.bit(4)[]") "pg_catalog.BIT(4)[]" "pg_catalog.bit(4)[]")

  ;; End-to-end execution: bit(5) / bit varying(4) / pg_catalog.bit(3) succeed, bit(-1) hits 22023 (not 42601)
  (let* ((db (asql.exec:open-db ":memory:"))
         (r1 (asql.exec:execute-sql db "SELECT '101'::bit(5), '101010'::bit varying(4), '1011'::pg_catalog.bit(3)"))
         (row (first (asql.exec:result-rows r1))))
    (assert-equal (elt row 0) "10100" "exec bit(5)")
    (assert-equal (elt row 1) "1010" "exec bit varying(4)")
    (assert-equal (elt row 2) "101" "exec pg_catalog.bit(3)")
    (dolist (bad-sql '("SELECT '1'::bit(-1)"
                       "SELECT '1'::varbit(-2)"
                       "SELECT '1'::bit varying(-3)"
                       "SELECT '1'::pg_catalog.bit(-1)"))
      (let ((code nil))
        (handler-case (asql.exec:execute-sql db bad-sql)
          (asql.util:sql-runtime-error (e)
            (setq code (asql.util:asql-error-code e))))
        (assert-equal code "22023" (format nil "22023 for ~A" bad-sql))))
    (asql.exec:close-db db))
  (format t "BIT_TYPMOD_OK~%"))
'''
        self.assertIn("BIT_TYPMOD_OK", _run_lisp(expr))

    def test_wave54_regress_lines_parse(self) -> None:
        if not os.path.exists(WAVE54_JSON):
            self.skipTest(f"{WAVE54_JSON} not present")
        with open(WAVE54_JSON) as f:
            data = json.load(f)

        target_msgs = {
            "CREATE POLICY is not supported",
            "DROP POLICY is not supported",
            "COMMENT ON is not supported",
            "DROP CAST is not supported",
            "GENERATED AS IDENTITY columns are not supported",
            "CHECK ... NO INHERIT is not supported",
            "CREATE INDEX ON ONLY is not supported",
            "FOR UPDATE/SHARE locking clauses are not supported",
        }
        cases = []
        for s in data["suites"]:
            suite = s["suite"]
            for d in s.get("divergences", []):
                art = d.get("art") or {}
                if art.get("sqlstate") == "0A000" and art.get("error_message") in target_msgs:
                    cases.append((f"{suite}:L{d['line']}", art["error_message"], d["sql"]))

        self.assertGreaterEqual(len(cases), 25, f"expected >=25 target wave54 0A000s, got {len(cases)}")
        forms = []
        for label, msg, sql in cases:
            esc = _lisp_escape(sql)
            forms.append(
                f'(let ((st (parse-sql "{esc}"))) '
                f'(unless st (error "NIL-AST for {label}")) '
                f'(incf ok-count))'
            )
        expr = (
            '(let ((ok-count 0))\n'
            + "\n".join(forms)
            + '\n(format t "WAVE54_PARSED=~D~%" ok-count))'
        )
        out = _run_lisp(expr)
        self.assertIn(f"WAVE54_PARSED={len(cases)}", out)

    def test_flag_off_and_sqlite_fail_closed(self) -> None:
        stmts = [
            ("CREATE POLICY p1 ON t FOR SELECT USING (true)", "42601"),
            ("DROP POLICY p1 ON t", "42601"),
            ("COMMENT ON TABLE t IS 'note'", "42601"),
            ("DROP CAST (int4 AS text)", "42601"),
            ("CREATE TABLE id_t (i int GENERATED ALWAYS AS IDENTITY)", "42601"),
            ("CREATE TABLE id_d (i int GENERATED BY DEFAULT AS IDENTITY)", "42601"),
            ("CREATE TABLE c_ni (a int CHECK (a > 0) NO INHERIT)", None),
            ("CREATE TABLE t_ni (a int, CHECK (a > 0) NO INHERIT)", None),
            ("CREATE INDEX idx_o ON ONLY t (a)", None),
            ("SELECT * FROM t FOR UPDATE", "42601"),
        ]
        # Flag-off PG mode: all 10 raise 0A000
        pg_forms = []
        for sql, _sq in stmts:
            esc = _lisp_escape(sql)
            pg_forms.append(
                f'(handler-case (progn (parse-sql "{esc}") '
                f'(error "EXPECTED-0A000 flag-off for ~A" "{esc}")) '
                f'(sql-unsupported-error (e) '
                f'(unless (string= (asql-error-code e) "0A000") '
                f'(error "BAD-CODE flag-off ~S for ~A" (asql-error-code e) "{esc}"))))'
            )
        pg_expr = '(let ((*pg-enable-next-ast* nil))\n' + "\n".join(pg_forms) + '\n(format t "FLAG_OFF_OK~%"))'
        self.assertIn("FLAG_OFF_OK", _run_lisp(pg_expr, dialect="pg"))

        # SQLite mode: PG-only statements fail closed as before
        sq_forms = []
        for sql, sq_err in stmts:
            if sq_err is None:
                continue
            esc = _lisp_escape(sql)
            cond = "sql-unsupported-error" if sq_err == "0A000" else "sql-syntax-error"
            sq_forms.append(
                f'(handler-case (progn (parse-sql "{esc}") '
                f'(error "EXPECTED-{sq_err} sqlite for ~A" "{esc}")) '
                f'({cond} (e) '
                f'(unless (string= (asql-error-code e) "{sq_err}") '
                f'(error "BAD-CODE sqlite ~S for ~A" (asql-error-code e) "{esc}"))))'
            )
        sq_expr = "(progn\n" + "\n".join(sq_forms) + '\n(format t "SQLITE_OK~%"))'
        self.assertIn("SQLITE_OK", _run_lisp(sq_expr, dialect="sqlite"))

    def test_invalid_syntax_42601(self) -> None:
        bad = [
            "CREATE OR REPLACE POLICY p ON t",
            "CREATE TEMP POLICY p ON t",
            "CREATE UNIQUE POLICY p ON t",
            "CREATE POLICY p t",
            "CREATE POLICY p ON t AS BOGUS",
            "CREATE POLICY p ON t FOR BOGUS",
            "CREATE POLICY p ON t USING true",
            "CREATE POLICY p ON t WITH BOGUS (true)",
            "DROP POLICY p",
            "DROP POLICY p ON",
            "DROP POLICY IF p ON t",
            "COMMENT ON BOGUS t IS 'x'",
            "COMMENT ON TABLE IS 'x'",
            "COMMENT ON TABLE t",
            "COMMENT ON TABLE t IS 123",
            "COMMENT ON FOREIGN BOGUS t IS 'x'",
            "DROP CAST (int4 text)",
            "DROP CAST int4 AS text",
            "DROP CAST IF (int4 AS text)",
            "SELECT * FROM t FOR NO KEY SHARE",
            "SELECT * FROM t FOR KEY UPDATE",
            "SELECT * FROM t FOR UPDATE OF",
            "SELECT * FROM t FOR UPDATE SKIP",
            "SELECT '1'::char(-1)",
            "SELECT '1'::int(-1)",
        ]
        forms = []
        for sql in bad:
            esc = _lisp_escape(sql)
            forms.append(
                f'(handler-case (progn (parse-sql "{esc}") '
                f'(error "EXPECTED-42601 for ~A" "{esc}")) '
                f'(sql-syntax-error (e) '
                f'(unless (string= (asql-error-code e) "42601") '
                f'(error "BAD-CODE ~S for ~A" (asql-error-code e) "{esc}"))))'
            )
        expr = "(progn\n" + "\n".join(forms) + f'\n(format t "BAD_OK=~D~%" {len(bad)}))'
        out = _run_lisp(expr)
        self.assertIn(f"BAD_OK={len(bad)}", out)


if __name__ == "__main__":
    unittest.main()
