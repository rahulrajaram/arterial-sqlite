#!/usr/bin/env python3
"""Wave 54 S263 tests: PG GRANT/REVOKE, AGGREGATE, RULE, CAST parser.

Covers:
1. GRANT / REVOKE into stmt-grant / stmt-revoke (ALL [PRIVILEGES], column lists,
   all object kinds including ALL TABLES IN SCHEMA and FUNCTION signatures,
   grantees incl. PUBLIC/CURRENT_USER/CURRENT_ROLE/SESSION_USER/GROUP,
   WITH GRANT OPTION, GRANT OPTION FOR, CASCADE/RESTRICT)
2. CREATE [OR REPLACE] AGGREGATE into stmt-create-aggregate (regular, (), (*),
   ordered-set ORDER BY with/without direct args, function-signature option
   values, string/int/negative-int/float/operator/flag options, STYPE multi-word)
3. CREATE [OR REPLACE] RULE into stmt-create-rule (events, WHERE, DO/ALSO/INSTEAD,
   NOTHING, single action, multi-action parens with/without trailing semi,
   WITH data-modifying CTE action, NOTIFY action with/without payload)
4. DROP RULE [IF EXISTS] name ON [schema.]table [CASCADE|RESTRICT] into stmt-drop-rule
5. CREATE CAST into stmt-create-cast (WITH FUNCTION, WITHOUT FUNCTION, WITH INOUT,
   explicit/assignment/implicit contexts)
6. All 50 real PG 17.12 regress SQL statements from /fast/tmp/wave53.json
   (49 parse cleanly to expected AST; with:L1731 raises 42601 matching PG)
7. Flag-off (*pg-enable-next-ast* nil) preserves legacy 0A000s
8. SQLite dialect keeps existing fail-closed behavior (42601 / 0A000)
9. Invalid syntax raises sql-syntax-error (42601)
"""

from __future__ import annotations

import json
import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")
WAVE53_JSON = "/fast/tmp/wave53.json"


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


class TestW54S263Parser(unittest.TestCase):
    def test_grant_and_revoke_ast(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; 1. GRANT ALL ON t1, t2 TO r1
  (let ((st (parse-sql "GRANT ALL ON range_parted, mintab TO regress_range_parted_user")))
    (assert-true (stmt-grant-p st) "stmt-grant-p")
    (assert-true (stmt-node-p st) "stmt-node-p grant")
    (assert-equal (stmt-grant-privileges st) '(:all) "grant all privs")
    (assert-equal (stmt-grant-obj-kind st) :table "grant default table")
    (assert-equal (stmt-grant-objects st) '("range_parted" "mintab") "grant objs")
    (assert-equal (stmt-grant-grantees st) '("regress_range_parted_user") "grant grantees")
    (assert-equal (stmt-grant-with-grant-option st) nil "grant opt nil"))

  ;; 2. GRANT ALL PRIVILEGES + WITH GRANT OPTION + schema-qualified table
  (let ((st (parse-sql "GRANT ALL PRIVILEGES ON TABLE s1.t1 TO alice, PUBLIC WITH GRANT OPTION")))
    (assert-equal (stmt-grant-privileges st) '(:all) "all privileges")
    (assert-equal (stmt-grant-obj-kind st) :table "explicit table")
    (assert-equal (stmt-grant-objects st) '("s1.t1") "qual table")
    (assert-equal (stmt-grant-grantees st) '("alice" "public") "grantees with public")
    (assert-equal (stmt-grant-with-grant-option st) t "with grant option"))

  ;; 3. Column-level privileges + pseudo-roles
  (let ((st (parse-sql "GRANT SELECT, UPDATE (a, b), INSERT (c) ON t TO CURRENT_USER, CURRENT_ROLE, SESSION_USER")))
    (assert-equal (stmt-grant-privileges st) '(:select (:update "a" "b") (:insert "c")) "col privs")
    (assert-equal (stmt-grant-grantees st) '("current_user" "current_role" "session_user") "pseudo roles"))

  ;; 4. Object kinds
  (let ((st (parse-sql "GRANT USAGE ON SEQUENCE s.seq1 TO bob")))
    (assert-equal (stmt-grant-obj-kind st) :sequence "seq kind")
    (assert-equal (stmt-grant-objects st) '("s.seq1") "seq obj"))
  (let ((st (parse-sql "GRANT EXECUTE ON FUNCTION pkg.fn(int4, numeric(10, 2)) TO GROUP devs")))
    (assert-equal (stmt-grant-obj-kind st) :function "fn kind")
    (assert-equal (stmt-grant-objects st) '("pkg.fn(int4, numeric(10, 2))") "fn sig")
    (assert-equal (stmt-grant-grantees st) '("devs") "group prefix"))
  (let ((st (parse-sql "GRANT USAGE, CREATE ON SCHEMA s1, s2 TO r1")))
    (assert-equal (stmt-grant-obj-kind st) :schema "schema kind")
    (assert-equal (stmt-grant-privileges st) '(:usage :create) "schema privs")
    (assert-equal (stmt-grant-objects st) '("s1" "s2") "schema objs"))
  (let ((st (parse-sql "GRANT CONNECT, TEMP ON DATABASE mydb TO r1")))
    (assert-equal (stmt-grant-obj-kind st) :database "db kind")
    (assert-equal (stmt-grant-privileges st) '(:connect :temporary) "temp->temporary"))
  (let ((st (parse-sql "GRANT USAGE ON TYPE s.my_type TO r1")))
    (assert-equal (stmt-grant-obj-kind st) :type "type kind"))
  (let ((st (parse-sql "GRANT USAGE ON DOMAIN s.my_dom TO r1")))
    (assert-equal (stmt-grant-obj-kind st) :domain "domain kind"))
  (let ((st (parse-sql "GRANT SELECT ON ALL TABLES IN SCHEMA s1, s2 TO r1")))
    (assert-equal (stmt-grant-obj-kind st) :all-tables-in-schema "all tables in schema")
    (assert-equal (stmt-grant-objects st) '("s1" "s2") "schemas"))
  (let ((st (parse-sql "GRANT USAGE ON ALL SEQUENCES IN SCHEMA s1 TO r1")))
    (assert-equal (stmt-grant-obj-kind st) :all-sequences-in-schema "all seqs in schema"))
  (let ((st (parse-sql "GRANT EXECUTE ON ALL FUNCTIONS IN SCHEMA s1 TO r1")))
    (assert-equal (stmt-grant-obj-kind st) :all-functions-in-schema "all fns in schema"))
  (let ((st (parse-sql "GRANT SET, ALTER SYSTEM, MAINTAIN ON TABLE t TO r1")))
    (assert-equal (stmt-grant-privileges st) '(:set :alter-system :maintain) "extra privs"))

  ;; 5. REVOKE variants
  (let ((st (parse-sql "REVOKE EXECUTE ON FUNCTION fk_acl_enum_to_int4(fk_acl_enum) FROM PUBLIC")))
    (assert-true (stmt-revoke-p st) "stmt-revoke-p")
    (assert-true (stmt-node-p st) "stmt-node-p revoke")
    (assert-equal (stmt-revoke-privileges st) '(:execute) "revoke execute")
    (assert-equal (stmt-revoke-obj-kind st) :function "revoke fn kind")
    (assert-equal (stmt-revoke-objects st) '("fk_acl_enum_to_int4(fk_acl_enum)") "revoke fn sig")
    (assert-equal (stmt-revoke-grantees st) '("public") "revoke public")
    (assert-equal (stmt-revoke-grant-option-for st) nil "grant-option-for nil")
    (assert-equal (stmt-revoke-cascade-p st) nil "cascade-p nil"))

  (let ((st (parse-sql "REVOKE GRANT OPTION FOR SELECT, UPDATE (a) ON TABLE t FROM r1, r2 CASCADE")))
    (assert-equal (stmt-revoke-grant-option-for st) t "grant-option-for t")
    (assert-equal (stmt-revoke-privileges st) '(:select (:update "a")) "revoke col priv")
    (assert-equal (stmt-revoke-grantees st) '("r1" "r2") "revoke grantees")
    (assert-equal (stmt-revoke-cascade-p st) t "revoke cascade t"))

  (let ((st (parse-sql "REVOKE ALL PRIVILEGES ON t FROM r1 RESTRICT")))
    (assert-equal (stmt-revoke-privileges st) '(:all) "revoke all")
    (assert-equal (stmt-revoke-cascade-p st) nil "revoke restrict nil"))

  (format t "GRANT_REVOKE_OK~%"))
'''
        out = _run_lisp(expr)
        self.assertIn("GRANT_REVOKE_OK", out)

    def test_create_aggregate_ast(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; 1. Basic aggregate
  (let ((st (parse-sql "create aggregate my_avg(int4) ( stype = avg_state, sfunc = avg_transfn, finalfunc = avg_finalfn )")))
    (assert-true (stmt-create-aggregate-p st) "stmt-create-aggregate-p")
    (assert-true (stmt-node-p st) "stmt-node-p agg")
    (assert-equal (stmt-create-aggregate-name st) "my_avg" "agg name")
    (assert-equal (stmt-create-aggregate-or-replace st) nil "or-replace nil")
    (assert-equal (stmt-create-aggregate-args st)
                  '((:mode nil :name nil :type "int4" :default nil)) "agg args")
    (assert-equal (stmt-create-aggregate-options st)
                  '((:stype . "avg_state") (:sfunc . "avg_transfn") (:finalfunc . "avg_finalfn"))
                  "agg options"))

  ;; 2. Function signature, INITCOND, PARALLEL, OR REPLACE, schema-qual
  (let ((st (parse-sql "CREATE OR REPLACE AGGREGATE s.balk(int4) ( SFUNC = balkifnull(int8, int4), STYPE = int8, PARALLEL = SAFE, INITCOND = '0', SSPACE = 128, FINALFUNC_EXTRA )")))
    (assert-equal (stmt-create-aggregate-name st) "s.balk" "qual name")
    (assert-equal (stmt-create-aggregate-or-replace st) t "or-replace t")
    (assert-equal (stmt-create-aggregate-options st)
                  '((:sfunc . "balkifnull(int8, int4)")
                    (:stype . "int8")
                    (:parallel . "SAFE")
                    (:initcond . "0")
                    (:sspace . 128)
                    (:finalfunc-extra . t))
                  "sig + int + flag options"))

  ;; 3. Negative numeric, operator, multi-word STYPE, underscore option key
  (let ((st (parse-sql "CREATE AGGREGATE op_agg(int4) ( STYPE = double precision, SFUNC = f, INITCOND = -1, SORTOP = <, FINALFUNC_MODIFY = READ_ONLY )")))
    (assert-equal (cdr (assoc :stype (stmt-create-aggregate-options st))) "double precision" "multi-word stype")
    (assert-equal (cdr (assoc :initcond (stmt-create-aggregate-options st))) -1 "neg int initcond")
    (assert-equal (cdr (assoc :sortop (stmt-create-aggregate-options st))) "<" "sortop")
    (assert-equal (cdr (assoc :finalfunc-modify (stmt-create-aggregate-options st))) "READ_ONLY" "underscore->hyphen"))

  ;; 4. Zero-arg and star-arg
  (let ((st (parse-sql "CREATE AGGREGATE zero_agg() ( STYPE = int8, SFUNC = f )")))
    (assert-equal (stmt-create-aggregate-args st) nil "zero args"))
  (let ((st (parse-sql "CREATE AGGREGATE star_agg(*) ( STYPE = int8, SFUNC = f )")))
    (assert-equal (stmt-create-aggregate-args st) '(:star) "star arg"))

  ;; 5. Ordered-set aggregates
  (let ((st (parse-sql "CREATE AGGREGATE my_pct(float8 ORDER BY float8) ( STYPE = internal, SFUNC = f, HYPOTHETICAL )")))
    (assert-equal (stmt-create-aggregate-args st)
                  '(:direct ((:mode nil :name nil :type "float8" :default nil))
                    :order-by ((:mode nil :name nil :type "float8" :default nil)))
                  "ordered-set with direct arg")
    (assert-equal (cdr (assoc :hypothetical (stmt-create-aggregate-options st))) t "hypothetical flag"))

  (let ((st (parse-sql "CREATE AGGREGATE my_hyp(ORDER BY anyelement, int4) ( STYPE = internal, SFUNC = f )")))
    (assert-equal (stmt-create-aggregate-args st)
                  '(:direct nil
                    :order-by ((:mode nil :name nil :type "anyelement" :default nil)
                               (:mode nil :name nil :type "int4" :default nil)))
                  "ordered-set without direct args"))

  (let ((st (parse-sql "CREATE AGGREGATE my_named(x int4, y text ORDER BY z float8) ( STYPE = internal, SFUNC = f )")))
    (assert-equal (stmt-create-aggregate-args st)
                  '(:direct ((:mode nil :name "x" :type "int4" :default nil)
                             (:mode nil :name "y" :type "text" :default nil))
                    :order-by ((:mode nil :name "z" :type "float8" :default nil)))
                  "ordered-set named args"))

  (format t "AGGREGATE_OK~%"))
'''
        out = _run_lisp(expr)
        self.assertIn("AGGREGATE_OK", out)

    def test_create_and_drop_rule_ast(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; 1. DO NOTHING + OR REPLACE
  (let ((st (parse-sql "CREATE OR REPLACE RULE y_rule AS ON INSERT TO s.y DO INSTEAD NOTHING")))
    (assert-true (stmt-create-rule-p st) "stmt-create-rule-p")
    (assert-true (stmt-node-p st) "stmt-node-p rule")
    (assert-equal (stmt-create-rule-name st) "y_rule" "rule name")
    (assert-equal (stmt-create-rule-table st) "s.y" "rule table")
    (assert-equal (stmt-create-rule-event st) :insert "rule event")
    (assert-equal (stmt-create-rule-where-expr st) nil "where nil")
    (assert-equal (stmt-create-rule-instead-p st) t "instead t")
    (assert-equal (stmt-create-rule-actions st) nil "nothing actions")
    (assert-equal (stmt-create-rule-or-replace st) t "or-replace t"))

  ;; 2. DO (default ALSO) + WHERE + single action
  (let ((st (parse-sql "create rule r1 as on delete to t1 where old.a > 0 do delete from t2 where t2.b = old.a")))
    (assert-equal (stmt-create-rule-event st) :delete "delete event")
    (assert-true (not (null (stmt-create-rule-where-expr st))) "where present")
    (assert-equal (stmt-create-rule-instead-p st) nil "default also")
    (assert-equal (stmt-create-rule-or-replace st) nil "or-replace nil")
    (assert-equal (length (stmt-create-rule-actions st)) 1 "1 action")
    (assert-true (stmt-delete-p (first (stmt-create-rule-actions st))) "delete action"))

  ;; 3. DO ALSO NOTIFY with and without payload
  (let ((st (parse-sql "CREATE OR REPLACE RULE y_rule AS ON INSERT TO y DO ALSO NOTIFY foo")))
    (assert-equal (stmt-create-rule-instead-p st) nil "also -> nil")
    (assert-equal (stmt-create-rule-actions st) '((:notify "foo" nil)) "notify action"))
  (let ((st (parse-sql "CREATE RULE r_n AS ON UPDATE TO y DO INSTEAD NOTIFY foo, 'hi'")))
    (assert-equal (stmt-create-rule-event st) :update "update event")
    (assert-equal (stmt-create-rule-actions st) '((:notify "foo" "hi")) "notify payload"))

  ;; 4. Multi-action parenthesized list with and without trailing semicolon
  (let ((st (parse-sql "CREATE RULE r_multi AS ON SELECT TO v DO INSTEAD (SELECT 1; INSERT INTO log VALUES (1);)")))
    (assert-equal (stmt-create-rule-event st) :select "select event")
    (assert-equal (length (stmt-create-rule-actions st)) 2 "2 actions")
    (assert-true (stmt-select-p (first (stmt-create-rule-actions st))) "first select")
    (assert-true (stmt-insert-p (second (stmt-create-rule-actions st))) "second insert"))
  (let ((st (parse-sql "CREATE RULE r_empty AS ON INSERT TO v DO ()")))
    (assert-equal (stmt-create-rule-actions st) nil "empty action list"))

  ;; 5. WITH data-modifying CTE action
  (let ((st (parse-sql "CREATE RULE id_alw3_ins AS ON INSERT TO id_alw3 DO INSTEAD WITH t1 AS (INSERT INTO id_alw1 DEFAULT VALUES RETURNING i) INSERT INTO id_alw2_view DEFAULT VALUES RETURNING i")))
    (assert-equal (length (stmt-create-rule-actions st)) 1 "with dml 1 action")
    (assert-true (stmt-insert-p (first (stmt-create-rule-actions st))) "with insert ast"))

  ;; 6. DROP RULE variants
  (let ((st (parse-sql "DROP RULE y_rule ON y")))
    (assert-true (stmt-drop-rule-p st) "stmt-drop-rule-p")
    (assert-true (stmt-node-p st) "stmt-node-p drop rule")
    (assert-equal (stmt-drop-rule-name st) "y_rule" "drop rule name")
    (assert-equal (stmt-drop-rule-table st) "y" "drop rule table")
    (assert-equal (stmt-drop-rule-if-exists st) nil "if-exists nil")
    (assert-equal (stmt-drop-rule-cascade-p st) nil "cascade nil"))
  (let ((st (parse-sql "DROP RULE IF EXISTS r1 ON s.t1 CASCADE")))
    (assert-equal (stmt-drop-rule-if-exists st) t "if-exists t")
    (assert-equal (stmt-drop-rule-table st) "s.t1" "drop rule qual table")
    (assert-equal (stmt-drop-rule-cascade-p st) t "drop rule cascade t"))
  (let ((st (parse-sql "DROP RULE r1 ON t1 RESTRICT")))
    (assert-equal (stmt-drop-rule-cascade-p st) nil "drop rule restrict nil"))

  (format t "RULE_OK~%"))
'''
        out = _run_lisp(expr)
        self.assertIn("RULE_OK", out)

    def test_create_cast_ast(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; 1. WITHOUT FUNCTION (default :explicit)
  (let ((st (parse-sql "create cast (xfloat8 as float8) without function")))
    (assert-true (stmt-create-cast-p st) "stmt-create-cast-p")
    (assert-true (stmt-node-p st) "stmt-node-p cast")
    (assert-equal (stmt-create-cast-src-type st) "xfloat8" "src")
    (assert-equal (stmt-create-cast-dst-type st) "float8" "dst")
    (assert-equal (stmt-create-cast-func st) nil "func nil")
    (assert-equal (stmt-create-cast-context st) :explicit "explicit")
    (assert-equal (stmt-create-cast-inout-p st) nil "inout nil"))

  ;; 2. WITH FUNCTION + AS IMPLICIT
  (let ((st (parse-sql "CREATE CAST (fk_acl_enum AS int4) WITH FUNCTION fk_acl_enum_to_int4(fk_acl_enum) AS IMPLICIT")))
    (assert-equal (stmt-create-cast-src-type st) "fk_acl_enum" "src2")
    (assert-equal (stmt-create-cast-dst-type st) "int4" "dst2")
    (assert-equal (stmt-create-cast-func st) "fk_acl_enum_to_int4(fk_acl_enum)" "func2")
    (assert-equal (stmt-create-cast-context st) :implicit "implicit")
    (assert-equal (stmt-create-cast-inout-p st) nil "inout2 nil"))

  ;; 3. WITH INOUT + AS ASSIGNMENT + multi-word / qualified
  (let ((st (parse-sql "CREATE CAST (varchar(10) AS double precision) WITH INOUT AS ASSIGNMENT")))
    (assert-equal (stmt-create-cast-src-type st) "varchar(10)" "src3")
    (assert-equal (stmt-create-cast-dst-type st) "double precision" "dst3")
    (assert-equal (stmt-create-cast-func st) nil "func3 nil")
    (assert-equal (stmt-create-cast-context st) :assignment "assignment")
    (assert-equal (stmt-create-cast-inout-p st) t "inout3 t"))

  (let ((st (parse-sql "CREATE CAST (s.a AS s.b) WITH FUNCTION s.conv(s.a, int4)")))
    (assert-equal (stmt-create-cast-func st) "s.conv(s.a, int4)" "qual func")
    (assert-equal (stmt-create-cast-context st) :explicit "default explicit"))

  (format t "CAST_OK~%"))
'''
        out = _run_lisp(expr)
        self.assertIn("CAST_OK", out)

    def test_wave53_pg17_regress_statements(self) -> None:
        if not os.path.exists(WAVE53_JSON):
            self.skipTest(f"{WAVE53_JSON} not present")
        with open(WAVE53_JSON) as f:
            data = json.load(f)
        cases = []
        for s in data["suites"]:
            suite = s["suite"]
            for d in s.get("divergences", []):
                sql = d.get("sql", "")
                sl = sql.lstrip().lower()
                if sl.startswith("create aggregate") or sl.startswith("create or replace aggregate"):
                    kind = "STMT-CREATE-AGGREGATE"
                elif sl.startswith("create rule") or sl.startswith("create or replace rule"):
                    kind = "STMT-CREATE-RULE"
                elif sl.startswith("drop rule"):
                    kind = "STMT-DROP-RULE"
                elif sl.startswith("create cast"):
                    kind = "STMT-CREATE-CAST"
                elif sl.startswith("grant "):
                    kind = "STMT-GRANT"
                elif sl.startswith("revoke "):
                    kind = "STMT-REVOKE"
                else:
                    continue
                pg_state = (d.get("pg") or {}).get("sqlstate")
                cases.append((f"{suite}:L{d.get('line')}", kind, pg_state, sql))
        self.assertGreaterEqual(len(cases), 41, f"expected >=41 wave53 target cases, got {len(cases)}")

        forms = []
        for label, kind, pg_state, sql in cases:
            esc = _lisp_escape(sql)
            if pg_state == "42601":
                forms.append(
                    f'(handler-case (progn (parse-sql "{esc}") '
                    f'(error "EXPECTED-42601 for {label}: ~A" "{esc}")) '
                    f'(sql-syntax-error (e) (declare (ignore e)) (incf ok-count)))'
                )
            else:
                forms.append(
                    f'(let ((st (parse-sql "{esc}"))) '
                    f'(unless (eq (type-of st) \'{kind}) '
                    f'(error "WRONG-AST for {label}: got ~S expected {kind}" (type-of st))) '
                    f'(incf ok-count))'
                )
        expr = f'(let ((ok-count 0))\n' + "\n".join(forms) + f'\n(format t "WAVE53_OK=~D~%" ok-count))'
        out = _run_lisp(expr)
        self.assertIn(f"WAVE53_OK={len(cases)}", out)

    def test_flag_off_and_sqlite_fail_closed(self) -> None:
        stmts = [
            ("GRANT SELECT ON t TO u", "42601", "0A000"),
            ("REVOKE SELECT ON t FROM u", "42601", "0A000"),
            ("CREATE AGGREGATE my_agg(int4) (stype = int4, sfunc = f)", "42601", "42601"),
            ("CREATE RULE r1 AS ON DELETE TO t DO NOTHING", "42601", "42601"),
            ("DROP RULE r1 ON t", "42601", "42601"),
            ("CREATE CAST (int4 AS text) WITHOUT FUNCTION", "42601", "42601"),
        ]
        # Flag-off in PG mode: every single one must stay 0A000
        pg_forms = []
        for sql, _err, _sq_err in stmts:
            esc = _lisp_escape(sql)
            pg_forms.append(
                f'(handler-case (progn (parse-sql "{esc}") '
                f'(error "EXPECTED-0A000 flag-off for ~A" "{esc}")) '
                f'(sql-unsupported-error (e) '
                f'(unless (string= (asql-error-code e) "0A000") '
                f'(error "BAD-CODE flag-off ~S for ~A" (asql-error-code e) "{esc}"))))'
            )
        pg_expr = (
            '(let ((*pg-enable-next-ast* nil))\n'
            + "\n".join(pg_forms)
            + '\n(format t "FLAG_OFF_OK~%"))'
        )
        self.assertIn("FLAG_OFF_OK", _run_lisp(pg_expr, dialect="pg"))

        # SQLite mode: GRANT/REVOKE -> 0A000, CREATE/DROP -> 42601
        sq_forms = []
        for sql, _pg_err, sq_err in stmts:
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
            "GRANT ON t TO u",
            "GRANT BOGUS ON t TO u",
            "GRANT SELECT ON t FROM u",
            "GRANT SELECT ON t TO",
            "GRANT SELECT ON TO u",
            "GRANT SELECT ON ALL BOGUS IN SCHEMA s TO u",
            "GRANT SELECT ON ALL TABLES s TO u",
            "GRANT SELECT ON ALL TABLES IN s TO u",
            "GRANT UPDATE () ON t TO u",
            "GRANT SELECT ON t TO u CASCADE",
            "REVOKE SELECT ON t TO u",
            "REVOKE GRANT OPTION SELECT ON t FROM u",
            "REVOKE SELECT ON t FROM u WITH GRANT OPTION",
            "CREATE AGGREGATE a(int4) ()",
            "CREATE AGGREGATE a(int4) (stype = )",
            "CREATE AGGREGATE a(int4) (stype = int4",
            "CREATE AGGREGATE a(int4) (stype = int4 sfunc = f)",
            "CREATE UNIQUE AGGREGATE a(int4) (stype = int4, sfunc = f)",
            "CREATE TEMP AGGREGATE a(int4) (stype = int4, sfunc = f)",
            "CREATE AGGREGATE a(int4, ) (stype = int4, sfunc = f)",
            "CREATE AGGREGATE a(* ORDER BY int4) (stype = int4, sfunc = f)",
            "CREATE RULE r AS ON BOGUS TO t DO NOTHING",
            "CREATE RULE r AS ON INSERT t DO NOTHING",
            "CREATE RULE r AS ON INSERT TO t",
            "CREATE RULE r AS ON INSERT TO t DO (NOTHING)",
            "CREATE RULE r AS ON INSERT TO t DO (NOTIFY foo",
            "CREATE RULE r AS ON INSERT TO t DO (SELECT 1 SELECT 2)",
            "CREATE RULE r AS ON INSERT TO t DO NOTIFY",
            "CREATE UNIQUE RULE r AS ON INSERT TO t DO NOTHING",
            "CREATE TEMP RULE r AS ON INSERT TO t DO NOTHING",
            "DROP RULE r",
            "DROP RULE r ON",
            "DROP RULE IF r ON t",
            "CREATE OR REPLACE CAST (int4 AS text) WITHOUT FUNCTION",
            "CREATE CAST (int4 text) WITHOUT FUNCTION",
            "CREATE CAST (int4 AS text) WITH BOGUS",
            "CREATE CAST (int4 AS text) WITH FUNCTION f",
            "CREATE CAST (int4 AS text) WITH FUNCTION f(int4",
            "CREATE CAST (int4 AS text) WITHOUT FUNCTION AS BOGUS",
            "CREATE CAST (int4 AS text)",
            "CREATE CAST (int4 AS text) WITHOUT",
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
