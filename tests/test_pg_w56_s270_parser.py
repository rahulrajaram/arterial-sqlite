#!/usr/bin/env python3
"""Wave 56 S270 tests: PG parser batch emitting S266 AST structs.

Covers:
1. MERGE INTO ... -> stmt-merge (target, alias, source, on-expr, clauses)
   including top-level MERGE, WITH ... MERGE, EXPLAIN WITH ... MERGE,
   MERGE inside CTE, RETURNING, BY TARGET / BY SOURCE, DO NOTHING, OVERRIDING
2. CREATE TYPE ... AS ENUM (...) -> stmt-create-enum (name, labels)
3. CREATE OPERATOR ... (...) -> stmt-create-operator (name, options)
   and preserves 0A000 for CREATE OPERATOR CLASS / FAMILY
4. ALTER INDEX [IF EXISTS] ... -> stmt-alter-index (name, action, args, if-exists)
   for ATTACH PARTITION, RENAME TO, SET (...), RESET (...)
5. DECLARE name [...] CURSOR [...] FOR query -> stmt-declare-cursor (name, options, query)
6. All real PG 17.12 regress lines from /fast/tmp/wave55.json (+ full with.sql lines)
7. Flag-off (*pg-enable-next-ast* nil) preserves legacy 0A000s
8. SQLite dialect preserves existing fail-closed behavior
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
WAVE55_JSON = "/fast/tmp/wave55.json"
PG17_SQL_DIR = "/workspace/.agent-state/arterial-sql/pg17-regress/sql"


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


def _read_sql_stmt(filename: str, start_line: int) -> str:
    path = os.path.join(PG17_SQL_DIR, filename)
    with open(path) as f:
        lines = f.read().splitlines()
    buf = []
    for i in range(start_line - 1, len(lines)):
        line = lines[i]
        buf.append(line)
        if ";" in line:
            break
    return "\n".join(buf).rstrip().rstrip(";")


class TestW56S270Parser(unittest.TestCase):
    def test_create_enum(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  (let ((st (parse-sql "create type _comptype as enum('fooey')")))
    (assert-true (stmt-create-enum-p st) "struct")
    (assert-equal (stmt-create-enum-name st) "_comptype" "name")
    (assert-equal (stmt-create-enum-labels st) '("fooey") "labels"))

  (let ((st (parse-sql "CREATE TYPE casetestenum AS ENUM ('e', 'f', 'g')")))
    (assert-true (stmt-create-enum-p st) "casetestenum struct")
    (assert-equal (stmt-create-enum-name st) "casetestenum" "casetestenum name")
    (assert-equal (stmt-create-enum-labels st) '("e" "f" "g") "casetestenum labels"))

  (let ((st (parse-sql "CREATE TYPE s.empty_enum AS ENUM ()")))
    (assert-true (stmt-create-enum-p st) "empty struct")
    (assert-equal (stmt-create-enum-name st) "s.empty_enum" "qualified name")
    (assert-equal (stmt-create-enum-labels st) nil "empty labels"))

  (let ((st (parse-sql "CREATE TYPE fk_acl_enum AS ENUM ('one')")))
    (assert-true (stmt-create-enum-p st) "fk_acl_enum struct")
    (assert-equal (stmt-create-enum-name st) "fk_acl_enum" "fk_acl_enum name")
    (assert-equal (stmt-create-enum-labels st) '("one") "fk_acl_enum labels"))

  (format t "ENUM_OK~%"))
'''
        self.assertIn("ENUM_OK", _run_lisp(expr))

    def test_create_operator(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  (let ((st (parse-sql "CREATE OPERATOR = (procedure = inline_eq, leftarg = foodomain, rightarg = foodomain)")))
    (assert-true (stmt-create-operator-p st) "struct")
    (assert-equal (stmt-create-operator-name st) "=" "name")
    (assert-equal (stmt-create-operator-options st)
                  '((:procedure . "inline_eq")
                    (:leftarg . "foodomain")
                    (:rightarg . "foodomain"))
                  "options"))

  (let ((st (parse-sql "create operator = (procedure=bogus_int8_text_eq, leftarg=int8, rightarg=text)")))
    (assert-true (stmt-create-operator-p st) "subselect struct")
    (assert-equal (stmt-create-operator-name st) "=" "subselect name")
    (assert-equal (stmt-create-operator-options st)
                  '((:procedure . "bogus_int8_text_eq")
                    (:leftarg . "int8")
                    (:rightarg . "text"))
                  "subselect options"))

  (let ((st (parse-sql "CREATE OPERATOR s.=== (function = s.my_eq, leftarg = int4, rightarg = int4, commutator = OPERATOR(s.===), negator = !=, hashes, merges)")))
    (assert-true (stmt-create-operator-p st) "full struct")
    (assert-equal (stmt-create-operator-name st) "s.===" "qualified multi-char op")
    (assert-equal (stmt-create-operator-options st)
                  '((:function . "s.my_eq")
                    (:leftarg . "int4")
                    (:rightarg . "int4")
                    (:commutator . "s.===")
                    (:negator . "!=")
                    (:hashes . t)
                    (:merges . t))
                  "full options"))

  (let ((st (parse-sql "CREATE OPERATOR + (procedure = p_add, leftarg = NONE, rightarg = int4)")))
    (assert-equal (stmt-create-operator-options st)
                  '((:procedure . "p_add")
                    (:leftarg . "none")
                    (:rightarg . "int4"))
                  "unary leftarg none"))

  ;; CREATE OPERATOR CLASS must stay 0A000 (not misparsed as stmt-create-operator)
  (let ((code nil))
    (handler-case
        (parse-sql "create operator class custom_opclass for type int4 using hash as operator 1 = , function 2 dummy_hashint4(int4, int8)")
      (sql-unsupported-error (e)
        (setq code (asql-error-code e))))
    (assert-equal code "0A000" "opclass stays 0A000"))

  (format t "OPERATOR_OK~%"))
'''
        self.assertIn("OPERATOR_OK", _run_lisp(expr))

    def test_alter_index(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  (let ((st (parse-sql "ALTER INDEX t_a_idx ATTACH PARTITION tp_pkey")))
    (assert-true (stmt-alter-index-p st) "struct")
    (assert-equal (stmt-alter-index-name st) "t_a_idx" "name")
    (assert-equal (stmt-alter-index-action st) :attach-partition "action")
    (assert-equal (stmt-alter-index-args st) "tp_pkey" "args")
    (assert-equal (stmt-alter-index-if-exists st) nil "if-exists"))

  (let ((st (parse-sql "alter index parted_conflict_a_idx attach partition parted_conflict_1_a_idx")))
    (assert-true (stmt-alter-index-p st) "ic struct")
    (assert-equal (stmt-alter-index-name st) "parted_conflict_a_idx" "ic name")
    (assert-equal (stmt-alter-index-action st) :attach-partition "ic action")
    (assert-equal (stmt-alter-index-args st) "parted_conflict_1_a_idx" "ic args"))

  (let ((st (parse-sql "ALTER INDEX IF EXISTS s.old_idx RENAME TO new_idx")))
    (assert-true (stmt-alter-index-p st) "rename struct")
    (assert-equal (stmt-alter-index-name st) "s.old_idx" "rename name")
    (assert-equal (stmt-alter-index-action st) :rename-to "rename action")
    (assert-equal (stmt-alter-index-args st) "new_idx" "rename args")
    (assert-equal (stmt-alter-index-if-exists st) t "rename if-exists"))

  (let ((st (parse-sql "ALTER INDEX idx SET (fillfactor = 70, fastupdate = off, deduplicate_items)")))
    (assert-true (stmt-alter-index-p st) "set struct")
    (assert-equal (stmt-alter-index-action st) :set "set action")
    (assert-equal (stmt-alter-index-args st)
                  '((:fillfactor . 70) (:fastupdate . "off") (:deduplicate-items . t))
                  "set args"))

  (let ((st (parse-sql "ALTER INDEX IF EXISTS idx RESET (fillfactor, fastupdate)")))
    (assert-true (stmt-alter-index-p st) "reset struct")
    (assert-equal (stmt-alter-index-action st) :reset "reset action")
    (assert-equal (stmt-alter-index-args st) '("fillfactor" "fastupdate") "reset args")
    (assert-equal (stmt-alter-index-if-exists st) t "reset if-exists"))

  (format t "ALTER_INDEX_OK~%"))
'''
        self.assertIn("ALTER_INDEX_OK", _run_lisp(expr))

    def test_declare_cursor(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  (let ((st (parse-sql "DECLARE c CURSOR FOR SELECT unique2 FROM tenk1 ORDER BY unique2")))
    (assert-true (stmt-declare-cursor-p st) "struct")
    (assert-equal (stmt-declare-cursor-name st) "c" "name")
    (assert-equal (stmt-declare-cursor-options st) nil "no opts")
    (assert-true (stmt-select-p (stmt-declare-cursor-query st)) "query select"))

  (let ((st (parse-sql "declare c1 scroll cursor for select * from generate_series(1,4) i where i <> all (values (2),(3))")))
    (assert-true (stmt-declare-cursor-p st) "c1 struct")
    (assert-equal (stmt-declare-cursor-name st) "c1" "c1 name")
    (assert-equal (stmt-declare-cursor-options st) '(:scroll t) "scroll opt")
    (assert-true (stmt-select-p (stmt-declare-cursor-query st)) "c1 query"))

  (let ((st (parse-sql "DECLARE c2 BINARY INSENSITIVE NO SCROLL CURSOR WITH HOLD FOR SELECT 1")))
    (assert-equal (stmt-declare-cursor-name st) "c2" "c2 name")
    (assert-equal (getf (stmt-declare-cursor-options st) :binary) t "binary")
    (assert-equal (getf (stmt-declare-cursor-options st) :sensitivity) :insensitive "insensitive")
    (assert-equal (getf (stmt-declare-cursor-options st) :no-scroll) t "no-scroll")
    (assert-equal (getf (stmt-declare-cursor-options st) :hold) t "with hold"))

  (let ((st (parse-sql "DECLARE c3 ASENSITIVE CURSOR WITHOUT HOLD FOR SELECT 1")))
    (assert-equal (getf (stmt-declare-cursor-options st) :sensitivity) :asensitive "asensitive")
    (assert-equal (getf (stmt-declare-cursor-options st) :without-hold) t "without hold"))

  (format t "CURSOR_OK~%"))
'''
        self.assertIn("CURSOR_OK", _run_lisp(expr))

    def test_merge_forms(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; 1. Basic top-level MERGE with alias, WHEN MATCHED UPDATE, WHEN NOT MATCHED INSERT
  (let ((st (parse-sql "MERGE INTO t AS tgt USING s ON tgt.id = s.id WHEN MATCHED AND s.v > 0 THEN UPDATE SET v = s.v WHEN NOT MATCHED THEN INSERT (id, v) VALUES (s.id, DEFAULT)")))
    (assert-true (stmt-merge-p st) "struct")
    (assert-equal (stmt-merge-target st) "t" "target")
    (assert-equal (stmt-merge-alias st) "tgt" "alias")
    (assert-true (table-ref-p (stmt-merge-source st)) "source table-ref")
    (assert-true (binary-expr-p (stmt-merge-on-expr st)) "on-expr")
    (assert-equal (length (stmt-merge-clauses st)) 2 "2 clauses")
    (let ((c1 (first (stmt-merge-clauses st)))
          (c2 (second (stmt-merge-clauses st))))
      (assert-equal (getf c1 :kind) :matched "c1 kind")
      (assert-equal (getf c1 :action) :update "c1 action")
      (assert-true (binary-expr-p (getf c1 :cond)) "c1 cond")
      (assert-equal (length (getf c1 :sets)) 1 "c1 sets")
      (assert-equal (getf c2 :kind) :not-matched "c2 kind")
      (assert-equal (getf c2 :action) :insert "c2 action")
      (assert-equal (getf c2 :columns) '("id" "v") "c2 cols")
      (assert-equal (second (getf c2 :values)) :default "c2 default val")))

  ;; 2. Target with ONLY, no alias, BY TARGET / BY SOURCE, DELETE, DO NOTHING, DEFAULT VALUES, OVERRIDING
  (let ((st (parse-sql "MERGE INTO ONLY s.t USING (SELECT 1 AS id) src ON t.id = src.id WHEN MATCHED THEN DELETE WHEN NOT MATCHED BY TARGET THEN INSERT OVERRIDING SYSTEM VALUE DEFAULT VALUES WHEN NOT MATCHED BY SOURCE THEN DO NOTHING RETURNING merge_action()")))
    (assert-equal (stmt-merge-target st) '(:only "s.t") "only target")
    (assert-equal (stmt-merge-alias st) nil "nil alias")
    (assert-true (subquery-ref-p (stmt-merge-source st)) "source subquery-ref")
    (let ((cs (stmt-merge-clauses st)))
      (assert-equal (length cs) 4 "4 clauses incl returning")
      (assert-equal (getf (nth 0 cs) :action) :delete "delete")
      (assert-equal (getf (nth 1 cs) :kind) :not-matched "by target")
      (assert-equal (getf (nth 1 cs) :default-values) t "default values")
      (assert-equal (getf (nth 1 cs) :overriding) :system "overriding system")
      (assert-equal (getf (nth 2 cs) :kind) :not-matched-by-source "by source")
      (assert-equal (getf (nth 2 cs) :action) :do-nothing "do nothing")
      (assert-equal (getf (nth 3 cs) :kind) :returning "returning clause")
      (assert-equal (length (getf (nth 3 cs) :items)) 1 "1 returning item")))

  ;; 3. Top-level WITH ... MERGE
  (let ((st (parse-sql "WITH cte AS (SELECT 1 a) MERGE INTO m USING cte ON m.k = cte.a WHEN MATCHED THEN DO NOTHING")))
    (assert-true (stmt-with-p st) "with outer")
    (assert-true (stmt-merge-p (stmt-with-query st)) "with inner merge"))

  ;; 4. MERGE inside CTE body
  (let ((st (parse-sql "WITH t(action) AS (MERGE INTO y USING (VALUES (11)) v(a) ON y.a = v.a WHEN NOT MATCHED THEN INSERT VALUES (v.a) RETURNING merge_action()) SELECT * FROM t")))
    (assert-true (stmt-with-p st) "cte outer")
    (assert-true (stmt-merge-p (cte-def-query (first (stmt-with-ctes st)))) "cte query merge"))

  ;; 5. Data-modifying MERGE inside non-top-level WITH refused as 0A000
  (let ((code nil))
    (handler-case
        (parse-sql "SELECT * FROM (WITH t AS (MERGE INTO y USING s ON y.a = s.a WHEN MATCHED THEN DELETE) SELECT * FROM t) ss")
      (sql-unsupported-error (e)
        (setq code (asql-error-code e))))
    (assert-equal code "0A000" "nested merge cte 0A000"))

  (format t "MERGE_OK~%"))
'''
        self.assertIn("MERGE_OK", _run_lisp(expr))

    def test_wave55_regress_lines_parse(self) -> None:
        if not os.path.exists(WAVE55_JSON):
            self.skipTest(f"{WAVE55_JSON} not present")
        with open(WAVE55_JSON) as f:
            data = json.load(f)

        # Direct non-with, non-opclass lines from wave55.json
        target_msgs = {
            "CREATE TYPE ... AS ENUM is not supported",
            "CREATE OPERATOR is not supported",
            "ALTER INDEX is not supported",
            "DECLARE CURSOR is not supported",
        }
        cases = []
        for s in data["suites"]:
            suite = s["suite"]
            for d in s.get("divergences", []):
                art = d.get("art") or {}
                if art.get("sqlstate") == "0A000" and art.get("error_message") in target_msgs:
                    sql = d["sql"]
                    if sql.lower().startswith("create operator class"):
                        continue
                    cases.append((f"{suite}:L{d['line']}", sql))

        # Full untruncated with.sql MERGE lines (lines 1496, 1502, 1510, 1517, 1525, 1532, 1540, 1697)
        with_lines = [1496, 1502, 1510, 1517, 1525, 1532, 1540, 1697]
        if os.path.exists(os.path.join(PG17_SQL_DIR, "with.sql")):
            for ln in with_lines:
                cases.append((f"with:L{ln}", _read_sql_stmt("with.sql", ln)))

        self.assertGreaterEqual(len(cases), 20, f"expected >=20 cases, got {len(cases)}")
        forms = []
        for label, sql in cases:
            esc = _lisp_escape(sql)
            forms.append(
                f'(let ((st (parse-sql "{esc}"))) '
                f'(unless st (error "NIL-AST for {label}")) '
                f'(incf ok-count))'
            )
        expr = (
            '(let ((ok-count 0))\n'
            + "\n".join(forms)
            + '\n(format t "WAVE55_PARSED=~D~%" ok-count))'
        )
        out = _run_lisp(expr)
        self.assertIn(f"WAVE55_PARSED={len(cases)}", out)

    def test_flag_off_and_sqlite_fail_closed(self) -> None:
        stmts = [
            ("CREATE TYPE e AS ENUM ('a')", "42601"),
            ("CREATE OPERATOR = (procedure = eq, leftarg = int4, rightarg = int4)", "42601"),
            ("ALTER INDEX idx ATTACH PARTITION p_idx", "42601"),
            ("DECLARE c CURSOR FOR SELECT 1", "42601"),
            ("MERGE INTO t USING s ON t.id = s.id WHEN MATCHED THEN DELETE", "0A000"),
            ("WITH cte AS (SELECT 1 a) MERGE INTO t USING cte ON t.id = cte.a WHEN MATCHED THEN DELETE", "42601"),
            ("WITH cte AS (MERGE INTO t USING s ON t.id = s.id WHEN MATCHED THEN DELETE) SELECT 1", "42601"),
        ]
        # Flag-off PG mode: all raise 0A000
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

        # SQLite mode: all fail closed identically to before
        sq_forms = []
        for sql, sq_err in stmts:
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
            "CREATE TYPE e AS ENUM 'a'",
            "CREATE TYPE e AS ENUM (123)",
            "CREATE TYPE e AS ENUM ('a',)",
            "CREATE OPERATOR foo (procedure = eq)",
            "CREATE OPERATOR = + (procedure = eq)",
            "CREATE OPERATOR = ()",
            "CREATE OPERATOR = (procedure = eq,)",
            "CREATE OPERATOR = (bogus)",
            "CREATE OR REPLACE OPERATOR = (procedure = eq)",
            "ALTER INDEX idx ATTACH",
            "ALTER INDEX idx ATTACH PARTITION",
            "ALTER INDEX idx RENAME",
            "ALTER INDEX idx SET",
            "ALTER INDEX idx SET ()",
            "ALTER INDEX idx RESET ()",
            "ALTER INDEX idx BOGUS",
            "ALTER INDEX IF idx RENAME TO y",
            "DECLARE c FOR SELECT 1",
            "DECLARE c CURSOR SELECT 1",
            "DECLARE c NO CURSOR FOR SELECT 1",
            "DECLARE c SCROLL NO SCROLL CURSOR FOR SELECT 1",
            "DECLARE c BINARY BINARY CURSOR FOR SELECT 1",
            "DECLARE c INSENSITIVE ASENSITIVE CURSOR FOR SELECT 1",
            "DECLARE c CURSOR WITH FOR SELECT 1",
            "MERGE t USING s ON t.a = s.a WHEN MATCHED THEN DELETE",
            "MERGE INTO t s ON t.a = s.a WHEN MATCHED THEN DELETE",
            "MERGE INTO t USING s t.a = s.a WHEN MATCHED THEN DELETE",
            "MERGE INTO t USING s ON t.a = s.a",
            "MERGE INTO t USING s ON t.a = s.a WHEN NOT MATCHED THEN DELETE",
            "MERGE INTO t USING s ON t.a = s.a WHEN NOT MATCHED THEN UPDATE SET a = 1",
            "MERGE INTO t USING s ON t.a = s.a WHEN MATCHED THEN INSERT VALUES (1)",
            "MERGE INTO t USING s ON t.a = s.a WHEN NOT MATCHED BY BOGUS THEN DO NOTHING",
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
