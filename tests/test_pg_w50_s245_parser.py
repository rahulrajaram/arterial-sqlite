#!/usr/bin/env python3
"""Wave 50 S245 parser tests:
1. CREATE [TEMP|TEMPORARY] SEQUENCE [IF NOT EXISTS] [schema.]name [options...]
   - Emits S249's locked stmt-create-sequence (:name :temp :if-not-exists :options)
     when asql.sql::make-stmt-create-sequence is loaded.
   - Fails closed with 0A000 when stmt-create-sequence is not yet loaded.
   - Supports options in any order: AS <type>, INCREMENT [BY] n, MINVALUE n |
     NO MINVALUE, MAXVALUE n | NO MAXVALUE, START [WITH] n, CACHE n, [NO] CYCLE,
     OWNED BY tbl.col | schema.tbl.col | NONE.
   - Rejects duplicate/conflicting options (42601) and invalid syntax (42601).
   - Rejects CREATE SEQUENCE in :sqlite dialect (42601).
2. CREATE [UNIQUE] INDEX ... ON tbl (key [COLLATE c] [opclass] [ASC|DESC] [NULLS FIRST|LAST], ...)
   - Stops refusing COLLATE and opclass in PG mode.
   - Populates stmt-create-index :key-colls and :key-opclasses (positional lists
     aligned with index keys; NIL when all omitted).
   - Keeps NULLS FIRST/LAST as 0A000, multiple COLLATE as 42601, unknown COLLATE as 42704.
   - Preserves :sqlite dialect behavior (COLLATE remains in collate-expr inside key-exprs).
3. Subscripted column targets in INSERT INTO tbl (a[1:5], b[1:1][1:2][1:2], ...)
   - Reuses S212's subscript/slice bracket parsing helper (%parse-pg-subscript-target).
   - Emits (:subscript col-name kind spec) in stmt-insert-columns where kind is
     :array or :jsonb and spec matches S212's exact representation.
   - Keeps plain column names as plain strings.
   - Rejects composite field access (col.field / f1[5].q1) with 0A000,
     JSONB slices and float keys with 42804, and SQLite dialect with 42601.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg", preamble: str = "") -> str:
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
        f'{preamble}\n'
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
            timeout=85,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


_ASSERT_HELPERS = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-true (x msg)
           (unless x
             (error "ASSERT-FAIL: ~A (expected true, got ~S)" msg x)))
         (assert-err-code (sql expected msg)
           (let ((got nil))
             (handler-case (parse-sql sql)
               (asql.util:asql-error (e)
                 (setq got (asql.util:asql-error-code e)))
               (error (e)
                 (setq got (format nil "OTHER:~A" e))))
             (assert-equal got expected msg))))
'''


class TestPgW50S245Parser(unittest.TestCase):
    def test_create_sequence_guard_without_s249(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  ;; With S249's stmt-create-sequence loaded, valid syntax succeeds; syntax errors still report 42601.
  (assert-true (stmt-create-sequence-p (parse-sql "CREATE SEQUENCE default_seq")) "seq parsed with S249")
  (assert-true (stmt-create-sequence-p (parse-sql "CREATE SEQUENCE s AS bigint INCREMENT BY 2 START WITH 10 MINVALUE 1 MAXVALUE 100 CACHE 5 CYCLE OWNED BY t.c"))
               "seq with all options parsed with S249")
  (assert-err-code "CREATE SEQUENCE s INCREMENT" "42601" "missing increment value")
  (assert-err-code "CREATE SEQUENCE s CYCLE NO CYCLE" "42601" "conflicting cycle options")
  (assert-err-code "CREATE SEQUENCE s NO FOO" "42601" "invalid NO option")
  (assert-err-code "CREATE SEQUENCE s OWNED BY tbl_only" "42601" "OWNED BY requires dot")
  (assert-err-code "CREATE SEQUENCE s BOGUS 1" "42601" "unrecognized option")
  (assert-err-code "CREATE OR REPLACE SEQUENCE s" "42601" "OR REPLACE invalid for SEQUENCE")
  (assert-err-code "CREATE UNIQUE SEQUENCE s" "42601" "UNIQUE invalid for SEQUENCE")
  (format t "OK:seq-guard~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK:seq-guard", out)

    def test_create_sequence_with_s249_struct(self) -> None:
        preamble = r'''
(defstruct (stmt-create-sequence (:constructor make-stmt-create-sequence))
  name temp if-not-exists options)
'''
        expr = _ASSERT_HELPERS + r'''
  (let ((st (parse-sql "CREATE SEQUENCE DEFAULT_SEQ;")))
    (assert-true (funcall (find-symbol "STMT-CREATE-SEQUENCE-P" "ASQL.SQL") st) "is seq stmt")
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-NAME" "ASQL.SQL") st) "default_seq" "plain name")
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-TEMP" "ASQL.SQL") st) nil "not temp")
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-IF-NOT-EXISTS" "ASQL.SQL") st) nil "not ine")
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-OPTIONS" "ASQL.SQL") st) nil "empty opts"))

  (let ((st (parse-sql "CREATE TEMPORARY SEQUENCE IF NOT EXISTS public.my_seq OWNED BY public.t.id NO CYCLE CACHE 4 START 100 MAXVALUE -1 MINVALUE -10 INCREMENT -2 AS integer")))
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-NAME" "ASQL.SQL") st) "public.my_seq" "qualified name")
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-TEMP" "ASQL.SQL") st) t "temp t")
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-IF-NOT-EXISTS" "ASQL.SQL") st) t "ine t")
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-OPTIONS" "ASQL.SQL") st)
                  '(:owned-by "public.t.id" :cycle nil :cache 4 :start 100
                    :maxvalue -1 :minvalue -10 :increment -2 :as "integer")
                  "all options arbitrary order + signed ints"))

  (let ((st (parse-sql "CREATE TEMP SEQUENCE s2 AS bigint INCREMENT BY 5 START WITH +10 NO MINVALUE NO MAXVALUE CYCLE OWNED BY NONE")))
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-TEMP" "ASQL.SQL") st) t "TEMP alias")
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-OPTIONS" "ASQL.SQL") st)
                  '(:as "bigint" :increment 5 :start 10
                    :minvalue :none :maxvalue :none :cycle t :owned-by :none)
                  "optional BY/WITH, +sign, NO MIN/MAX, OWNED BY NONE"))

  (let ((st (parse-sql "CREATE SEQUENCE s3 OWNED BY tbl.col")))
    (assert-equal (funcall (find-symbol "STMT-CREATE-SEQUENCE-OPTIONS" "ASQL.SQL") st)
                  '(:owned-by "tbl.col")
                  "two-part OWNED BY"))

  (assert-err-code "CREATE SEQUENCE s_dup MINVALUE 1 NO MINVALUE" "42601" "duplicate minvalue")
  (assert-err-code "CREATE SEQUENCE s_dup2 AS int AS bigint" "42601" "duplicate AS")
  (format t "OK:seq-struct~%"))
'''
        out = _run_lisp(expr, dialect="pg", preamble=preamble)
        self.assertIn("OK:seq-struct", out)

    def test_create_sequence_sqlite_rejected(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  (assert-err-code "CREATE SEQUENCE s" "42601" "sqlite rejects CREATE SEQUENCE")
  (assert-err-code "CREATE TEMP SEQUENCE s" "42601" "sqlite rejects CREATE TEMP SEQUENCE")
  (format t "OK:seq-sqlite~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("OK:seq-sqlite", out)

    def test_create_index_collate_and_opclass_pg(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  ;; Plain index: key-colls NIL (unchanged)
  (let ((st (parse-sql "CREATE INDEX ix_plain ON t (a, b)")))
    (assert-equal (stmt-create-index-columns st) '("a" "b") "plain cols")
    (assert-equal (stmt-create-index-key-exprs st) nil "plain key-exprs nil")
    (assert-equal (stmt-create-index-key-colls st) nil "plain key-colls nil"))

  ;; COLLATE on plain columns: positional list aligned with keys
  (let ((st (parse-sql "CREATE INDEX ix_coll ON t (a, b COLLATE \"C\" DESC)")))
    (assert-equal (stmt-create-index-columns st) '("a" "b") "coll plain cols")
    (assert-equal (stmt-create-index-key-exprs st) nil "coll plain key-exprs nil")
    (assert-equal (stmt-create-index-key-colls st) '(nil "C") "coll aligned"))

  ;; COLLATE on expression key
  (let ((st (parse-sql "CREATE UNIQUE INDEX ix_ecoll ON t (lower(a) COLLATE \"POSIX\", b)")))
    (assert-equal (stmt-create-index-columns st) nil "expr cols nil")
    (assert-equal (length (stmt-create-index-key-exprs st)) 2 "2 key exprs")
    (assert-true (func-expr-p (first (stmt-create-index-key-exprs st))) "unwrapped func-expr")
    (assert-equal (stmt-create-index-key-colls st) '("POSIX" nil) "expr key-colls"))

  ;; With S249 key-opclasses slot loaded, opclass parses cleanly into stmt-create-index-key-opclasses
  (assert-equal (stmt-create-index-key-opclasses (parse-sql "CREATE INDEX ix_op ON t (a text_pattern_ops)"))
                '("text_pattern_ops") "opclass parsed with S249")
  ;; Multiple COLLATE and unknown collation errors
  (assert-err-code "CREATE INDEX ix_mc ON t (a COLLATE \"C\" COLLATE \"POSIX\")" "42601" "multiple COLLATE")
  (assert-err-code "CREATE INDEX ix_uc ON t (a COLLATE \"no_such_coll\")" "42704" "unknown COLLATE")
  ;; NULLS FIRST/LAST stays 0A000
  (assert-err-code "CREATE INDEX ix_nf ON t (a COLLATE \"C\" NULLS FIRST)" "0A000" "NULLS FIRST still 0A000")
  (format t "OK:idx-guard~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK:idx-guard", out)

    def test_create_index_key_opclasses_with_s249_slot(self) -> None:
        # Simulate S249's stmt-create-index-key-opclasses accessor/setter using
        # an in-memory slot table so we do not redefine the compiled struct layout.
        preamble = r'''
(defparameter *test-opclasses* (make-hash-table :test 'eq))
(defun stmt-create-index-key-opclasses (st)
  (gethash st *test-opclasses*))
(defun (setf stmt-create-index-key-opclasses) (val st)
  (setf (gethash st *test-opclasses*) val))
'''
        expr = _ASSERT_HELPERS + r'''
  (let ((st (parse-sql "CREATE INDEX ix_op1 ON t (a, b text_pattern_ops ASC)")))
    (assert-equal (stmt-create-index-columns st) '("a" "b") "op1 cols")
    (assert-equal (stmt-create-index-key-colls st) nil "op1 key-colls nil")
    (assert-equal (stmt-create-index-key-opclasses st) '(nil "text_pattern_ops") "op1 aligned"))

  (let ((st (parse-sql "CREATE INDEX ix_both ON t (lower(a) COLLATE \"C\" pg_catalog.text_pattern_ops DESC, b)")))
    (assert-equal (stmt-create-index-columns st) nil "both expr index")
    (assert-true (func-expr-p (first (stmt-create-index-key-exprs st))) "both unwrapped")
    (assert-equal (stmt-create-index-key-colls st) '("C" nil) "both colls")
    (assert-equal (stmt-create-index-key-opclasses st) '("pg_catalog.text_pattern_ops" nil) "both opclasses"))

  (let ((st (parse-sql "CREATE INDEX ix_plain2 ON t (a, b)")))
    (assert-equal (stmt-create-index-key-colls st) nil "plain2 colls nil")
    (assert-equal (stmt-create-index-key-opclasses st) nil "plain2 opclasses nil"))

  (assert-err-code "CREATE INDEX ix_order ON t (a text_pattern_ops COLLATE \"C\")"
                   "42601" "opclass before COLLATE rejected")
  (format t "OK:idx-s249~%"))
'''
        out = _run_lisp(expr, dialect="pg", preamble=preamble)
        self.assertIn("OK:idx-s249", out)

    def test_create_index_sqlite_parity(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  (let ((st (parse-sql "CREATE INDEX ix_sq ON t (a COLLATE NOCASE, b)")))
    (assert-equal (stmt-create-index-key-colls st) nil "sqlite does not split key-colls")
    (assert-equal (length (stmt-create-index-key-exprs st)) 2 "sqlite keeps expr index")
    (assert-true (collate-expr-p (first (stmt-create-index-key-exprs st))) "sqlite keeps collate-expr"))
  (format t "OK:idx-sqlite~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("OK:idx-sqlite", out)

    def test_insert_subscript_targets_pg(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  ;; Plain INSERT unchanged (plain strings)
  (let ((st (parse-sql "INSERT INTO t (a, b) VALUES (1, 2)")))
    (assert-equal (stmt-insert-columns st) '("a" "b") "plain insert cols"))

  ;; arrays.sql:32
  (let* ((st (parse-sql "INSERT INTO arrtest (a[1:5], b[1:1][1:2][1:2], c, d, f, g) VALUES ('{1,2,3,4,5}', '{{{0,0},{1,2}}}', '{}', '{}', '{}', '{}')"))
         (cols (stmt-insert-columns st)))
    (assert-equal (length cols) 6 "6 targets")
    (let ((c0 (first cols))
          (c1 (second cols)))
      (assert-equal (first c0) :subscript "c0 tag")
      (assert-equal (second c0) "a" "c0 col")
      (assert-equal (third c0) :array "c0 kind")
      (assert-equal (length (fourth c0)) 1 "c0 1 dim")
      (assert-equal (first (first (fourth c0))) t "c0 slice-p")
      (assert-equal (lit-expr-value (second (first (fourth c0)))) 1 "c0 lo")
      (assert-equal (lit-expr-value (third (first (fourth c0)))) 5 "c0 hi")
      (assert-equal (first c1) :subscript "c1 tag")
      (assert-equal (second c1) "b" "c1 col")
      (assert-equal (third c1) :array "c1 kind")
      (assert-equal (length (fourth c1)) 3 "c1 3 dims")
      (assert-equal (cddr cols) '("c" "d" "f" "g") "plain tail cols")))

  ;; Single index, omitted slice bounds, negative bound, JSONB key
  (let* ((st (parse-sql "INSERT INTO arrtest (b[2], a[:5], c[1:], d[-2:2], j['k']) VALUES (1,2,3,4,5)"))
         (cols (stmt-insert-columns st)))
    (assert-equal (first (first (fourth (first cols)))) nil "b[2] not slice")
    (assert-equal (lit-expr-value (second (first (fourth (first cols))))) 2 "b[2] idx")
    (assert-equal (second (first (fourth (second cols)))) nil "a[:5] lo omitted")
    (assert-equal (lit-expr-value (third (first (fourth (second cols))))) 5 "a[:5] hi")
    (assert-equal (lit-expr-value (second (first (fourth (third cols))))) 1 "c[1:] lo")
    (assert-equal (third (first (fourth (third cols)))) nil "c[1:] hi omitted")
    (assert-equal (first (first (fourth (fourth cols)))) t "d[-2:2] slice-p")
    (assert-equal (third (fifth cols)) :jsonb "j['k'] kind")
    (assert-equal (lit-expr-value (first (fourth (fifth cols)))) "k" "j['k'] key"))

  ;; arrays.sql:430 with ON CONFLICT
  (let ((st (parse-sql "INSERT INTO arr_pk_tbl(pk, f1[1:2]) VALUES (1, '{6,7,8}') ON CONFLICT (pk) DO NOTHING")))
    (assert-equal (first (stmt-insert-columns st)) "pk" "pk plain")
    (assert-equal (second (first (cdr (stmt-insert-columns st)))) "f1" "f1 subscript")
    (assert-equal (stmt-insert-upsert-action st) :nothing "upsert preserved"))

  ;; Errors: composite field, JSONB slice, float JSONB key, empty brackets
  (assert-err-code "INSERT INTO t1 (f1[5].q1) VALUES (42)" "0A000" "composite after subscript")
  (assert-err-code "INSERT INTO t1 (f1.q1) VALUES (42)" "0A000" "composite field target")
  (assert-err-code "INSERT INTO t1 (j['a':'b']) VALUES (1)" "42804" "jsonb slice")
  (assert-err-code "INSERT INTO t1 (j[1.5]['a']) VALUES (1)" "42804" "jsonb float key")
  (assert-err-code "INSERT INTO t1 (a[]) VALUES (1)" "42601" "empty subscript brackets")
  (format t "OK:insert-sub~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK:insert-sub", out)

    def test_insert_subscript_sqlite_rejected(self) -> None:
        expr = _ASSERT_HELPERS + r'''
  (assert-err-code "INSERT INTO t (a[1:5]) VALUES (1)" "42601" "sqlite rejects INSERT subscript")
  (assert-err-code "INSERT INTO t (a[1]) VALUES (1)" "42601" "sqlite rejects INSERT index")
  (format t "OK:insert-sub-sqlite~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("OK:insert-sub-sqlite", out)


if __name__ == "__main__":
    unittest.main()
