#!/usr/bin/env python3
"""Wave 53 S260 tests: PG CREATE [OR REPLACE] TRIGGER parser extensions.

Covers:
1. FOR [EACH] {ROW|STATEMENT} (defaulting to :statement for PG EXECUTE triggers)
2. Multi-event INSERT OR UPDATE [OF cols] OR DELETE OR TRUNCATE
3. Schema-qualified trigger target table (ON schema.table)
4. REFERENCING {OLD|NEW} TABLE [AS] alias (multiple allowed)
5. EXECUTE {FUNCTION|PROCEDURE} [schema.]funcname([args]) with empty, string,
   int, negative int, float, negative float, and identifier/keyword args
6. CREATE OR REPLACE TRIGGER, BEFORE/AFTER/INSTEAD OF, WHEN (...)
7. Real CREATE TRIGGER statements from pg17-regress/{update,with,foreign_key,insert_conflict}.sql
   (verifying CREATE CONSTRAINT TRIGGER stays 0A000)
8. Plain SQLite-style BEGIN ... END triggers remain unchanged in both PG and SQLite
9. Flag-off (*pg-enable-next-ast* nil) preserves legacy 0A000s
10. SQLite dialect keeps existing fail-closed behavior (0A000 / 42601)
11. Invalid PG trigger syntax raises sql-syntax-error (42601)
"""

from __future__ import annotations

import os
import re
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")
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


class TestW53S260Parser(unittest.TestCase):
    def test_pg_trigger_extensions(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (pg-meta (st)
           (let ((b (stmt-create-trigger-body-stmts st)))
             (assert-true (and (consp b) (eq (car b) :pg-trigger))
                          (format nil "expected :pg-trigger tag, got ~S" b))
             (cdr b))))
  ;; 1. Basic FOR EACH STATEMENT + EXECUTE PROCEDURE
  (let* ((st (parse-sql "CREATE TRIGGER tr_stmt AFTER DELETE ON t1 FOR EACH STATEMENT EXECUTE PROCEDURE f()"))
         (m (pg-meta st)))
    (assert-true (stmt-create-trigger-p st) "stmt node")
    (assert-equal (stmt-create-trigger-name st) "tr_stmt" "name")
    (assert-equal (stmt-create-trigger-table st) "t1" "table")
    (assert-equal (stmt-create-trigger-timing st) :after "timing")
    (assert-equal (stmt-create-trigger-event st) :delete "event")
    (assert-equal (stmt-create-trigger-of-columns st) nil "of-cols")
    (assert-equal (stmt-create-trigger-when st) nil "when")
    (assert-equal (getf m :for-each) :statement "for-each")
    (assert-equal (getf m :events) '(:delete) "events")
    (assert-equal (getf m :referencing) nil "referencing")
    (assert-equal (getf m :exec-func) "f" "exec-func")
    (assert-equal (getf m :exec-args) nil "exec-args")
    (assert-equal (getf m :exec-kind) :procedure "exec-kind")
    (assert-equal (getf m :or-replace) nil "or-replace")
    (assert-equal (stmt-create-trigger-body-text st)
                  "CREATE TRIGGER tr_stmt AFTER DELETE ON t1 FOR EACH STATEMENT EXECUTE PROCEDURE f()"
                  "body-text"))

  ;; 2. Omitted FOR defaults to :statement; FOR ROW / FOR STATEMENT without EACH
  (let ((m (pg-meta (parse-sql "CREATE TRIGGER t_def AFTER INSERT ON t1 EXECUTE FUNCTION g()"))))
    (assert-equal (getf m :for-each) :statement "default for-each")
    (assert-equal (getf m :exec-kind) :function "exec-kind function"))
  (let ((m (pg-meta (parse-sql "CREATE TRIGGER t_row BEFORE INSERT ON t1 FOR ROW EXECUTE FUNCTION g()"))))
    (assert-equal (getf m :for-each) :row "FOR ROW"))
  (let ((m (pg-meta (parse-sql "CREATE TRIGGER t_st AFTER TRUNCATE ON t1 FOR STATEMENT EXECUTE FUNCTION g()"))))
    (assert-equal (getf m :for-each) :statement "FOR STATEMENT")
    (assert-equal (getf m :events) '(:truncate) "TRUNCATE event"))

  ;; 3. Multi-event INSERT OR UPDATE OF c1, c2 OR DELETE OR TRUNCATE
  (let* ((st (parse-sql "CREATE OR REPLACE TRIGGER t_multi BEFORE INSERT OR UPDATE OF c1, c2 OR DELETE OR TRUNCATE ON public.tbl FOR EACH STATEMENT EXECUTE FUNCTION my_schema.my_fn('hello', 42, -7, 3.14, -0.5, foo, true, null)"))
         (m (pg-meta st)))
    (assert-equal (stmt-create-trigger-name st) "t_multi" "multi name")
    (assert-equal (stmt-create-trigger-table st) "public.tbl" "schema-qualified target")
    (assert-equal (stmt-create-trigger-timing st) :before "multi timing")
    (assert-equal (stmt-create-trigger-event st) :insert "first event")
    (assert-equal (stmt-create-trigger-of-columns st) '("c1" "c2") "UPDATE OF cols")
    (assert-equal (getf m :events) '(:insert :update :delete :truncate) "all events")
    (assert-equal (getf m :exec-func) "my_schema.my_fn" "schema-qualified func")
    (assert-equal (getf m :exec-args)
                  '("hello" "42" "-7" "3.14" "-0.5" "foo" "true" "null")
                  "exec-args")
    (assert-equal (getf m :or-replace) t "or-replace t"))

  ;; 4. REFERENCING OLD/NEW TABLE [AS] alias + WHEN (...) + INSTEAD OF
  (let* ((st (parse-sql "CREATE TRIGGER t_ref AFTER UPDATE ON range_parted REFERENCING OLD TABLE AS old_table NEW TABLE new_table FOR EACH STATEMENT WHEN (NEW.a > 0) EXECUTE PROCEDURE trans_updatetrigfunc()"))
         (m (pg-meta st)))
    (assert-equal (getf m :referencing) '((:old "old_table") (:new "new_table")) "referencing")
    (assert-true (not (null (stmt-create-trigger-when st))) "when parsed"))
  (let* ((st (parse-sql "CREATE TRIGGER t_io INSTEAD OF INSERT OR UPDATE ON v1 FOR EACH ROW EXECUTE FUNCTION io_fn()"))
         (m (pg-meta st)))
    (assert-equal (stmt-create-trigger-timing st) :instead-of "instead of")
    (assert-equal (getf m :for-each) :row "instead of row")
    (assert-equal (getf m :events) '(:insert :update) "instead of events"))

  ;; 5. Plain SQLite-style BEGIN ... END still works unchanged in PG mode
  (let ((st (parse-sql "CREATE TRIGGER t_sql AFTER INSERT ON t1 FOR EACH ROW BEGIN INSERT INTO log_t VALUES (NEW.id); END")))
    (assert-true (stmt-create-trigger-p st) "sqlite-style node")
    (assert-equal (stmt-create-trigger-table st) "t1" "sqlite-style table")
    (assert-true (and (consp (stmt-create-trigger-body-stmts st))
                      (stmt-insert-p (first (stmt-create-trigger-body-stmts st))))
                 "sqlite-style body-stmts unchanged"))

  (format t "OK-PG-TRIGGERS~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK-PG-TRIGGERS", out)

    def test_pg17_regress_triggers(self) -> None:
        trigger_stmts: list[tuple[str, int, str]] = []
        constraint_stmts: list[tuple[str, int, str]] = []
        for fname in ("update.sql", "with.sql", "foreign_key.sql", "insert_conflict.sql"):
            path = os.path.join(PG17_SQL_DIR, fname)
            if not os.path.exists(path):
                self.skipTest(f"missing {path}")
            with open(path, encoding="utf-8", errors="replace") as f:
                lines = f.read().splitlines()
            for i, line in enumerate(lines):
                if re.search(r"^\s*create\s+(or\s+replace\s+)?(constraint\s+)?trigger\b", line, re.I):
                    end = i
                    while end < len(lines) and ";" not in lines[end]:
                        end += 1
                    stmt = " ".join(l.strip() for l in lines[i : end + 1]).rstrip(";")
                    if re.search(r"\bconstraint\s+trigger\b", stmt, re.I):
                        constraint_stmts.append((fname, i + 1, stmt))
                    else:
                        trigger_stmts.append((fname, i + 1, stmt))

        self.assertGreaterEqual(len(trigger_stmts), 26, "expected 26+ PG17 CREATE TRIGGER stmts")
        self.assertEqual(len(constraint_stmts), 3, "expected 3 CREATE CONSTRAINT TRIGGER stmts")

        lisp_checks = []
        for fname, lineno, stmt in trigger_stmts:
            esc = _lisp_escape(stmt)
            lisp_checks.append(
                f'(let ((st (parse-sql "{esc}")))'
                f'  (unless (and (stmt-create-trigger-p st)'
                f'               (consp (stmt-create-trigger-body-stmts st))'
                f'               (eq (car (stmt-create-trigger-body-stmts st)) :pg-trigger))'
                f'    (error "FAIL {fname}:{lineno}: ~S" st)))'
            )
        for fname, lineno, stmt in constraint_stmts:
            esc = _lisp_escape(stmt)
            lisp_checks.append(
                f'(let ((kind nil))'
                f'  (handler-case (parse-sql "{esc}")'
                f'    (sql-unsupported-error () (setq kind :unsupported))'
                f'    (sql-syntax-error () (setq kind :syntax)))'
                f'  (unless (eq kind :unsupported)'
                f'    (error "EXPECTED 0A000 {fname}:{lineno}: got ~S" kind)))'
            )
        expr = "\n".join(lisp_checks) + f'\n(format t "OK-REGRESS-~D-~D~%" {len(trigger_stmts)} {len(constraint_stmts)})'
        out = _run_lisp(expr, dialect="pg")
        self.assertIn(f"OK-REGRESS-{len(trigger_stmts)}-{len(constraint_stmts)}", out)

    def test_flag_off_preserves_legacy_0a000(self) -> None:
        expr = r'''
(let ((*pg-enable-next-ast* nil))
  (labels ((assert-0a000 (sql msg)
             (let ((kind nil))
               (handler-case (parse-sql sql)
                 (sql-unsupported-error () (setq kind :unsupported))
                 (sql-syntax-error () (setq kind :syntax))
                 (error (e) (setq kind (list :other (format nil "~A" e)))))
               (unless (eq kind :unsupported)
                 (error "ASSERT-FAIL: ~A (got ~S expected :unsupported)" msg kind)))))
    (assert-0a000 "CREATE OR REPLACE TRIGGER tr1 AFTER INSERT ON t1 EXECUTE FUNCTION f()" "or replace")
    (assert-0a000 "CREATE TRIGGER tr1 AFTER INSERT OR UPDATE ON t1 BEGIN INSERT INTO l VALUES (1); END" "multi-event")
    (assert-0a000 "CREATE TRIGGER tr1 AFTER INSERT ON s.t1 BEGIN INSERT INTO l VALUES (1); END" "schema target")
    (assert-0a000 "CREATE TRIGGER tr1 AFTER INSERT ON t1 REFERENCING NEW TABLE AS n BEGIN INSERT INTO l VALUES (1); END" "referencing")
    (assert-0a000 "CREATE TRIGGER tr1 AFTER DELETE ON t1 FOR EACH STATEMENT EXECUTE PROCEDURE f()" "for each statement")
    (assert-0a000 "CREATE TRIGGER tr1 AFTER INSERT ON t1 FOR EACH ROW EXECUTE PROCEDURE f()" "execute procedure")
    ;; Plain trigger still works with flag off
    (let ((st (parse-sql "CREATE TRIGGER tr_ok AFTER INSERT ON t1 BEGIN INSERT INTO l VALUES (1); END")))
      (unless (stmt-create-trigger-p st)
        (error "ASSERT-FAIL: plain trigger with flag off")))
    (format t "OK-FLAG-OFF~%")))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK-FLAG-OFF", out)

    def test_sqlite_fail_closed(self) -> None:
        expr = r'''
(labels ((assert-err (sql expected msg)
           (let ((kind nil))
             (handler-case (parse-sql sql)
               (sql-unsupported-error () (setq kind :unsupported))
               (sql-syntax-error () (setq kind :syntax))
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (unless (eq kind expected)
               (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg kind expected)))))
  ;; Plain SQLite trigger works unchanged
  (let ((st (parse-sql "CREATE TRIGGER t_sq AFTER INSERT ON t1 FOR EACH ROW BEGIN INSERT INTO l VALUES (NEW.id); END")))
    (unless (and (stmt-create-trigger-p st)
                 (stmt-insert-p (first (stmt-create-trigger-body-stmts st))))
      (error "ASSERT-FAIL: sqlite plain trigger")))
  ;; Existing SQLite 0A000s preserved
  (assert-err "CREATE TRIGGER t1 AFTER DELETE ON tbl FOR EACH STATEMENT BEGIN INSERT INTO l VALUES (1); END"
              :unsupported "sqlite for each statement")
  (assert-err "CREATE TRIGGER t1 AFTER INSERT ON s.tbl BEGIN INSERT INTO l VALUES (1); END"
              :unsupported "sqlite schema target")
  (assert-err "CREATE TRIGGER s.t1 AFTER INSERT ON tbl BEGIN INSERT INTO l VALUES (1); END"
              :unsupported "sqlite schema trigger name")
  ;; PG-only trigger forms rejected with 42601 in SQLite
  (assert-err "CREATE OR REPLACE TRIGGER t1 AFTER INSERT ON tbl EXECUTE FUNCTION f()"
              :syntax "sqlite or replace")
  (assert-err "CREATE TRIGGER t1 AFTER INSERT OR UPDATE ON tbl BEGIN INSERT INTO l VALUES (1); END"
              :syntax "sqlite multi-event")
  (assert-err "CREATE TRIGGER t1 AFTER TRUNCATE ON tbl BEGIN INSERT INTO l VALUES (1); END"
              :syntax "sqlite truncate event")
  (assert-err "CREATE TRIGGER t1 AFTER INSERT ON tbl REFERENCING NEW TABLE AS n BEGIN INSERT INTO l VALUES (1); END"
              :syntax "sqlite referencing")
  (assert-err "CREATE TRIGGER t1 AFTER INSERT ON tbl FOR EACH ROW EXECUTE FUNCTION f()"
              :syntax "sqlite execute function")
  (format t "OK-SQLITE~%"))
'''
        out = _run_lisp(expr, dialect="sqlite")
        self.assertIn("OK-SQLITE", out)

    def test_invalid_pg_syntax_42601(self) -> None:
        expr = r'''
(labels ((assert-err (sql expected msg)
           (let ((kind nil))
             (handler-case (parse-sql sql)
               (sql-unsupported-error () (setq kind :unsupported))
               (sql-syntax-error () (setq kind :syntax))
               (error (e) (setq kind (list :other (format nil "~A" e)))))
             (unless (eq kind expected)
               (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg kind expected)))))
  ;; Schema-qualified trigger name stays 0A000
  (assert-err "CREATE TRIGGER s.tr AFTER INSERT ON t1 EXECUTE FUNCTION f()"
              :unsupported "schema-qualified trigger name")
  ;; Syntax errors (42601)
  (assert-err "CREATE TRIGGER tr INSERT ON t1 EXECUTE FUNCTION f()"
              :syntax "missing timing on EXECUTE trigger")
  (assert-err "CREATE TRIGGER tr AFTER INSERT OR INSERT ON t1 EXECUTE FUNCTION f()"
              :syntax "duplicate event")
  (assert-err "CREATE TRIGGER tr AFTER UPDATE OF a OR UPDATE OF b ON t1 EXECUTE FUNCTION f()"
              :syntax "duplicate UPDATE event")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 REFERENCING FOR EACH STATEMENT EXECUTE FUNCTION f()"
              :syntax "empty REFERENCING")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 REFERENCING OLD ROW AS o EXECUTE FUNCTION f()"
              :syntax "REFERENCING OLD ROW")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 REFERENCING OLD TABLE AS a OLD TABLE AS b EXECUTE FUNCTION f()"
              :syntax "duplicate OLD TABLE")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 REFERENCING OLD TABLE AS a NEW TABLE AS a EXECUTE FUNCTION f()"
              :syntax "same alias for OLD and NEW")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 FOR EACH BANANA EXECUTE FUNCTION f()"
              :syntax "bad FOR EACH target")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 EXECUTE BANANA f()"
              :syntax "bad EXECUTE kind")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 EXECUTE FUNCTION f"
              :syntax "missing parens after funcname")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 EXECUTE FUNCTION f('a',)"
              :syntax "trailing comma in args")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 EXECUTE FUNCTION f('a'"
              :syntax "unclosed paren in args")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 EXECUTE FUNCTION f(+)"
              :syntax "invalid arg token")
  (assert-err "CREATE OR REPLACE TRIGGER tr AFTER INSERT ON t1 BEGIN INSERT INTO l VALUES (1); END"
              :syntax "OR REPLACE with BEGIN..END")
  (assert-err "CREATE TRIGGER tr AFTER INSERT OR UPDATE ON t1 BEGIN INSERT INTO l VALUES (1); END"
              :syntax "multi-event with BEGIN..END")
  (assert-err "CREATE TRIGGER tr AFTER TRUNCATE ON t1 BEGIN INSERT INTO l VALUES (1); END"
              :syntax "TRUNCATE with BEGIN..END")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 REFERENCING NEW TABLE AS n BEGIN INSERT INTO l VALUES (1); END"
              :syntax "REFERENCING with BEGIN..END")
  (assert-err "CREATE TRIGGER tr AFTER INSERT ON t1 FOR EACH STATEMENT BEGIN INSERT INTO l VALUES (1); END"
              :syntax "FOR EACH STATEMENT with BEGIN..END")
  (format t "OK-INVALID-42601~%"))
'''
        out = _run_lisp(expr, dialect="pg")
        self.assertIn("OK-INVALID-42601", out)


if __name__ == "__main__":
    unittest.main()
