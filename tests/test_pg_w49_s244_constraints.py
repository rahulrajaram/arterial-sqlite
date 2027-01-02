#!/usr/bin/env python3
"""Wave 49 S244 tests: wire %deferred-constraint-mode into %fk-child-deferred-p.

Verifies the S243/S244 contract in src/exec/constraints.lisp:
- Standalone safety when %deferred-constraint-mode is not bound.
- PG mode :deferred defers deferrable INITIALLY IMMEDIATE FKs, never non-deferrable FKs.
- PG mode :immediate overrides DEFERRABLE INITIALLY DEFERRED FKs to immediate.
- PG mode NIL falls back to declared INITIALLY DEFERRED default.
- SQLite mode ignores %deferred-constraint-mode and preserves defer_foreign_keys.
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
        f'         (bool-str (v) (if v "T" "NIL"))\n'
        f'         (capture-err (label fn)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (format t "KV:~A:OK~%" label))\n'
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


class TestPgW49S244Constraints(unittest.TestCase):
    def test_pg_standalone_unbound_falls_back_to_declared(self) -> None:
        expr = r'''
    (format t "KV:bound:~A~%" (bool-str (fboundp '%deferred-constraint-mode)))
    (let ((non-def  '(0 "p" ("id") :no-action nil nil :no-action :simple))
          (def-imm  '(0 "p" ("id") :no-action t   nil :no-action :simple))
          (def-def  '(0 "p" ("id") :no-action t   t   :no-action :simple)))
      (format t "KV:non_def:~A~%" (bool-str (%fk-child-deferred-p db non-def)))
      (format t "KV:def_imm:~A~%" (bool-str (%fk-child-deferred-p db def-imm)))
      (format t "KV:def_def:~A~%" (bool-str (%fk-child-deferred-p db def-def))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["non_def"], "NIL")
        self.assertEqual(kv["def_imm"], "NIL")
        self.assertEqual(kv["def_def"], "T")

    def test_pg_deferred_mode_matrix_and_key(self) -> None:
        expr = r'''
    (let ((mode nil)
          (calls 0)
          (last-db-eq nil)
          (last-key :unset))
      (setf (symbol-function '%deferred-constraint-mode)
            (lambda (d key)
              (incf calls)
              (setq last-db-eq (eq d db))
              (setq last-key key)
              mode))
      (unwind-protect
           (let ((non-def  '(0 "p" ("id") :no-action nil nil :no-action :simple))
                 (def-imm  '(0 "p" ("id") :no-action t   nil :no-action :simple))
                 (def-def  '(0 "p" ("id") :no-action t   t   :no-action :simple))
                 (def-restr '(0 "p" ("id") :restrict  t   nil :no-action :simple))
                 (bad-nondef '(0 "p" ("id") :no-action nil t :no-action :simple)))
             (dolist (m '(:deferred :immediate nil))
               (setq mode m)
               (let ((tag (cond ((null m) "nil") (t (string-downcase (symbol-name m))))))
                 (format t "KV:~A_non_def:~A~%" tag (bool-str (%fk-child-deferred-p db non-def)))
                 (format t "KV:~A_def_imm:~A~%" tag (bool-str (%fk-child-deferred-p db def-imm)))
                 (format t "KV:~A_def_def:~A~%" tag (bool-str (%fk-child-deferred-p db def-def)))
                 (format t "KV:~A_bad_nondef:~A~%" tag (bool-str (%fk-child-deferred-p db bad-nondef)))
                 (format t "KV:~A_restrict:~A~%" tag (bool-str (fk-deferred-p db def-restr :delete)))))
             (format t "KV:calls_pos:~A~%" (bool-str (> calls 0)))
             (format t "KV:last_db_eq:~A~%" (bool-str last-db-eq))
             (format t "KV:last_key_nil:~A~%" (bool-str (null last-key))))
        (fmakunbound '%deferred-constraint-mode)))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        # :deferred only defers deferrable FKs; RESTRICT stays immediate.
        self.assertEqual(kv["deferred_non_def"], "NIL")
        self.assertEqual(kv["deferred_def_imm"], "T")
        self.assertEqual(kv["deferred_def_def"], "T")
        self.assertEqual(kv["deferred_bad_nondef"], "NIL")
        self.assertEqual(kv["deferred_restrict"], "NIL")
        # :immediate overrides INITIALLY DEFERRED to immediate.
        self.assertEqual(kv["immediate_non_def"], "NIL")
        self.assertEqual(kv["immediate_def_imm"], "NIL")
        self.assertEqual(kv["immediate_def_def"], "NIL")
        self.assertEqual(kv["immediate_bad_nondef"], "NIL")
        self.assertEqual(kv["immediate_restrict"], "NIL")
        # NIL falls back to declared default.
        self.assertEqual(kv["nil_non_def"], "NIL")
        self.assertEqual(kv["nil_def_imm"], "NIL")
        self.assertEqual(kv["nil_def_def"], "T")
        self.assertEqual(kv["nil_bad_nondef"], "NIL")
        self.assertEqual(kv["nil_restrict"], "NIL")
        # Contract: called with (db nil) for ALL mode lookup.
        self.assertEqual(kv["calls_pos"], "T")
        self.assertEqual(kv["last_db_eq"], "T")
        self.assertEqual(kv["last_key_nil"], "T")

    def test_pg_e2e_insert_and_commit_behavior(self) -> None:
        expr = r'''
    (let ((mode nil))
      (setf (symbol-function '%deferred-constraint-mode)
            (lambda (d key)
              (declare (ignore d key))
              mode))
      (unwind-protect
           (progn
             (ex "PRAGMA foreign_keys = ON")
             (ex "CREATE TABLE p (id int primary key)")
             (ex "CREATE TABLE c_nondef (pid int references p(id))")
             (ex "CREATE TABLE c_def_imm (pid int references p(id) deferrable initially immediate)")
             (ex "CREATE TABLE c_def_def (pid int references p(id) deferrable initially deferred)")
             ;; ALL DEFERRED: deferrable INITIALLY IMMEDIATE defers until COMMIT;
             ;; non-deferrable still fails immediately with 23503.
             (setq mode :deferred)
             (ex "BEGIN")
             (capture-err "nondef_deferred_ins" (lambda () (ex "INSERT INTO c_nondef VALUES (99)")))
             (capture-err "defimm_deferred_ins" (lambda () (ex "INSERT INTO c_def_imm VALUES (99)")))
             (capture-err "defimm_deferred_commit" (lambda () (ex "COMMIT")))
             (capture-err "defimm_deferred_rb" (lambda () (ex "ROLLBACK")))
             ;; ALL IMMEDIATE: deferrable INITIALLY DEFERRED fails immediately with 23503.
             (setq mode :immediate)
             (ex "BEGIN")
             (capture-err "defdef_immediate_ins" (lambda () (ex "INSERT INTO c_def_def VALUES (99)")))
             (ex "ROLLBACK")
             ;; NIL mode: declared defaults apply.
             (setq mode nil)
             (ex "BEGIN")
             (capture-err "defimm_nil_ins" (lambda () (ex "INSERT INTO c_def_imm VALUES (99)")))
             (capture-err "defdef_nil_ins" (lambda () (ex "INSERT INTO c_def_def VALUES (99)")))
             (capture-err "defdef_nil_commit" (lambda () (ex "COMMIT")))
             (capture-err "defdef_nil_rb" (lambda () (ex "ROLLBACK"))))
        (fmakunbound '%deferred-constraint-mode)))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertTrue(kv["nondef_deferred_ins"].startswith("ERR:23503:"), kv["nondef_deferred_ins"])
        self.assertEqual(kv["defimm_deferred_ins"], "OK")
        self.assertTrue(kv["defimm_deferred_commit"].startswith("ERR:23503:"), kv["defimm_deferred_commit"])
        self.assertTrue(kv["defdef_immediate_ins"].startswith("ERR:23503:"), kv["defdef_immediate_ins"])
        self.assertTrue(kv["defimm_nil_ins"].startswith("ERR:23503:"), kv["defimm_nil_ins"])
        self.assertEqual(kv["defdef_nil_ins"], "OK")
        self.assertTrue(kv["defdef_nil_commit"].startswith("ERR:23503:"), kv["defdef_nil_commit"])

    def test_sqlite_mode_untouched(self) -> None:
        expr = r'''
    (let ((mode :deferred)
          (calls 0))
      (setf (symbol-function '%deferred-constraint-mode)
            (lambda (d key)
              (declare (ignore d key))
              (incf calls)
              mode))
      (unwind-protect
           (let ((non-def '(0 "p" ("id") :no-action nil nil :no-action :simple))
                 (def-imm '(0 "p" ("id") :no-action t   nil :no-action :simple))
                 (def-def '(0 "p" ("id") :no-action t   t   :no-action :simple)))
             (setq mode :deferred)
             (format t "KV:sq_def_non_def:~A~%" (bool-str (%fk-child-deferred-p db non-def)))
             (format t "KV:sq_def_def_imm:~A~%" (bool-str (%fk-child-deferred-p db def-imm)))
             (format t "KV:sq_def_def_def:~A~%" (bool-str (%fk-child-deferred-p db def-def)))
             (setq mode :immediate)
             (format t "KV:sq_imm_def_def:~A~%" (bool-str (%fk-child-deferred-p db def-def)))
             ;; PRAGMA defer_foreign_keys = ON still overrides in SQLite mode.
             (setf (asql-db-defer-fk-all db) t)
             (format t "KV:sq_pragma_non_def:~A~%" (bool-str (%fk-child-deferred-p db non-def)))
             (format t "KV:sq_calls:~D~%" calls))
        (fmakunbound '%deferred-constraint-mode)))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="sqlite"))
        self.assertEqual(kv["sq_def_non_def"], "NIL")
        self.assertEqual(kv["sq_def_def_imm"], "NIL")
        self.assertEqual(kv["sq_def_def_def"], "T")
        self.assertEqual(kv["sq_imm_def_def"], "T")
        self.assertEqual(kv["sq_pragma_non_def"], "T")
        self.assertEqual(kv["sq_calls"], "0")


if __name__ == "__main__":
    unittest.main()
