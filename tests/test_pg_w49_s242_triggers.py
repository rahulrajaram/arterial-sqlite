#!/usr/bin/env python3
"""Wave 49 S242 tests: guard (:multi-col cols subq) assignment entries in triggers.lisp.

Covers:
1. trigger-scan-query descends into (:multi-col (col1 col2 ...) <subquery-expr>)
   and bare query-stmt :multi-col RHS for both UPDATE sets and INSERT ON CONFLICT
   DO UPDATE sets (so trigger-references-column-p / DROP COLUMN see referenced cols).
2. %validate-trigger-query / validate-active-triggers validate NEW/OLD column refs
   inside :multi-col subqueries (rejecting bad/disallowed qualifiers with 42703 and
   honoring FROM shadowing) for both UPDATE and UPSERT sets.
3. Malformed :multi-col entries, non-cons entries, and :DEFAULT RHS do not crash
   or mis-extract expressions.
4. End-to-end PG parser -> CREATE TRIGGER -> DML firing with a multi-col UPDATE
   inside a trigger body.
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
        f'         (qrows (sql) (exec-result-rows (ex sql)))\n'
        f'         (mk-subq (sql) (asql.sql::make-subquery-expr :query (p1 sql)))\n'
        f'         (mk-update (tbl sets &key alias where from)\n'
        f'           (asql.sql::make-stmt-update\n'
        f'            :table tbl :alias alias :sets sets\n'
        f'            :where (when where (asql.sql::stmt-select-where\n'
        f'                                (p1 (format nil "SELECT 1 WHERE ~A" where))))\n'
        f'            :from (when from (asql.sql::stmt-select-from\n'
        f'                              (p1 (format nil "SELECT 1 FROM ~A" from))))))\n'
        f'         (mk-upsert (tbl sets)\n'
        f'           (asql.sql::make-stmt-insert\n'
        f'            :table tbl :columns \'("id" "a" "b")\n'
        f'            :rows (list (list (asql.sql::make-lit-expr :value 1)\n'
        f'                              (asql.sql::make-lit-expr :value 0)\n'
        f'                              (asql.sql::make-lit-expr :value 0)))\n'
        f'            :upsert-target \'("id")\n'
        f'            :upsert-action :update\n'
        f'            :upsert-sets sets))\n'
        f'         (collect-cols (q)\n'
        f'           (let ((cols nil))\n'
        f'             (trigger-scan-query\n'
        f'              (lambda (x)\n'
        f'                (when (col-expr-p x)\n'
        f'                  (push (if (col-expr-table x)\n'
        f'                            (format nil "~A.~A" (col-expr-table x) (col-expr-name x))\n'
        f'                            (col-expr-name x))\n'
        f'                        cols)))\n'
        f'              q)\n'
        f'             (nreverse cols)))\n'
        f'         (fmt-rows (rows)\n'
        f'           (format nil "~{{~A~^;~}}"\n'
        f'                   (mapcar (lambda (r)\n'
        f'                             (format nil "~{{~A~^,~}}"\n'
        f'                                     (mapcar (lambda (v)\n'
        f'                                               (if (sql-null-p v) "NULL" (format nil "~A" v)))\n'
        f'                                             r)))\n'
        f'                           rows)))\n'
        f'         (capture-err (label fn)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (format t "KV:~A:OK~%" label))\n'
        f'             (sql-unsupported-error (e)\n'
        f'               (format t "KV:~A:UNSUPPORTED:~A~%" label (asql-error-message e)))\n'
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


class TestPgW49S242Triggers(unittest.TestCase):
    def test_scan_multi_col_update_and_upsert(self) -> None:
        expr = r'''
    (let* ((u-subq (mk-update "dst"
                     (list (list :multi-col '("a" "b") (mk-subq "SELECT new.x, old.y")))
                     :where "dst.id = new.id"))
           (u-bare (mk-update "dst"
                     (list (list :multi-col '("a" "b") (p1 "SELECT new.p, old.q")))))
           (ins-subq (mk-upsert "dst"
                       (list (list :multi-col '("a" "b") (mk-subq "SELECT new.m, new.n")))))
           (ins-bare (mk-upsert "dst"
                       (list (list :multi-col '("a" "b") (p1 "SELECT old.r, old.s")))))
           (tr (make-asql-trigger :name "tr1" :table "src" :timing :after :event :update
                                  :body-stmts (list u-subq))))
      (format t "KV:u_subq:~{~A~^,~}~%" (collect-cols u-subq))
      (format t "KV:u_bare:~{~A~^,~}~%" (collect-cols u-bare))
      (format t "KV:ins_subq:~{~A~^,~}~%" (collect-cols ins-subq))
      (format t "KV:ins_bare:~{~A~^,~}~%" (collect-cols ins-bare))
      (format t "KV:ref_x:~A~%" (if (trigger-references-column-p tr "x") "T" "NIL"))
      (format t "KV:ref_z:~A~%" (if (trigger-references-column-p tr "z") "T" "NIL"))
      (setf (gethash "tr1" (db-main-triggers db)) tr)
      (capture-err "drop_x" (lambda () (check-trigger-column-drop db "src" "x")))
      (capture-err "drop_z" (lambda () (check-trigger-column-drop db "src" "z"))))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["u_subq"], "new.x,old.y,dst.id,new.id")
        self.assertEqual(kv["u_bare"], "new.p,old.q")
        self.assertEqual(kv["ins_subq"], "new.m,new.n")
        self.assertEqual(kv["ins_bare"], "old.r,old.s")
        self.assertEqual(kv["ref_x"], "T")
        self.assertEqual(kv["ref_z"], "NIL")
        self.assertTrue(kv["drop_x"].startswith("UNSUPPORTED:"), kv["drop_x"])
        self.assertEqual(kv["drop_z"], "OK")

    def test_validate_multi_col_new_old_refs(self) -> None:
        expr = r'''
    (let ((cnames '("id" "x" "y")))
      (capture-err "upd_valid"
        (lambda ()
          (%validate-trigger-spec-cols :update nil
            (list (mk-update "dst" (list (list :multi-col '("a" "b") (mk-subq "SELECT new.x, old.y")))))
            cnames)))
      (capture-err "upd_bad_new"
        (lambda ()
          (%validate-trigger-spec-cols :update nil
            (list (mk-update "dst" (list (list :multi-col '("a" "b") (mk-subq "SELECT new.nope, old.y")))))
            cnames)))
      (capture-err "upd_bad_bare"
        (lambda ()
          (%validate-trigger-spec-cols :update nil
            (list (mk-update "dst" (list (list :multi-col '("a" "b") (p1 "SELECT new.x, old.nope")))))
            cnames)))
      (capture-err "ins_old_denied"
        (lambda ()
          (%validate-trigger-spec-cols :insert nil
            (list (mk-update "dst" (list (list :multi-col '("a" "b") (mk-subq "SELECT old.x, new.y")))))
            cnames)))
      (capture-err "del_new_denied"
        (lambda ()
          (%validate-trigger-spec-cols :delete nil
            (list (mk-update "dst" (list (list :multi-col '("a" "b") (mk-subq "SELECT new.x, old.y")))))
            cnames)))
      (capture-err "upsert_bad_new"
        (lambda ()
          (%validate-trigger-spec-cols :update nil
            (list (mk-upsert "dst" (list (list :multi-col '("a" "b") (mk-subq "SELECT new.nope, old.y")))))
            cnames)))
      (capture-err "upsert_valid"
        (lambda ()
          (%validate-trigger-spec-cols :update nil
            (list (mk-upsert "dst" (list (list :multi-col '("a" "b") (mk-subq "SELECT new.x, old.y")))))
            cnames)))
      (capture-err "upd_from_shadow_new"
        (lambda ()
          (%validate-trigger-spec-cols :delete nil
            (list (mk-update "dst" (list (list :multi-col '("a" "b") (mk-subq "SELECT new.not_a_src_col, old.y")))
                             :from "new"))
            cnames))))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["upd_valid"], "OK")
        self.assertTrue(kv["upd_bad_new"].startswith("ERR:42703:"), kv["upd_bad_new"])
        self.assertTrue(kv["upd_bad_bare"].startswith("ERR:42703:"), kv["upd_bad_bare"])
        self.assertTrue(kv["ins_old_denied"].startswith("ERR:42703:"), kv["ins_old_denied"])
        self.assertTrue(kv["del_new_denied"].startswith("ERR:42703:"), kv["del_new_denied"])
        self.assertTrue(kv["upsert_bad_new"].startswith("ERR:42703:"), kv["upsert_bad_new"])
        self.assertEqual(kv["upsert_valid"], "OK")
        self.assertEqual(kv["upd_from_shadow_new"], "OK")

    def test_malformed_and_default_entries_do_not_crash(self) -> None:
        expr = r'''
    (let* ((bad-sets (list (cons :multi-col 17)
                           (list :multi-col '("a" "b"))
                           (list :multi-col '("a" "b") (mk-subq "SELECT new.x, new.y") :extra)
                           (cons "a" :default)
                           nil
                           42))
           (u (mk-update "dst" bad-sets))
           (ins (mk-upsert "dst" bad-sets)))
      (format t "KV:scan_u:~A~%" (length (collect-cols u)))
      (format t "KV:scan_ins:~A~%" (length (collect-cols ins)))
      (capture-err "val_u"
        (lambda () (%validate-trigger-spec-cols :update nil (list u) '("id" "x" "y"))))
      (capture-err "val_ins"
        (lambda () (%validate-trigger-spec-cols :update nil (list ins) '("id" "x" "y")))))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["scan_u"], "0")
        self.assertEqual(kv["scan_ins"], "0")
        self.assertEqual(kv["val_u"], "OK")
        self.assertEqual(kv["val_ins"], "OK")

    def test_e2e_trigger_body_multi_col_update(self) -> None:
        expr = r'''
    (ex "CREATE TABLE src (id int PRIMARY KEY, x int, y int)")
    (ex "CREATE TABLE dst (id int PRIMARY KEY, a int, b int)")
    (ex "INSERT INTO dst VALUES (1, 0, 0)")
    (ex "CREATE TRIGGER tr_sync AFTER INSERT ON src FOR EACH ROW BEGIN UPDATE dst SET (a, b) = (SELECT s.x, s.y FROM src s WHERE s.id = dst.id) WHERE id = NEW.id; END")
    (ex "INSERT INTO src VALUES (1, 42, 99)")
    (format t "KV:dst:~A~%" (fmt-rows (qrows "SELECT id, a, b FROM dst ORDER BY id")))
    (capture-err "drop_x" (lambda () (ex "ALTER TABLE src DROP COLUMN x")))
    (ex "CREATE TRIGGER tr_ok_new AFTER INSERT ON src FOR EACH ROW BEGIN UPDATE dst SET (a, b) = (SELECT NEW.x, NEW.y) WHERE id = NEW.id; END")
    (capture-err "val_ok_new"
      (lambda () (validate-trigger-for-table (gethash "tr_ok_new" (db-main-triggers db))
                                             (find-table db "src"))))
    (ex "CREATE TRIGGER tr_bad AFTER INSERT ON src FOR EACH ROW BEGIN UPDATE dst SET (a, b) = (SELECT NEW.missing, NEW.y) WHERE id = NEW.id; END")
    (capture-err "bad_insert" (lambda () (ex "INSERT INTO src VALUES (2, 10, 20)")))
    (format t "KV:src_after_err:~A~%" (fmt-rows (qrows "SELECT id, x, y FROM src ORDER BY id")))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["dst"], "1,42,99")
        self.assertTrue(kv["drop_x"].startswith("UNSUPPORTED:"), kv["drop_x"])
        self.assertEqual(kv["val_ok_new"], "OK")
        self.assertEqual(kv["bad_insert"], "ERR:42703:no such column: NEW.missing")
        self.assertEqual(kv["src_after_err"], "1,42,99")


if __name__ == "__main__":
    unittest.main()
