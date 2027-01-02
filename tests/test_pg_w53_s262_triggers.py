#!/usr/bin/env python3
"""Wave 53 S262 tests: PostgreSQL trigger runtime descriptor support in triggers.lisp.

Covers:
1. Multi-event matching (:events list in :pg-trigger descriptor) with unchanged
   single-event SQLite trigger behavior and OR REPLACE support.
2. FOR EACH STATEMENT support: never fires per-row in row-level fire-trigger-phase
   or %fire-trigger-list; fires once via fire-statement-triggers (and end-to-end
   exec-insert/update/delete-triggered), including 0-row DML, timing/event
   filtering, depth limit (54001), recursion guard, and snapshot rollback.
3. EXECUTE FUNCTION/PROCEDURE dispatch hook (%invoke-pg-trigger-function):
   Lisp callback registry with full TG_* / NEW / OLD / TG_ARGV context, SQL
   catalog trigger function execution (including transition-table queries), and
   crisp sql-runtime-error / 0A000 when missing or not callable.
4. REFERENCING transition tables: call-with-transition-tables scoping with
   unwind-protect on normal exit, nesting, and error; isolation from nested
   triggers without REFERENCING; SQL SELECT from staged transition tables.
5. Existing SQLite row trigger parity (NEW/OLD, WHEN, RAISE(IGNORE/ABORT),
   recursion guard, and trigger-references-column-p safety on PG descriptors).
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
        f'      (db (open-db ":memory:"))\n'
        f'      (*pg-trigger-functions* (make-hash-table :test \'equal)))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (ex (sql) (exec-statement-1 db (p1 sql) nil))\n'
        f'         (qrows (sql) (exec-result-rows (ex sql)))\n'
        f'         (fmt-rows (rows)\n'
        f'           (format nil "~{{~A~^;~}}"\n'
        f'                   (mapcar (lambda (r)\n'
        f'                             (format nil "~{{~A~^,~}}"\n'
        f'                                     (mapcar (lambda (v)\n'
        f'                                               (if (sql-null-p v) "NULL" (format nil "~A" v)))\n'
        f'                                             r)))\n'
        f'                           rows)))\n'
        f'         (mk-pg-stmt (name tbl timing desc &key when of-columns ifne)\n'
        f'           (asql.sql::make-stmt-create-trigger\n'
        f'            :name name :table tbl :timing timing\n'
        f'            :event (car (getf (cdr desc) :events))\n'
        f'            :of-columns of-columns\n'
        f'            :when when\n'
        f'            :body-stmts desc\n'
        f'            :body-text ""\n'
        f'            :if-not-exists ifne))\n'
        f'         (capture-err (label fn)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (format t "KV:~A:OK~%" label))\n'
        f'             (sql-trigger-raise (e)\n'
        f'               (format t "KV:~A:RAISE:~A:~A~%" label (sql-trigger-raise-action e) (asql-error-message e)))\n'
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


class TestPgW53S262Triggers(unittest.TestCase):
    def test_multi_event_matching_and_or_replace(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t (id int PRIMARY KEY, v int)")
    (let ((d-multi '(:pg-trigger :for-each :row :events (:insert :update)
                                 :referencing nil :exec-func "log_fn"
                                 :exec-args ("x") :or-replace nil))
          (d-trunc '(:pg-trigger :for-each :statement :events (:insert :truncate)
                                 :referencing nil :exec-func "log_fn"
                                 :exec-args nil :or-replace t))
          (d-wrap  (list '(:pg-trigger :for-each :row :events (:delete :update)
                                       :referencing nil :exec-func "log_fn"
                                       :exec-args nil :or-replace nil))))
      (exec-create-trigger db (mk-pg-stmt "tr_multi" "t" :after d-multi))
      (capture-err "dup_no_replace"
        (lambda () (exec-create-trigger db (mk-pg-stmt "tr_multi" "t" :after d-multi))))
      (exec-create-trigger db (mk-pg-stmt "tr_multi" "t" :after d-trunc))
      (let ((tr (gethash "tr_multi" (db-main-triggers db))))
        (format t "KV:replaced_events:~{~A~^,~}~%" (trigger-events tr))
        (format t "KV:replaced_level:~A~%" (trigger-for-each tr))
        (format t "KV:m_ins:~A~%" (if (collect-triggers db "t" :insert :after) "T" "NIL"))
        (format t "KV:m_upd:~A~%" (if (collect-triggers db "t" :update :after) "T" "NIL"))
        (format t "KV:m_del:~A~%" (if (collect-triggers db "t" :delete :after) "T" "NIL"))
        (format t "KV:m_trn:~A~%" (if (collect-triggers db "t" :truncate :after) "T" "NIL"))
        (format t "KV:ref_col_safe:~A~%" (if (trigger-references-column-p tr "v") "T" "NIL")))
      ;; Direct wrapped descriptor ((:pg-trigger ...)) on asql-trigger
      (let ((wtr (make-asql-trigger :name "tr_wrap" :table "t" :timing :before
                                    :event :delete :body-stmts d-wrap)))
        (format t "KV:wrap_upd:~A~%" (if (trigger-matches-event-p wtr :update) "T" "NIL"))
        (format t "KV:wrap_del:~A~%" (if (trigger-matches-event-p wtr :delete) "T" "NIL"))
        (format t "KV:wrap_ins:~A~%" (if (trigger-matches-event-p wtr :insert) "T" "NIL")))
      ;; Plain SQLite-style single-event trigger unchanged
      (let ((str (make-asql-trigger :name "tr_single" :table "t" :timing :after
                                    :event :insert :body-stmts nil)))
        (format t "KV:single_ins:~A~%" (if (trigger-matches-event-p str :insert) "T" "NIL"))
        (format t "KV:single_upd:~A~%" (if (trigger-matches-event-p str :update) "T" "NIL"))
        (format t "KV:single_desc:~A~%" (if (pg-trigger-descriptor str) "T" "NIL"))))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertTrue(kv["dup_no_replace"].startswith("ERR:42P07:"), kv["dup_no_replace"])
        self.assertEqual(kv["replaced_events"], "INSERT,TRUNCATE")
        self.assertEqual(kv["replaced_level"], "STATEMENT")
        self.assertEqual(kv["m_ins"], "T")
        self.assertEqual(kv["m_upd"], "NIL")
        self.assertEqual(kv["m_del"], "NIL")
        self.assertEqual(kv["m_trn"], "T")
        self.assertEqual(kv["ref_col_safe"], "NIL")
        self.assertEqual(kv["wrap_upd"], "T")
        self.assertEqual(kv["wrap_del"], "T")
        self.assertEqual(kv["wrap_ins"], "NIL")
        self.assertEqual(kv["single_ins"], "T")
        self.assertEqual(kv["single_upd"], "NIL")
        self.assertEqual(kv["single_desc"], "NIL")

    def test_statement_triggers_never_fire_per_row_and_fire_once_even_on_zero_rows(self) -> None:
        expr = r'''
    (ex "CREATE TABLE items (id int PRIMARY KEY, v int)")
    (let ((events nil))
      (setf (gethash "rec_fn" *pg-trigger-functions*)
            (lambda (db ctx)
              (declare (ignore db))
              (push (format nil "~A/~A/~A/~A"
                            (getf ctx :tg-when)
                            (getf ctx :tg-level)
                            (getf ctx :tg-op)
                            (getf ctx :tg-name))
                    events)))
      (exec-create-trigger db
        (mk-pg-stmt "tr_bs" "items" :before
          '(:pg-trigger :for-each :statement :events (:insert :update :delete)
                        :referencing nil :exec-func "rec_fn" :exec-args nil :or-replace nil)))
      (exec-create-trigger db
        (mk-pg-stmt "tr_as" "items" :after
          '(:pg-trigger :for-each :statement :events (:insert :update :delete)
                        :referencing nil :exec-func "rec_fn" :exec-args nil :or-replace nil)))
      (exec-create-trigger db
        (mk-pg-stmt "tr_ar" "items" :after
          '(:pg-trigger :for-each :row :events (:insert)
                        :referencing nil :exec-func "rec_fn" :exec-args nil :or-replace nil)))
      ;; Row-level fire-trigger-phase must NOT fire statement triggers
      (fire-trigger-phase db "items" :before :insert nil nil nil #(1 10))
      (format t "KV:phase_before_stmt_count:~D~%" (length events))
      ;; Direct %fire-trigger-list must ALSO skip statement triggers
      (%fire-trigger-list db (collect-triggers db "items" :after :insert)
                          "items" :after nil nil nil #(1 10))
      (format t "KV:direct_list_after_stmt_count:~D~%" (length events))
      ;; Multi-row INSERT: before stmt once, after row 3x, after stmt once
      (setq events nil)
      (ex "INSERT INTO items VALUES (1, 10), (2, 20), (3, 30)")
      (format t "KV:ins3:~{~A~^|~}~%" (nreverse events))
      ;; 0-row UPDATE: before stmt once, after stmt once
      (setq events nil)
      (ex "UPDATE items SET v = 99 WHERE id = 999")
      (format t "KV:upd0:~{~A~^|~}~%" (nreverse events))
      ;; 0-row DELETE: before stmt once, after stmt once
      (setq events nil)
      (ex "DELETE FROM items WHERE id = 999")
      (format t "KV:del0:~{~A~^|~}~%" (nreverse events))
      ;; Depth limit check on fire-statement-triggers
      (let ((*trigger-depth* *max-trigger-depth*))
        (capture-err "depth_limit"
          (lambda () (fire-statement-triggers db "items" :after :insert))))
      ;; Recursion guard when recursive_triggers is OFF
      (setq events nil)
      (let ((*trigger-source-table* "items"))
        (fire-statement-triggers db "items" :after :insert))
      (format t "KV:rec_guard_count:~D~%" (length events)))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["phase_before_stmt_count"], "0")
        self.assertEqual(kv["direct_list_after_stmt_count"], "0")
        self.assertEqual(
            kv["ins3"],
            "BEFORE/STATEMENT/INSERT/tr_bs|"
            "AFTER/ROW/INSERT/tr_ar|"
            "AFTER/ROW/INSERT/tr_ar|"
            "AFTER/ROW/INSERT/tr_ar|"
            "AFTER/STATEMENT/INSERT/tr_as",
        )
        self.assertEqual(
            kv["upd0"],
            "BEFORE/STATEMENT/UPDATE/tr_bs|AFTER/STATEMENT/UPDATE/tr_as",
        )
        self.assertEqual(
            kv["del0"],
            "BEFORE/STATEMENT/DELETE/tr_bs|AFTER/STATEMENT/DELETE/tr_as",
        )
        self.assertTrue(kv["depth_limit"].startswith("ERR:54001:"), kv["depth_limit"])
        self.assertEqual(kv["rec_guard_count"], "0")

    def test_statement_trigger_snapshot_rollback(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t (id int PRIMARY KEY, v int)")
    (ex "CREATE TABLE log (msg text)")
    (ex "INSERT INTO t VALUES (1, 10)")
    (setf (gethash "boom_fn" *pg-trigger-functions*)
          (lambda (db ctx)
            (declare (ignore ctx))
            (exec-statement-1 db (p1 "INSERT INTO log VALUES ('should_rollback')") nil)
            (error 'sql-runtime-error :code "P0001" :message "boom")))
    (exec-create-trigger db
      (mk-pg-stmt "tr_boom" "t" :after
        '(:pg-trigger :for-each :statement :events (:insert)
                      :referencing nil :exec-func "boom_fn" :exec-args nil :or-replace nil)))
    (capture-err "stmt_boom" (lambda () (ex "INSERT INTO t VALUES (2, 20)")))
    (format t "KV:t_after:~A~%" (fmt-rows (qrows "SELECT id, v FROM t ORDER BY id")))
    (format t "KV:log_after:~A~%" (fmt-rows (qrows "SELECT msg FROM log")))
    ;; Direct fire-statement-triggers also rolls back on error
    (capture-err "direct_boom" (lambda () (fire-statement-triggers db "t" :after :insert)))
    (format t "KV:log_after_direct:~A~%" (fmt-rows (qrows "SELECT msg FROM log")))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["stmt_boom"], "ERR:P0001:boom")
        self.assertEqual(kv["t_after"], "1,10")
        self.assertEqual(kv["log_after"], "")
        self.assertEqual(kv["direct_boom"], "ERR:P0001:boom")
        self.assertEqual(kv["log_after_direct"], "")

    def test_invoke_pg_trigger_function_context_and_errors(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t (id int PRIMARY KEY, name text)")
    (ex "INSERT INTO t VALUES (1, 'alice')")
    (let ((captured nil))
      (setf (gethash "ctx_fn" *pg-trigger-functions*)
            (lambda (db ctx)
              (declare (ignore db))
              (setq captured ctx)))
      (exec-create-trigger db
        (mk-pg-stmt "tr_ctx" "t" :after
          '(:pg-trigger :for-each :row :events (:insert :update)
                        :referencing nil :exec-func "public.CTX_FN"
                        :exec-args ("arg1" "arg2") :exec-kind :procedure :or-replace nil)))
      (ex "UPDATE t SET name = 'bob' WHERE id = 1")
      (format t "KV:op:~A~%" (getf captured :tg-op))
      (format t "KV:name:~A~%" (getf captured :tg-name))
      (format t "KV:tbl:~A~%" (getf captured :tg-table-name))
      (format t "KV:when:~A~%" (getf captured :tg-when))
      (format t "KV:level:~A~%" (getf captured :tg-level))
      (format t "KV:argv:~{~A~^,~}~%" (getf captured :tg-argv))
      (format t "KV:exec_kind:~A~%" (getf captured :tg-exec-kind))
      (format t "KV:old:~A~%" (aref (getf captured :old) 1))
      (format t "KV:new:~A~%" (aref (getf captured :new) 1)))
    ;; Missing function -> crisp 0A000
    (exec-create-trigger db
      (mk-pg-stmt "tr_missing" "t" :after
        '(:pg-trigger :for-each :statement :events (:insert)
                      :referencing nil :exec-func "no_such_fn" :exec-args nil :or-replace nil)))
    (capture-err "missing_fn"
      (lambda () (fire-statement-triggers db "t" :after :insert)))
    ;; Non-callable registry entry -> crisp 0A000
    (setf (gethash "bad_fn" *pg-trigger-functions*) 42)
    (exec-create-trigger db
      (mk-pg-stmt "tr_bad" "t" :after
        '(:pg-trigger :for-each :statement :events (:update)
                      :referencing nil :exec-func "bad_fn" :exec-args nil :or-replace nil)))
    (capture-err "non_callable"
      (lambda () (fire-statement-triggers db "t" :after :update)))
    ;; Missing :exec-func -> crisp 0A000
    (exec-create-trigger db
      (mk-pg-stmt "tr_nofn" "t" :after
        '(:pg-trigger :for-each :statement :events (:delete)
                      :referencing nil :exec-func nil :exec-args nil :or-replace nil)))
    (capture-err "nil_fn"
      (lambda () (fire-statement-triggers db "t" :after :delete)))
    ;; SQL catalog function returning non-trigger -> crisp 0A000
    (ex "CREATE FUNCTION ret_int() RETURNS integer LANGUAGE sql AS $$ SELECT 1 $$")
    (exec-create-trigger db
      (mk-pg-stmt "tr_ret_int" "t" :after
        '(:pg-trigger :for-each :statement :events (:truncate)
                      :referencing nil :exec-func "ret_int" :exec-args nil :or-replace nil)))
    (capture-err "wrong_ret"
      (lambda () (fire-statement-triggers db "t" :after :truncate)))
    ;; SQL catalog function with unsupported language -> crisp 0A000
    (ex "CREATE FUNCTION pl_fn() RETURNS trigger LANGUAGE plpgsql AS $$ BEGIN RETURN NEW; END $$")
    (exec-create-trigger db
      (mk-pg-stmt "tr_pl" "t" :before
        '(:pg-trigger :for-each :statement :events (:truncate)
                      :referencing nil :exec-func "pl_fn" :exec-args nil :or-replace nil)))
    (capture-err "plpgsql_fn"
      (lambda () (fire-statement-triggers db "t" :before :truncate)))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["op"], "UPDATE")
        self.assertEqual(kv["name"], "tr_ctx")
        self.assertEqual(kv["tbl"], "t")
        self.assertEqual(kv["when"], "AFTER")
        self.assertEqual(kv["level"], "ROW")
        self.assertEqual(kv["argv"], "arg1,arg2")
        self.assertEqual(kv["exec_kind"], "PROCEDURE")
        self.assertEqual(kv["old"], "alice")
        self.assertEqual(kv["new"], "bob")
        self.assertTrue(kv["missing_fn"].startswith("ERR:0A000:"), kv["missing_fn"])
        self.assertTrue(kv["non_callable"].startswith("ERR:0A000:"), kv["non_callable"])
        self.assertTrue(kv["nil_fn"].startswith("ERR:0A000:"), kv["nil_fn"])
        self.assertTrue(kv["wrong_ret"].startswith("ERR:0A000:"), kv["wrong_ret"])
        self.assertTrue(kv["plpgsql_fn"].startswith("ERR:0A000:"), kv["plpgsql_fn"])

    def test_referencing_transition_tables_and_unwind_cleanup(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t (id int PRIMARY KEY, v int)")
    (ex "CREATE TABLE audit (tag text, cnt int, sumv int)")
    ;; Test call-with-transition-tables with plist, alist, nesting, and error cleanup
    (let ((cnames #("id" "v")))
      (call-with-transition-tables
        '(:old "old_t" :new "new_t") cnames
        '(#(1 10)) '(#(1 20) #(2 30))
        (lambda ()
          (format t "KV:outer_old:~D~%" (length (cdr (cte-lookup "old_t"))))
          (format t "KV:outer_new:~D~%" (length (cdr (cte-lookup "new_t"))))
          (capture-err "inner_err"
            (lambda ()
              (call-with-transition-tables
                '((:old-table . "inner_o")) cnames '(#(9 99)) nil
                (lambda ()
                  (format t "KV:inner_has_o:~A~%" (if (cte-lookup "inner_o") "T" "NIL"))
                  (error 'sql-runtime-error :code "P0001" :message "inner")))))
          (format t "KV:after_inner_leak:~A~%" (if (cte-lookup "inner_o") "T" "NIL"))
          (format t "KV:outer_intact:~D~%" (length (cdr (cte-lookup "new_t"))))))
      (format t "KV:after_outer_tt:~A~%" (if *trigger-transition-tables* "T" "NIL"))
      (format t "KV:after_outer_cte:~A~%" (if *cte-env* "T" "NIL")))
    ;; End-to-end SQL trigger function reading transition tables
    (ex "CREATE FUNCTION audit_ins() RETURNS trigger LANGUAGE sql AS $$ INSERT INTO audit SELECT 'INS', count(*), coalesce(sum(v), 0) FROM new_rows $$")
    (ex "CREATE FUNCTION audit_upd() RETURNS trigger LANGUAGE sql AS $$ INSERT INTO audit SELECT 'UPD_OLD', count(*), coalesce(sum(v), 0) FROM old_rows UNION ALL SELECT 'UPD_NEW', count(*), coalesce(sum(v), 0) FROM new_rows $$")
    (ex "CREATE FUNCTION audit_del() RETURNS trigger LANGUAGE sql AS $$ INSERT INTO audit SELECT 'DEL', count(*), coalesce(sum(v), 0) FROM old_rows $$")
    (exec-create-trigger db
      (mk-pg-stmt "tr_ins" "t" :after
        '(:pg-trigger :for-each :statement :events (:insert)
                      :referencing (:new-table "new_rows")
                      :exec-func "audit_ins" :exec-args nil :or-replace nil)))
    (exec-create-trigger db
      (mk-pg-stmt "tr_upd" "t" :after
        '(:pg-trigger :for-each :statement :events (:update)
                      :referencing ((:old-table "old_rows") (:new-table "new_rows"))
                      :exec-func "audit_upd" :exec-args nil :or-replace nil)))
    (exec-create-trigger db
      (mk-pg-stmt "tr_del" "t" :after
        '(:pg-trigger :for-each :statement :events (:delete)
                      :referencing ((:old . "old_rows"))
                      :exec-func "audit_del" :exec-args nil :or-replace nil)))
    (ex "INSERT INTO t VALUES (1, 10), (2, 20)")
    (ex "UPDATE t SET v = v + 5")
    (ex "DELETE FROM t WHERE id = 1")
    (ex "DELETE FROM t WHERE id = 999")
    (format t "KV:audit:~A~%" (fmt-rows (qrows "SELECT tag, cnt, sumv FROM audit")))
    (format t "KV:final_tt:~A~%" (if *trigger-transition-tables* "T" "NIL"))
    (format t "KV:final_cte:~A~%" (if *cte-env* "T" "NIL"))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["outer_old"], "1")
        self.assertEqual(kv["outer_new"], "2")
        self.assertEqual(kv["inner_has_o"], "T")
        self.assertEqual(kv["inner_err"], "ERR:P0001:inner")
        self.assertEqual(kv["after_inner_leak"], "NIL")
        self.assertEqual(kv["outer_intact"], "2")
        self.assertEqual(kv["after_outer_tt"], "NIL")
        self.assertEqual(kv["after_outer_cte"], "NIL")
        self.assertEqual(
            kv["audit"],
            "INS,2,30;UPD_OLD,2,30;UPD_NEW,2,40;DEL,1,15;DEL,0,0",
        )
        self.assertEqual(kv["final_tt"], "NIL")
        self.assertEqual(kv["final_cte"], "NIL")

    def test_nested_trigger_without_referencing_cannot_see_parent_transition_tables(self) -> None:
        expr = r'''
    (ex "CREATE TABLE a (id int PRIMARY KEY)")
    (ex "CREATE TABLE b (id int PRIMARY KEY)")
    (let ((inner-saw-parent nil))
      (setf (gethash "inner_fn" *pg-trigger-functions*)
            (lambda (db ctx)
              (declare (ignore db ctx))
              (setq inner-saw-parent (not (null (or *trigger-transition-tables* (cte-lookup "a_new")))))))
      (setf (gethash "outer_fn" *pg-trigger-functions*)
            (lambda (db ctx)
              (declare (ignore ctx))
              (let ((*trigger-source-table* "a"))
                (exec-statement-1 db (p1 "INSERT INTO b VALUES (1)") nil))
              (format t "KV:outer_still_has:~A~%" (if (cte-lookup "a_new") "T" "NIL"))))
      (exec-create-trigger db
        (mk-pg-stmt "tr_a" "a" :after
          '(:pg-trigger :for-each :statement :events (:insert)
                        :referencing (:new-table "a_new")
                        :exec-func "outer_fn" :exec-args nil :or-replace nil)))
      (exec-create-trigger db
        (mk-pg-stmt "tr_b" "b" :after
          '(:pg-trigger :for-each :statement :events (:insert)
                        :referencing nil
                        :exec-func "inner_fn" :exec-args nil :or-replace nil)))
      (ex "INSERT INTO a VALUES (10)")
      (format t "KV:inner_saw_parent:~A~%" (if inner-saw-parent "T" "NIL")))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["inner_saw_parent"], "NIL")
        self.assertEqual(kv["outer_still_has"], "T")

    def test_sqlite_row_trigger_parity(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t (id INTEGER PRIMARY KEY, v INTEGER)")
    (ex "CREATE TABLE log (op TEXT, oid INTEGER, nid INTEGER)")
    (ex "CREATE TRIGGER tr_i AFTER INSERT ON t BEGIN INSERT INTO log VALUES ('I', NULL, NEW.id); END")
    (ex "CREATE TRIGGER tr_u AFTER UPDATE ON t WHEN NEW.v > OLD.v BEGIN INSERT INTO log VALUES ('U', OLD.id, NEW.id); END")
    (ex "CREATE TRIGGER tr_skip BEFORE INSERT ON t WHEN NEW.v < 0 BEGIN SELECT RAISE(IGNORE); END")
    (ex "CREATE TRIGGER tr_d BEFORE DELETE ON t BEGIN INSERT INTO log VALUES ('D', OLD.id, NULL); END")
    (ex "INSERT INTO t VALUES (1, 10), (2, -5), (3, 30)")
    (ex "UPDATE t SET v = 5 WHERE id = 1")
    (ex "UPDATE t SET v = 50 WHERE id = 3")
    (ex "DELETE FROM t WHERE id = 1")
    (format t "KV:t:~A~%" (fmt-rows (qrows "SELECT id, v FROM t ORDER BY id")))
    (format t "KV:log:~A~%" (fmt-rows (qrows "SELECT op, oid, nid FROM log")))'''
        kv = _parse_kv(_run_lisp(expr, dialect="sqlite"))
        self.assertEqual(kv["t"], "3,50")
        self.assertEqual(kv["log"], "I,NULL,1;I,NULL,3;U,3,3;D,1,NULL")

    def test_astra_r1_fixes(self) -> None:
        expr = r'''
    (ex "CREATE TABLE a (id int PRIMARY KEY, v int)")
    (ex "CREATE TABLE b (id int PRIMARY KEY, v int)")
    (ex "CREATE TABLE log (msg text)")

    ;; Fix 1 & 6: Nested row triggers with REFERENCING stage fresh transition
    ;; tables (never reuse parent's), and triggers without REFERENCING isolate
    ;; *trigger-transition-tables* and *cte-env* BEFORE evaluating WHEN.
    (let ((inner-ref-saw-parent nil)
          (inner-ref-saw-own nil)
          (inner-noref-when-saw nil))
      (setf (gethash "inner_ref_fn" *pg-trigger-functions*)
            (lambda (db ctx)
              (declare (ignore db ctx))
              (setq inner-ref-saw-parent (not (null (cte-lookup "a_new"))))
              (setq inner-ref-saw-own (and (cte-lookup "b_new")
                                           (= (aref (first (cdr (cte-lookup "b_new"))) 1) 77)))))
      (setf (gethash "outer_ref_fn" *pg-trigger-functions*)
            (lambda (db ctx)
              (declare (ignore ctx))
              (let ((*trigger-source-table* "a"))
                (exec-statement-1 db (p1 "INSERT INTO b VALUES (1, 77)") nil))
              ;; Outer's own transition table must still be intact after nested call.
              (format t "KV:outer_after_nested:~D~%"
                      (aref (first (cdr (cte-lookup "a_new"))) 1))))
      (exec-create-trigger db
        (mk-pg-stmt "tr_a_ref" "a" :after
          '(:pg-trigger :for-each :statement :events (:insert)
                        :referencing (:new-table "a_new")
                        :exec-func "outer_ref_fn" :exec-args nil :or-replace nil)))
      (exec-create-trigger db
        (mk-pg-stmt "tr_b_ref" "b" :after
          '(:pg-trigger :for-each :row :events (:insert)
                        :referencing (:new-table "b_new")
                        :exec-func "inner_ref_fn" :exec-args nil :or-replace nil)))
      (ex "INSERT INTO a VALUES (10, 55)")
      (format t "KV:inner_ref_saw_parent:~A~%" (if inner-ref-saw-parent "T" "NIL"))
      (format t "KV:inner_ref_saw_own:~A~%" (if inner-ref-saw-own "T" "NIL"))
      ;; Fix 6: WHEN clause on nested trigger without REFERENCING cannot see parent a_new
      (let ((when-subq (asql.sql::stmt-select-where
                        (p1 "SELECT 1 WHERE EXISTS (SELECT 1 FROM a_new)"))))
        (exec-create-trigger db
          (mk-pg-stmt "tr_b_when" "b" :after
            '(:pg-trigger :for-each :statement :events (:insert)
                          :referencing nil
                          :exec-func "inner_ref_fn" :exec-args nil :or-replace nil)
            :when when-subq))
        (call-with-transition-tables
          '(:new "a_new") #("id" "v") nil '(#(10 55))
          (lambda ()
            (handler-case
                (fire-one-trigger db (gethash "tr_b_when" (db-main-triggers db))
                                  nil nil nil #("id" "v") :insert)
              (sql-runtime-error (e)
                (setq inner-noref-when-saw (asql-error-code e)))))))
      (format t "KV:noref_when_err:~A~%" inner-noref-when-saw))

    ;; Fix 2: Transition tables and *trigger-context* copy row vectors so
    ;; callbacks cannot mutate live stored rows or RETURNING results.
    (ex "CREATE TABLE m (id int PRIMARY KEY, v int)")
    (setf (gethash "mut_fn" *pg-trigger-functions*)
          (lambda (db ctx)
            (declare (ignore db))
            (when (getf ctx :new) (setf (aref (getf ctx :new) 1) 9999))
            (when (getf ctx :new-rows) (setf (aref (first (getf ctx :new-rows)) 1) 8888))
            (let ((nt (cte-lookup "m_new")))
              (when (and nt (cdr nt)) (setf (aref (first (cdr nt)) 1) 7777)))
            t))
    (exec-create-trigger db
      (mk-pg-stmt "tr_mut_row" "m" :after
        '(:pg-trigger :for-each :row :events (:insert)
                      :referencing nil :exec-func "mut_fn" :exec-args nil :or-replace nil)))
    (exec-create-trigger db
      (mk-pg-stmt "tr_mut_stmt" "m" :after
        '(:pg-trigger :for-each :statement :events (:insert)
                      :referencing (:new-table "m_new")
                      :exec-func "mut_fn" :exec-args nil :or-replace nil)))
    (let ((ret (exec-result-rows (ex "INSERT INTO m VALUES (1, 10) RETURNING id, v"))))
      (format t "KV:m_ret:~A~%" (fmt-rows ret)))
    (format t "KV:m_stored:~A~%" (fmt-rows (qrows "SELECT id, v FROM m")))

    ;; Fix 3: PG BEFORE ROW trigger returning NIL skips row; returning vector
    ;; replaces row; wrong column count raises 42601; false WHEN does NOT skip.
    (ex "CREATE TABLE br (id int PRIMARY KEY, v int)")
    (setf (gethash "br_fn" *pg-trigger-functions*)
          (lambda (db ctx)
            (declare (ignore db))
            (let* ((nr (getf ctx :new))
                   (v (aref nr 1)))
              (cond ((= v 0) nil)                    ; skip row (RETURN NULL)
                    ((= v 1) (vector (aref nr 0) 42)) ; modify row
                    ((= v 2) (vector 1 2 3))          ; wrong column count
                    (t nr)))))
    (exec-create-trigger db
      (mk-pg-stmt "tr_br" "br" :before
        '(:pg-trigger :for-each :row :events (:insert)
                      :referencing nil :exec-func "br_fn" :exec-args nil :or-replace nil)
        :when (asql.sql::stmt-select-where (p1 "SELECT 1 WHERE NEW.v < 100"))))
    (ex "INSERT INTO br VALUES (1, 0), (2, 1), (3, 200)")
    (format t "KV:br_rows:~A~%" (fmt-rows (qrows "SELECT id, v FROM br ORDER BY id")))
    (capture-err "br_bad_arity" (lambda () (ex "INSERT INTO br VALUES (4, 2)")))

    ;; Fix 4: :or-replace t rejects table mismatch with 42710 and validates
    ;; descriptor/timing/event before replacing, keeping original trigger intact.
    (capture-err "or_replace_tbl_mismatch"
      (lambda ()
        (exec-create-trigger db
          (mk-pg-stmt "tr_br" "a" :before
            '(:pg-trigger :for-each :row :events (:insert)
                          :referencing nil :exec-func "br_fn" :exec-args nil :or-replace t)))))
    (capture-err "or_replace_bad_events"
      (lambda ()
        (exec-create-trigger db
          (mk-pg-stmt "tr_br" "br" :before
            '(:pg-trigger :for-each :row :events (:bogus)
                          :referencing nil :exec-func "br_fn" :exec-args nil :or-replace t)))))
    (capture-err "or_replace_bad_level"
      (lambda ()
        (exec-create-trigger db
          (mk-pg-stmt "tr_br" "br" :before
            '(:pg-trigger :for-each :table :events (:insert)
                          :referencing nil :exec-func "br_fn" :exec-args nil :or-replace t)))))
    (format t "KV:tr_br_preserved:~A:~{~A~^,~}~%"
            (asql-trigger-table (gethash "tr_br" (db-main-triggers db)))
            (trigger-events (gethash "tr_br" (db-main-triggers db))))

    ;; Fix 5: Reject empty/missing return type, comment-only body, and
    ;; macro/special-operator symbols in *pg-trigger-functions*.
    (setf (gethash "macro_fn" *pg-trigger-functions*) 'when)
    (setf (gethash "special_fn" *pg-trigger-functions*) 'let)
    (exec-create-trigger db
      (mk-pg-stmt "tr_macro" "log" :after
        '(:pg-trigger :for-each :statement :events (:insert)
                      :referencing nil :exec-func "macro_fn" :exec-args nil :or-replace nil)))
    (capture-err "macro_err" (lambda () (fire-statement-triggers db "log" :after :insert)))
    (exec-create-trigger db
      (mk-pg-stmt "tr_special" "log" :after
        '(:pg-trigger :for-each :statement :events (:update)
                      :referencing nil :exec-func "special_fn" :exec-args nil :or-replace nil)))
    (capture-err "special_err" (lambda () (fire-statement-triggers db "log" :after :update)))
    (ex "CREATE FUNCTION comment_fn() RETURNS trigger LANGUAGE sql AS $$ -- only a comment $$")
    (exec-create-trigger db
      (mk-pg-stmt "tr_comment" "log" :after
        '(:pg-trigger :for-each :statement :events (:delete)
                      :referencing nil :exec-func "comment_fn" :exec-args nil :or-replace nil)))
    (capture-err "comment_err" (lambda () (fire-statement-triggers db "log" :after :delete)))
    (let ((ht (or (gethash db *db-functions*)
                  (setf (gethash db *db-functions*) (make-hash-table :test 'equal)))))
      (setf (gethash "no_ret_fn" ht)
            (list (make-asql-func-def :name "no_ret_fn" :return-type "" :language "sql"
                                      :body "SELECT 1"))))
    (exec-create-trigger db
      (mk-pg-stmt "tr_no_ret" "log" :after
        '(:pg-trigger :for-each :statement :events (:truncate)
                      :referencing nil :exec-func "no_ret_fn" :exec-args nil :or-replace nil)))
    (capture-err "no_ret_err" (lambda () (fire-statement-triggers db "log" :after :truncate)))

    ;; Astra r2 #1: SQL BEFORE ROW trigger returning normally must NOT skip row.
    (ex "CREATE TABLE sq (id int PRIMARY KEY, v int)")
    (ex "CREATE TABLE sq_log (msg text)")
    (ex "CREATE FUNCTION sq_audit() RETURNS trigger LANGUAGE sql AS $$ INSERT INTO sq_log VALUES ('sq_before') $$")
    (exec-create-trigger db
      (mk-pg-stmt "tr_sq_br" "sq" :before
        '(:pg-trigger :for-each :row :events (:insert)
                      :referencing nil :exec-func "sq_audit" :exec-args nil :or-replace nil)))
    (ex "INSERT INTO sq VALUES (1, 100)")
    (format t "KV:sq_rows:~A~%" (fmt-rows (qrows "SELECT id, v FROM sq")))
    (format t "KV:sq_log:~A~%" (fmt-rows (qrows "SELECT msg FROM sq_log")))

    ;; Astra r2 #2: Present but malformed :events (empty, dotted, non-list) must fail closed (42601).
    (capture-err "bad_events_nil"
      (lambda ()
        (%validate-pg-trigger-descriptor
          '(:pg-trigger :for-each :row :events nil :exec-func "sq_audit") :before :insert "tr_e1")))
    (capture-err "bad_events_atom"
      (lambda ()
        (%validate-pg-trigger-descriptor
          '(:pg-trigger :for-each :row :events :insert :exec-func "sq_audit") :before :insert "tr_e2")))
    (capture-err "bad_events_dotted"
      (lambda ()
        (%validate-pg-trigger-descriptor
          '(:pg-trigger :for-each :row :events (:insert . :update) :exec-func "sq_audit") :before :insert "tr_e3")))

    ;; Astra r2 #3: call-with-transition-tables with empty/malformed :referencing
    ;; still isolates *trigger-transition-tables* and *cte-env*.
    (call-with-transition-tables
      '(:new "outer_t") #("id" "v") nil '(#(1 2))
      (lambda ()
        (call-with-transition-tables
          '((:bogus "x")) #("id" "v") nil nil
          (lambda ()
            (format t "KV:malformed_ref_tt:~A~%" (if *trigger-transition-tables* "T" "NIL"))
            (format t "KV:malformed_ref_cte:~A~%" (if *cte-env* "T" "NIL"))))
        (format t "KV:outer_restored:~A~%" (if (cte-lookup "outer_t") "T" "NIL"))))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["inner_ref_saw_parent"], "NIL")
        self.assertEqual(kv["inner_ref_saw_own"], "T")
        self.assertEqual(kv["outer_after_nested"], "55")
        self.assertEqual(kv["noref_when_err"], "42P01")
        self.assertEqual(kv["m_ret"], "1,10")
        self.assertEqual(kv["m_stored"], "1,10")
        self.assertEqual(kv["br_rows"], "2,42;3,200")
        self.assertTrue(kv["br_bad_arity"].startswith("ERR:42601:"), kv["br_bad_arity"])
        self.assertTrue(kv["or_replace_tbl_mismatch"].startswith("ERR:42710:"), kv["or_replace_tbl_mismatch"])
        self.assertTrue(kv["or_replace_bad_events"].startswith("ERR:42601:"), kv["or_replace_bad_events"])
        self.assertTrue(kv["or_replace_bad_level"].startswith("ERR:42601:"), kv["or_replace_bad_level"])
        self.assertEqual(kv["tr_br_preserved"], "br:INSERT")
        self.assertTrue(kv["macro_err"].startswith("ERR:0A000:"), kv["macro_err"])
        self.assertTrue(kv["special_err"].startswith("ERR:0A000:"), kv["special_err"])
        self.assertTrue(kv["comment_err"].startswith("ERR:0A000:"), kv["comment_err"])
        self.assertTrue(kv["no_ret_err"].startswith("ERR:0A000:"), kv["no_ret_err"])
        self.assertEqual(kv["sq_rows"], "1,100")
        self.assertEqual(kv["sq_log"], "sq_before")
        self.assertTrue(kv["bad_events_nil"].startswith("ERR:42601:"), kv["bad_events_nil"])
        self.assertTrue(kv["bad_events_atom"].startswith("ERR:42601:"), kv["bad_events_atom"])
        self.assertTrue(kv["bad_events_dotted"].startswith("ERR:42601:"), kv["bad_events_dotted"])
        self.assertEqual(kv["malformed_ref_tt"], "NIL")
        self.assertEqual(kv["malformed_ref_cte"], "NIL")
        self.assertEqual(kv["outer_restored"], "T")


if __name__ == "__main__":
    unittest.main()
