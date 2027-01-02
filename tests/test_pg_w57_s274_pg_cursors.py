#!/usr/bin/env python3
"""Wave 57 S274 tests: src/exec/pg-cursors.lisp (FETCH / MOVE / CLOSE).

Exercises `exec-fetch`, `exec-move`, `exec-close`, `pg-close-all-cursors`, and
the exported lifecycle hooks (`pg-cursor-on-declare`, `pg-cursor-on-tx-commit`,
`pg-cursor-on-tx-rollback`, `pg-cursor-on-savepoint`,
`pg-cursor-on-savepoint-rollback`, `pg-cursor-on-release-savepoint`) against
`*db-pg-cursors*` populated via `stmt-declare-cursor` ASTs.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_test(body: str, dialect: str = "pg") -> str:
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
        f'(let* ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'       (db (open-db ":memory:")))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (ex (sql) (execute-sql db sql))\n'
        f'         (ex-ast (ast) (exec-statement-1 db ast nil))\n'
        f'         (tx-begin () (ex "BEGIN"))\n'
        f'         (tx-commit () (prog1 (ex "COMMIT") (pg-cursor-on-tx-commit db)))\n'
        f'         (tx-rollback () (prog1 (ex "ROLLBACK") (pg-cursor-on-tx-rollback db)))\n'
        f'         (sp (name)\n'
        f'           (ex (format nil "SAVEPOINT ~A" name))\n'
        f'           (pg-cursor-on-savepoint db name))\n'
        f'         (sp-rollback (name)\n'
        f'           (ex (format nil "ROLLBACK TO SAVEPOINT ~A" name))\n'
        f'           (pg-cursor-on-savepoint-rollback db name))\n'
        f'         (sp-release (name)\n'
        f'           (ex (format nil "RELEASE SAVEPOINT ~A" name))\n'
        f'           (pg-cursor-on-release-savepoint db name))\n'
        f'         (decl (name opts sql &optional params)\n'
        f'           (let ((q (p1 sql)))\n'
        f'             (pg-cursor-on-declare db name opts q params)))\n'
        f'         (assert-true (cond msg)\n'
        f'           (unless cond (error "ASSERT-TRUE failed: ~A" msg)))\n'
        f'         (assert-eq (a b msg)\n'
        f'           (unless (equal a b)\n'
        f'             (error "ASSERT-EQ failed (~A): got ~S, expected ~S" msg a b)))\n'
        f'         (assert-fetch (res cols rows tag msg)\n'
        f'           (assert-eq (exec-result-command-p res) t (concatenate \'string msg " command-p"))\n'
        f'           (assert-eq (exec-result-columns res) cols (concatenate \'string msg " cols"))\n'
        f'           (assert-eq (exec-result-rows res) rows (concatenate \'string msg " rows"))\n'
        f'           (assert-eq (exec-result-tag res) tag (concatenate \'string msg " tag")))\n'
        f'         (assert-move (res tag msg)\n'
        f'           (assert-eq (exec-result-command-p res) t (concatenate \'string msg " command-p"))\n'
        f'           (assert-eq (exec-result-columns res) nil (concatenate \'string msg " cols"))\n'
        f'           (assert-eq (exec-result-rows res) nil (concatenate \'string msg " rows"))\n'
        f'           (assert-eq (exec-result-tag res) tag (concatenate \'string msg " tag")))\n'
        f'         (assert-err (fn code msg)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-ERR failed (~A): no error raised" msg))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (unless (string= (asql-error-code e) code)\n'
        f'                 (error "ASSERT-ERR failed (~A): got ~A (~A), expected ~A"\n'
        f'                        msg (asql-error-code e) (asql-error-message e) code)))))\n'
        f'         (assert-unsup (fn msg)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-UNSUP failed (~A): no error raised" msg))\n'
        f'             (sql-unsupported-error () t))))\n'
        f'  (declare (ignorable #\'p1 #\'ex #\'ex-ast #\'tx-begin #\'tx-commit #\'tx-rollback\n'
        f'                      #\'sp #\'sp-rollback #\'sp-release #\'decl #\'assert-true #\'assert-eq\n'
        f'                      #\'assert-fetch #\'assert-move #\'assert-err #\'assert-unsup))\n'
        f'{body}\n'
        f'  (format t "OK~%")))\n'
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
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


class TestPgW57S274PgCursors(unittest.TestCase):
    def test_exports_present(self) -> None:
        out = _run_test(
            """
            (dolist (name '("EXEC-FETCH" "EXEC-MOVE" "EXEC-CLOSE" "PG-CLOSE-ALL-CURSORS"
                            "PG-CURSOR-ON-DECLARE" "PG-CURSOR-ON-TX-COMMIT"
                            "PG-CURSOR-ON-TX-ROLLBACK" "PG-CURSOR-ON-SAVEPOINT"
                            "PG-CURSOR-ON-SAVEPOINT-ROLLBACK" "PG-CURSOR-ON-RELEASE-SAVEPOINT"))
              (multiple-value-bind (sym status) (find-symbol name :asql.exec)
                (assert-true sym (format nil "symbol ~A exists" name))
                (assert-eq status :external (format nil "symbol ~A exported" name))
                (assert-true (fboundp sym) (format nil "symbol ~A fboundp" name))))
            """
        )
        self.assertIn("OK", out)

    def test_fetch_directions_and_pg17_boundaries(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t (id INT)")
            (ex "INSERT INTO t VALUES (1), (2), (3), (4), (5)")
            (tx-begin)
            (decl "C1" '(:scroll t) "SELECT id FROM t ORDER BY id")

            ;; Exact PG 17.12 sequence
            (assert-fetch (exec-fetch db '(:fetch :next nil "c1") nil)
                          '("id") '((1)) "FETCH 1" "next 1")
            (assert-fetch (exec-fetch db '(:fetch nil nil " C1 ") nil)
                          '("id") '((2)) "FETCH 1" "default dir next 2")
            (assert-fetch (exec-fetch db '(:fetch :prior nil "c1") nil)
                          '("id") '((1)) "FETCH 1" "prior -> 1")
            (assert-fetch (exec-fetch db '(:fetch :prior nil "c1") nil)
                          '("id") nil "FETCH 0" "prior before start")
            (assert-fetch (exec-fetch db '(:fetch :prior nil "c1") nil)
                          '("id") nil "FETCH 0" "prior stays before start")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "c1") nil)
                          '("id") '((1)) "FETCH 1" "next from before start")
            (assert-fetch (exec-fetch db '(:fetch :first nil "c1") nil)
                          '("id") '((1)) "FETCH 1" "first")
            (assert-fetch (exec-fetch db '(:fetch :last nil "c1") nil)
                          '("id") '((5)) "FETCH 1" "last")
            (assert-fetch (exec-fetch db '(:fetch :next nil "c1") nil)
                          '("id") nil "FETCH 0" "next past EOF")
            (assert-fetch (exec-fetch db '(:fetch :prior nil "c1") nil)
                          '("id") '((5)) "FETCH 1" "prior from EOF")
            (assert-fetch (exec-fetch db '(:fetch :absolute 0 "c1") nil)
                          '("id") nil "FETCH 0" "abs 0")
            (assert-fetch (exec-fetch db '(:fetch :next nil "c1") nil)
                          '("id") '((1)) "FETCH 1" "next after abs 0")
            (assert-fetch (exec-fetch db '(:fetch :absolute 3 "c1") nil)
                          '("id") '((3)) "FETCH 1" "abs 3")
            (assert-fetch (exec-fetch db '(:fetch :absolute -1 "c1") nil)
                          '("id") '((5)) "FETCH 1" "abs -1")
            (assert-fetch (exec-fetch db '(:fetch :absolute -10 "c1") nil)
                          '("id") nil "FETCH 0" "abs -10")
            (assert-fetch (exec-fetch db '(:fetch :next nil "c1") nil)
                          '("id") '((1)) "FETCH 1" "next after abs -10")
            (assert-fetch (exec-fetch db '(:fetch :absolute 10 "c1") nil)
                          '("id") nil "FETCH 0" "abs 10")
            (assert-fetch (exec-fetch db '(:fetch :prior nil "c1") nil)
                          '("id") '((5)) "FETCH 1" "prior after abs 10")
            (assert-fetch (exec-fetch db '(:fetch :relative 0 "c1") nil)
                          '("id") '((5)) "FETCH 1" "rel 0 on row 5")
            (assert-fetch (exec-fetch db '(:fetch :relative 1 "c1") nil)
                          '("id") nil "FETCH 0" "rel 1 past EOF")
            (assert-fetch (exec-fetch db '(:fetch :relative 2 "c1") nil)
                          '("id") nil "FETCH 0" "rel 2 past EOF")
            (assert-fetch (exec-fetch db '(:fetch :relative -2 "c1") nil)
                          '("id") '((4)) "FETCH 1" "rel -2 from EOF")
            (assert-fetch (exec-fetch db '(:fetch :relative -10 "c1") nil)
                          '("id") nil "FETCH 0" "rel -10 before start")
            (assert-fetch (exec-fetch db '(:fetch :forward 2 "c1") nil)
                          '("id") '((1) (2)) "FETCH 2" "forward 2")
            (assert-fetch (exec-fetch db '(:fetch :forward 0 "c1") nil)
                          '("id") '((2)) "FETCH 1" "forward 0")
            (assert-fetch (exec-fetch db '(:fetch :backward 0 "c1") nil)
                          '("id") '((2)) "FETCH 1" "backward 0")
            (assert-fetch (exec-fetch db '(:fetch :backward 1 "c1") nil)
                          '("id") '((1)) "FETCH 1" "backward 1")
            (assert-fetch (exec-fetch db '(:fetch :backward 10 "c1") nil)
                          '("id") nil "FETCH 0" "backward 10")
            (assert-fetch (exec-fetch db '(:fetch :forward :all "c1") nil)
                          '("id") '((1) (2) (3) (4) (5)) "FETCH 5" "forward all")
            (assert-fetch (exec-fetch db '(:fetch :backward :all "c1") nil)
                          '("id") '((5) (4) (3) (2) (1)) "FETCH 5" "backward all")
            (assert-fetch (exec-fetch db '(:fetch :all nil "c1") nil)
                          '("id") '((1) (2) (3) (4) (5)) "FETCH 5" "all")

            ;; Exact FORWARD 5 vs FORWARD 6 vs FORWARD ALL edge from PG 17.12
            (assert-fetch (exec-fetch db '(:fetch :absolute 0 "c1") nil)
                          '("id") nil "FETCH 0" "reset abs 0")
            (assert-fetch (exec-fetch db '(:fetch :forward 5 "c1") nil)
                          '("id") '((1) (2) (3) (4) (5)) "FETCH 5" "forward 5 exact")
            (assert-fetch (exec-fetch db '(:fetch :prior nil "c1") nil)
                          '("id") '((4)) "FETCH 1" "prior after exact forward 5")
            (assert-fetch (exec-fetch db '(:fetch :absolute 0 "c1") nil)
                          '("id") nil "FETCH 0" "reset abs 0 #2")
            (assert-fetch (exec-fetch db '(:fetch :forward 6 "c1") nil)
                          '("id") '((1) (2) (3) (4) (5)) "FETCH 5" "forward 6 past EOF")
            (assert-fetch (exec-fetch db '(:fetch :prior nil "c1") nil)
                          '("id") '((5)) "FETCH 1" "prior after forward 6")

            ;; Negative FORWARD/BACKWARD counts
            (assert-fetch (exec-fetch db '(:fetch :absolute 0 "c1") nil)
                          '("id") nil "FETCH 0" "reset abs 0 #3")
            (assert-fetch (exec-fetch db '(:fetch :forward 3 "c1") nil)
                          '("id") '((1) (2) (3)) "FETCH 3" "forward 3")
            (assert-fetch (exec-fetch db '(:fetch :forward -2 "c1") nil)
                          '("id") '((2) (1)) "FETCH 2" "forward -2")
            (assert-fetch (exec-fetch db '(:fetch :relative 0 "c1") nil)
                          '("id") '((1)) "FETCH 1" "rel 0 after forward -2")
            (assert-fetch (exec-fetch db '(:fetch :backward -1 "c1") nil)
                          '("id") '((2)) "FETCH 1" "backward -1")
            (assert-fetch (exec-fetch db '(:fetch :relative 0 "c1") nil)
                          '("id") '((2)) "FETCH 1" "rel 0 after backward -1")

            ;; MOVE sequence matching live PG 17.12
            (assert-fetch (exec-fetch db '(:fetch :absolute 6 "c1") nil)
                          '("id") nil "FETCH 0" "abs 6 EOF")
            (assert-fetch (exec-fetch db '(:fetch :backward 2 "c1") nil)
                          '("id") '((5) (4)) "FETCH 2" "backward 2 from EOF")
            (assert-fetch (exec-fetch db '(:fetch :forward 2 "c1") nil)
                          '("id") '((5)) "FETCH 1" "forward 2 near EOF")
            (assert-move (exec-move db '(:move :forward 2 "c1") nil) "MOVE 0" "move forward 2 at EOF")
            (assert-fetch (exec-fetch db '(:fetch :relative 0 "c1") nil)
                          '("id") nil "FETCH 0" "rel 0 at EOF")
            (assert-move (exec-move db '(:move :absolute 0 "c1") nil) "MOVE 0" "move abs 0")
            (assert-move (exec-move db '(:move :next nil "c1") nil) "MOVE 1" "move next")
            (assert-move (exec-move db '(:move :last nil "c1") nil) "MOVE 1" "move last")
            (assert-move (exec-move db '(:move :next nil "c1") nil) "MOVE 0" "move next at EOF")
            (assert-move (exec-move db '(:move :backward 2 "c1") nil) "MOVE 2" "move backward 2")
            (assert-move (exec-move db '(:move :backward 0 "c1") nil) "MOVE 1" "move backward 0")
            (assert-move (exec-move db '(:move :forward 0 "c1") nil) "MOVE 1" "move forward 0")
            (assert-move (exec-move db '(:move :forward :all "c1") nil) "MOVE 1" "move forward all from row 4")
            (assert-move (exec-move db '(:move :backward :all "c1") nil) "MOVE 5" "move backward all from EOF")

            ;; Empty table cursor
            (ex "CREATE TABLE empty_t (id INT)")
            (decl "ce" '(:scroll t) "SELECT id FROM empty_t")
            (assert-fetch (exec-fetch db '(:fetch :first nil "ce") nil) '("id") nil "FETCH 0" "empty first")
            (assert-fetch (exec-fetch db '(:fetch :last nil "ce") nil) '("id") nil "FETCH 0" "empty last")
            (assert-fetch (exec-fetch db '(:fetch :next nil "ce") nil) '("id") nil "FETCH 0" "empty next")
            (assert-fetch (exec-fetch db '(:fetch :prior nil "ce") nil) '("id") nil "FETCH 0" "empty prior")
            (assert-fetch (exec-fetch db '(:fetch :all nil "ce") nil) '("id") nil "FETCH 0" "empty all")
            (assert-fetch (exec-fetch db '(:fetch :backward :all "ce") nil) '("id") nil "FETCH 0" "empty backward all")
            (tx-rollback)
            (assert-eq (gethash db *db-pg-cursor-states*) nil "states cleared immediately on rollback")
            """
        )
        self.assertIn("OK", out)

    def test_snapshot_hold_savepoints_noscroll_isolation_and_cas(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t (id INT, label TEXT)")
            (ex "INSERT INTO t VALUES (1, 'a'), (2, 'b'), (3, 'c')")

            ;; Case-sensitive equality check: negative control proving assert-eq rejects mismatch
            (let ((rejected nil))
              (handler-case
                  (assert-eq "FETCH 1" "fetch 1" "must reject case mismatch")
                (simple-error () (setq rejected t)))
              (assert-true rejected "assert-eq rejects case mismatch"))

            ;; Failed DECLARE leaves neither def nor state registered (atomic DECLARE, F1)
            (tx-begin)
            (let ((failed nil))
              (handler-case
                  (decl "c_bad_div" nil "SELECT 1/0")
                (error () (setq failed t)))
              (assert-true failed "SELECT 1/0 failed during DECLARE")
              (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "c_bad_div") nil))
                          "34000" "failed div DECLARE leaves no cursor"))
            (let ((failed nil))
              (handler-case
                  (decl "c_bad_tbl" nil "SELECT id FROM no_such_tbl")
                (error () (setq failed t)))
              (assert-true failed "missing table failed during DECLARE")
              (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "c_bad_tbl") nil))
                          "34000" "failed missing-table DECLARE leaves no cursor"))
            (decl "c_dup" nil "SELECT id FROM t ORDER BY id")
            (assert-err (lambda () (decl "c_dup" nil "SELECT id FROM t ORDER BY id"))
                        "42P03" "duplicate DECLARE rejected")
            (tx-rollback)

            ;; Missing cursor -> 34000
            (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "missing") nil)) "34000" "fetch missing")
            (assert-err (lambda () (exec-move db '(:move :next 1 "missing") nil)) "34000" "move missing")
            (assert-err (lambda () (exec-close db '(:close "missing"))) "34000" "close missing")

            ;; Malformed counts / statements -> 42601
            (assert-err (lambda () (exec-fetch db '(:fetch :absolute "x" "missing") nil)) "42601" "bad abs count")
            (assert-err (lambda () (exec-fetch db '(:fetch :relative nil "missing") nil)) "42601" "missing rel count")
            (assert-err (lambda () (exec-close db '(:close ""))) "42601" "empty close name")

            ;; CLOSE and CLOSE ALL
            (tx-begin)
            (decl "c_a" nil "SELECT id FROM t ORDER BY id")
            (decl "c_b" nil "SELECT id FROM t ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "c_a") nil) '("id") '((1)) "FETCH 1" "c_a row 1")
            (let ((r (exec-close db '(:close "C_A"))))
              (assert-eq (exec-result-command-p r) t "close cmd-p")
              (assert-eq (exec-result-tag r) "CLOSE CURSOR" "close tag"))
            (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "c_a") nil)) "34000" "c_a closed")
            (assert-err (lambda () (exec-close db '(:close "c_a"))) "34000" "double close")
            (assert-eq (exec-result-tag (exec-close db '(:close :all))) "CLOSE CURSOR" "close all tag")
            (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "c_b") nil)) "34000" "c_b closed by ALL")
            (assert-eq (gethash db *db-pg-cursor-states*) nil "states cleared on close all")
            (tx-commit)
            (assert-eq (gethash db *db-pg-cursor-states*) nil "states empty on commit")

            ;; DECLARE-time snapshot: post-DECLARE INSERT is NOT visible!
            (tx-begin)
            (decl "csnap" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (ex "INSERT INTO t VALUES (4, 'd')")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "csnap") nil)
                          '("id") '((1)) "FETCH 1" "csnap row 1")
            (ex "INSERT INTO t VALUES (5, 'e')")
            (assert-fetch (exec-fetch db '(:fetch :forward :all "csnap") nil)
                          '("id") '((2) (3)) "FETCH 2" "csnap sees only DECLARE-time snapshot")
            (tx-rollback)
            (assert-eq (gethash db *db-pg-cursor-states*) nil "csnap cleared on rollback")

            ;; DECLARE-time params captured (different params passed at FETCH are ignored)
            (tx-begin)
            (decl "cp" nil "SELECT id FROM t WHERE id >= $1 ORDER BY id" #(2))
            (assert-fetch (exec-fetch db '(:fetch :all nil "cp") #(99))
                          '("id") '((2) (3)) "FETCH 2" "DECLARE-time params used")
            (tx-rollback)

            ;; WITH HOLD survives COMMIT -> BEGIN -> FETCH preserving exact position
            (tx-begin)
            (decl "ch" '(:hold t :scroll t) "SELECT id, label FROM t ORDER BY id")
            (decl "cn" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "ch") nil)
                          '("id" "label") '((1 "a")) "FETCH 1" "ch before commit")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "cn") nil)
                          '("id") '((1)) "FETCH 1" "cn before commit")
            (tx-commit)
            (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "cn") nil))
                        "34000" "non-HOLD gone after COMMIT")
            (assert-eq (hash-table-count (gethash db *db-pg-cursor-states*)) 1
                       "only WITH HOLD state survives COMMIT")
            (tx-begin)
            (assert-fetch (exec-fetch db '(:fetch :next 1 "ch") nil)
                          '("id" "label") '((2 "b")) "FETCH 1" "WITH HOLD keeps pos across COMMIT->BEGIN")
            (tx-rollback)
            (assert-fetch (exec-fetch db '(:fetch :next 1 "ch") nil)
                          '("id" "label") '((3 "c")) "FETCH 1" "pre-TX WITH HOLD survives ROLLBACK")
            (assert-eq (exec-result-tag (exec-close db '(:close "ch"))) "CLOSE CURSOR" "close ch")
            (assert-eq (gethash db *db-pg-cursor-states*) nil "states empty after closing ch")

            ;; ROLLBACK of held cursor declared in TX does NOT resurrect stale state on identical re-DECLARE
            (tx-begin)
            (decl "chr" '(:hold t :scroll t) "SELECT id FROM t ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "chr") nil)
                          '("id") '((1)) "FETCH 1" "chr in tx")
            (tx-rollback)
            (assert-eq (gethash db *db-pg-cursor-states*) nil "tx-local WITH HOLD cleared on rollback")
            (decl "chr" '(:hold t :scroll t) "SELECT id FROM t ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "chr") nil)
                          '("id") '((1)) "FETCH 1" "identical re-DECLARE starts fresh")
            (exec-close db '(:close "chr"))

            ;; SAVEPOINT + movement + CLOSE + new cursor + ROLLBACK TO SAVEPOINT + RELEASE
            (tx-begin)
            (decl "s_keep" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (decl "s_close" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "s_keep") nil) '("id") '((1)) "FETCH 1" "s_keep at 1")
            (sp "sp1")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "s_keep") nil) '("id") '((2)) "FETCH 1" "s_keep moved to 2")
            (exec-close db '(:close "s_close"))
            (decl "s_new" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (sp-rollback "sp1")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "s_keep") nil)
                          '("id") '((3)) "FETCH 1" "surviving cursor keeps moved pos")
            (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "s_close") nil))
                        "34000" "closed cursor NOT resurrected by rollback to savepoint")
            (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "s_new") nil))
                        "34000" "cursor declared after savepoint dropped")
            (sp-release "sp1")
            (assert-eq (gethash db *db-pg-cursor-savepoints*) nil "savepoint stack empty after release")
            (tx-rollback)

            ;; CLOSE ALL inside savepoint preserves savepoint bookkeeping (F2)
            (tx-begin)
            (decl "ca_a" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (sp "sp_all")
            (assert-eq (exec-result-tag (exec-close db '(:close :all))) "CLOSE CURSOR" "close all in sp")
            (assert-true (gethash db *db-pg-cursor-savepoints*) "savepoint stack preserved on CLOSE ALL")
            (decl "ca_b" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (sp-rollback "sp_all")
            (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "ca_a") nil))
                        "34000" "ca_a stays closed after CLOSE ALL + ROLLBACK TO")
            (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "ca_b") nil))
                        "34000" "ca_b dropped by ROLLBACK TO")
            (assert-true (gethash db *db-pg-cursor-savepoints*) "sp_all stays on stack after rollback-to")
            (tx-rollback)

            ;; F3: surviving state missing from *db-pg-cursors* has its def rebuilt on rollback
            (tx-begin)
            (decl "f3_sp" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (sp "sp_f3")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "f3_sp") nil) '("id") '((1)) "FETCH 1" "f3_sp row 1")
            (remhash db *db-pg-cursors*)
            (pg-cursor-on-savepoint-rollback db "sp_f3")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "f3_sp") nil)
                          '("id") '((2)) "FETCH 1" "f3_sp def rebuilt on savepoint rollback")
            (tx-rollback)

            (decl "f3_hold" '(:hold t :scroll t) "SELECT id FROM t ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "f3_hold") nil) '("id") '((1)) "FETCH 1" "f3_hold row 1")
            (tx-begin)
            (remhash db *db-pg-cursors*)
            (tx-rollback)
            (assert-fetch (exec-fetch db '(:fetch :next 1 "f3_hold") nil)
                          '("id") '((2)) "FETCH 1" "f3_hold def rebuilt on tx rollback")
            (exec-close db '(:close "f3_hold"))

            ;; NO SCROLL position-aware checks (verified against live PG 17.12)
            (ex "INSERT INTO t VALUES (4, 'd'), (5, 'e')")
            (tx-begin)
            (decl "cns" '(:no-scroll t) "SELECT id FROM t ORDER BY id")
            ;; Zero-count ops before first row (pos = -1)
            (assert-fetch (exec-fetch db '(:fetch :forward 0 "cns") nil) '("id") nil "FETCH 0" "no-scroll FETCH FORWARD 0 at -1")
            (assert-fetch (exec-fetch db '(:fetch :backward 0 "cns") nil) '("id") nil "FETCH 0" "no-scroll FETCH BACKWARD 0 at -1")
            (assert-fetch (exec-fetch db '(:fetch :relative 0 "cns") nil) '("id") nil "FETCH 0" "no-scroll FETCH RELATIVE 0 at -1")
            (assert-move (exec-move db '(:move :forward 0 "cns") nil) "MOVE 0" "no-scroll MOVE FORWARD 0 at -1")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "cns") nil) '("id") '((1)) "FETCH 1" "no-scroll next -> 1")
            (assert-err (lambda () (exec-fetch db '(:fetch :prior 1 "cns") nil)) "55000" "no-scroll prior")
            (assert-err (lambda () (exec-fetch db '(:fetch :first 1 "cns") nil)) "55000" "no-scroll first")
            (assert-err (lambda () (exec-fetch db '(:fetch :last 1 "cns") nil)) "55000" "no-scroll last")
            (assert-err (lambda () (exec-fetch db '(:fetch :backward 1 "cns") nil)) "55000" "no-scroll backward")
            (assert-err (lambda () (exec-fetch db '(:fetch :relative -1 "cns") nil)) "55000" "no-scroll rel -1")
            (assert-err (lambda () (exec-fetch db '(:fetch :absolute 1 "cns") nil)) "55000" "no-scroll abs 1 from row 1")
            (assert-err (lambda () (exec-fetch db '(:fetch :absolute 0 "cns") nil)) "55000" "no-scroll abs 0 from row 1")
            (assert-err (lambda () (exec-fetch db '(:fetch :absolute -1 "cns") nil)) "55000" "no-scroll abs -1")
            (assert-err (lambda () (exec-fetch db '(:fetch :forward 0 "cns") nil)) "55000" "no-scroll FETCH FORWARD 0")
            (assert-err (lambda () (exec-fetch db '(:fetch :backward 0 "cns") nil)) "55000" "no-scroll FETCH BACKWARD 0")
            (assert-err (lambda () (exec-fetch db '(:fetch :relative 0 "cns") nil)) "55000" "no-scroll FETCH RELATIVE 0")
            (assert-move (exec-move db '(:move :forward 0 "cns") nil) "MOVE 1" "no-scroll MOVE FORWARD 0")
            (assert-move (exec-move db '(:move :backward 0 "cns") nil) "MOVE 1" "no-scroll MOVE BACKWARD 0")
            (assert-move (exec-move db '(:move :relative 0 "cns") nil) "MOVE 1" "no-scroll MOVE RELATIVE 0")
            (assert-fetch (exec-fetch db '(:fetch :absolute 3 "cns") nil) '("id") '((3)) "FETCH 1" "no-scroll FETCH ABSOLUTE 3 from row 1")
            (assert-move (exec-move db '(:move :absolute 5 "cns") nil) "MOVE 1" "no-scroll MOVE ABSOLUTE 5 from row 3")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "cns") nil) '("id") nil "FETCH 0" "no-scroll next at EOF")
            ;; Zero-count ops at EOF (pos = n)
            (assert-fetch (exec-fetch db '(:fetch :forward 0 "cns") nil) '("id") nil "FETCH 0" "no-scroll FETCH FORWARD 0 at EOF")
            (assert-fetch (exec-fetch db '(:fetch :backward 0 "cns") nil) '("id") nil "FETCH 0" "no-scroll FETCH BACKWARD 0 at EOF")
            (assert-fetch (exec-fetch db '(:fetch :relative 0 "cns") nil) '("id") nil "FETCH 0" "no-scroll FETCH RELATIVE 0 at EOF")
            (assert-move (exec-move db '(:move :forward 0 "cns") nil) "MOVE 0" "no-scroll MOVE FORWARD 0 at EOF")
            (tx-rollback)

            ;; Mutating a fetched row does not mutate cached cursor rows
            (tx-begin)
            (decl "cim" '(:scroll t) "SELECT id, label FROM t ORDER BY id")
            (let* ((res (exec-fetch db '(:fetch :next 1 "cim") nil))
                   (row (first (exec-result-rows res))))
              (setf (char (second row) 0) #\\Z)
              (setf (first row) 999))
            (assert-fetch (exec-fetch db '(:fetch :relative 0 "cim") nil)
                          '("id" "label") '((1 "a")) "FETCH 1" "cached row immutable after caller mutation")
            (tx-rollback)

            ;; Identically named cursors in two separate DB instances are isolated
            (let ((db2 (open-db ":memory:")))
              (execute-sql db2 "CREATE TABLE t (id INT)")
              (execute-sql db2 "INSERT INTO t VALUES (100), (200)")
              (tx-begin)
              (execute-sql db2 "BEGIN")
              (decl "shared_name" '(:scroll t) "SELECT id FROM t ORDER BY id")
              (let ((q2 (p1 "SELECT id FROM t ORDER BY id")))
                (pg-cursor-on-declare db2 "shared_name" '(:scroll t) q2 nil))
              (assert-fetch (exec-fetch db '(:fetch :next 1 "shared_name") nil)
                            '("id") '((1)) "FETCH 1" "db1 cursor")
              (assert-fetch (exec-fetch db2 '(:fetch :next 1 "shared_name") nil)
                            '("id") '((100)) "FETCH 1" "db2 cursor isolated")
              (pg-close-all-cursors db2)
              (assert-fetch (exec-fetch db '(:fetch :next 1 "shared_name") nil)
                            '("id") '((2)) "FETCH 1" "db1 unaffected by db2 close-all")
              (tx-rollback))

            ;; Optimistic generation check rejects stale publish and returns :retry with live copy
            (tx-begin)
            (decl "ccas" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (let* ((cur-def (gethash "ccas" (gethash db *db-pg-cursors*)))
                   (stale (copy-pg-cursor-state (gethash "ccas" (gethash db *db-pg-cursor-states*)))))
              ;; Advance real cursor 0 -> 1
              (assert-fetch (exec-fetch db '(:fetch :next 1 "ccas") nil) '("id") '((1)) "FETCH 1" "advance real")
              (let ((candidate (copy-pg-cursor-state stale)))
                (setf (pg-cursor-state-pos candidate) 4
                      (pg-cursor-state-generation candidate) 1)
                (multiple-value-bind (status retry-st)
                    (with-type-catalog-lock
                      (%pg-cursor-publish-step-locked db "ccas" cur-def stale candidate t))
                  (assert-eq status :retry "stale generation triggers :retry")
                  (assert-eq (pg-cursor-state-pos retry-st) 0 "retry returns live pos")
                  (assert-eq (pg-cursor-state-generation retry-st) 1 "retry returns live gen")))
              ;; Real position unchanged after rejected stale publish
              (assert-fetch (exec-fetch db '(:fetch :next 1 "ccas") nil) '("id") '((2)) "FETCH 1" "no lost update")
              ;; F4: replacing cursor with a different id causes :missing (never retries onto new instance)
              (exec-close db '(:close "ccas"))
              (decl "ccas" '(:scroll t) "SELECT id FROM t ORDER BY id")
              (let ((new-def (gethash "ccas" (gethash db *db-pg-cursors*)))
                    (candidate (copy-pg-cursor-state stale)))
                (setf (pg-cursor-state-def candidate) new-def
                      (pg-cursor-state-pos candidate) 2
                      (pg-cursor-state-generation candidate) 1)
                (multiple-value-bind (status retry-st)
                    (with-type-catalog-lock
                      (%pg-cursor-publish-step-locked db "ccas" new-def stale candidate t))
                  (assert-eq status :missing "replaced cursor id returns :missing")
                  (assert-eq retry-st nil "replaced cursor id returns nil retry-state"))))
            (tx-rollback)

            ;; pg-close-all-cursors clears cursors, states, and savepoints
            (tx-begin)
            (decl "cx" nil "SELECT id FROM t ORDER BY id")
            (sp "sx")
            (pg-close-all-cursors db)
            (assert-eq (gethash db *db-pg-cursors*) nil "pg-close-all clears cursors")
            (assert-eq (gethash db *db-pg-cursor-states*) nil "pg-close-all clears states")
            (assert-eq (gethash db *db-pg-cursor-savepoints*) nil "pg-close-all clears savepoints")
            (tx-rollback)
            """
        )
        self.assertIn("OK", out)

    def test_sqlite_dialect_rejected(self) -> None:
        out = _run_test(
            """
            (assert-unsup (lambda () (exec-fetch db '(:fetch :next 1 "c") nil)) "sqlite fetch")
            (assert-unsup (lambda () (exec-move db '(:move :next 1 "c") nil)) "sqlite move")
            (assert-unsup (lambda () (exec-close db '(:close "c"))) "sqlite close")
            (assert-unsup (lambda () (exec-close db '(:close :all))) "sqlite close all")
            """,
            dialect="sqlite",
        )
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
