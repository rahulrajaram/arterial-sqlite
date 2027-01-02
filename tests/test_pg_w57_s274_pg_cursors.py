#!/usr/bin/env python3
"""Wave 57 S274 tests: src/exec/pg-cursors.lisp (FETCH / MOVE / CLOSE).

Exercises `exec-fetch`, `exec-move`, `exec-close`, and `pg-close-all-cursors`
directly against `*db-pg-cursors*` populated via `stmt-declare-cursor` ASTs,
and checks exact parity with live PostgreSQL 17.12 positioning, tags, and
SQLSTATEs.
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
        f'         (decl (name opts sql)\n'
        f'           (ex-ast (asql.sql:make-stmt-declare-cursor\n'
        f'                    :name name :options opts :query (p1 sql))))\n'
        f'         (assert-true (cond msg)\n'
        f'           (unless cond (error "ASSERT-TRUE failed: ~A" msg)))\n'
        f'         (assert-eq (a b msg)\n'
        f'           (unless (equalp a b)\n'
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
        f'  (declare (ignorable #\'p1 #\'ex #\'ex-ast #\'decl #\'assert-true #\'assert-eq\n'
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
            (dolist (name '("EXEC-FETCH" "EXEC-MOVE" "EXEC-CLOSE" "PG-CLOSE-ALL-CURSORS"))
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
            (ex "BEGIN")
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
            (ex "ROLLBACK")
            """
        )
        self.assertIn("OK", out)

    def test_close_hold_rollback_lazy_and_errors(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t (id INT, label TEXT)")
            (ex "INSERT INTO t VALUES (1, 'a'), (2, 'b'), (3, 'c')")

            ;; Missing cursor -> 34000
            (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "missing") nil)) "34000" "fetch missing")
            (assert-err (lambda () (exec-move db '(:move :next 1 "missing") nil)) "34000" "move missing")
            (assert-err (lambda () (exec-close db '(:close "missing"))) "34000" "close missing")

            ;; Malformed counts / statements -> 42601
            (assert-err (lambda () (exec-fetch db '(:fetch :absolute "x" "missing") nil)) "42601" "bad abs count")
            (assert-err (lambda () (exec-fetch db '(:fetch :relative nil "missing") nil)) "42601" "missing rel count")
            (assert-err (lambda () (exec-close db '(:close ""))) "42601" "empty close name")

            ;; CLOSE and CLOSE ALL
            (ex "BEGIN")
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
            (ex "COMMIT")

            ;; WITH HOLD survives COMMIT with position preserved; non-HOLD removed
            (ex "BEGIN")
            (decl "ch" '(:hold t :scroll t) "SELECT id, label FROM t ORDER BY id")
            (decl "cn" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "ch") nil)
                          '("id" "label") '((1 "a")) "FETCH 1" "ch before commit")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "cn") nil)
                          '("id") '((1)) "FETCH 1" "cn before commit")
            (ex "COMMIT")
            (assert-err (lambda () (exec-fetch db '(:fetch :next 1 "cn") nil))
                        "34000" "non-HOLD gone after COMMIT")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "ch") nil)
                          '("id" "label") '((2 "b")) "FETCH 1" "WITH HOLD keeps pos across COMMIT")
            (assert-eq (exec-result-tag (exec-close db '(:close "ch"))) "CLOSE CURSOR" "close ch")

            ;; Re-declaring after ROLLBACK starts cleanly at row 1
            (ex "BEGIN")
            (decl "cr" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "cr") nil) '("id") '((1)) "FETCH 1" "cr before rollback")
            (ex "ROLLBACK")
            (ex "BEGIN")
            (decl "cr" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "cr") nil) '("id") '((1)) "FETCH 1" "cr fresh after rollback")
            (ex "COMMIT")

            ;; Lazy materialization on first FETCH/MOVE + snapshot isolation after materialization
            (ex "BEGIN")
            (decl "cl" '(:scroll t) "SELECT id FROM t ORDER BY id")
            (ex "INSERT INTO t VALUES (4, 'd')")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "cl") nil)
                          '("id") '((1)) "FETCH 1" "cl materialize row 1")
            (ex "INSERT INTO t VALUES (5, 'e')")
            (assert-fetch (exec-fetch db '(:fetch :forward :all "cl") nil)
                          '("id") '((2) (3) (4)) "FETCH 3" "cl sees row 4 (pre-fetch) not row 5 (post-fetch)")
            (ex "ROLLBACK")

            ;; NO SCROLL rejects backward/random positioning with 55000
            (ex "BEGIN")
            (decl "cns" '(:no-scroll t) "SELECT id FROM t ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :next 1 "cns") nil) '("id") '((1)) "FETCH 1" "no-scroll next")
            (assert-err (lambda () (exec-fetch db '(:fetch :prior 1 "cns") nil)) "55000" "no-scroll prior")
            (assert-err (lambda () (exec-fetch db '(:fetch :first 1 "cns") nil)) "55000" "no-scroll first")
            (assert-err (lambda () (exec-fetch db '(:fetch :last 1 "cns") nil)) "55000" "no-scroll last")
            (assert-err (lambda () (exec-fetch db '(:fetch :absolute 1 "cns") nil)) "55000" "no-scroll abs")
            (assert-err (lambda () (exec-fetch db '(:fetch :backward 1 "cns") nil)) "55000" "no-scroll backward")
            (assert-err (lambda () (exec-fetch db '(:fetch :relative -1 "cns") nil)) "55000" "no-scroll rel -1")
            (assert-fetch (exec-fetch db '(:fetch :forward 1 "cns") nil) '("id") '((2)) "FETCH 1" "no-scroll forward")
            (assert-fetch (exec-fetch db '(:fetch :backward -1 "cns") nil) '("id") '((3)) "FETCH 1" "no-scroll backward -1 (=forward)")

            ;; pg-close-all-cursors clears both maps
            (pg-close-all-cursors db)
            (assert-eq (gethash db *db-pg-cursors*) nil "pg-close-all clears cursors")
            (assert-eq (gethash db *db-pg-cursor-states*) nil "pg-close-all clears states")
            (ex "ROLLBACK")

            ;; Parameterized cursor query via params on first FETCH
            (ex "BEGIN")
            (decl "cp" nil "SELECT id FROM t WHERE id >= $1 ORDER BY id")
            (assert-fetch (exec-fetch db '(:fetch :all nil "cp") #(2))
                          '("id") '((2) (3)) "FETCH 2" "params passed on materialize")
            (ex "ROLLBACK")

            ;; pg-cursor-def remains untouched (no extra slots / state mutated onto it)
            (ex "BEGIN")
            (decl "cu" nil "SELECT id FROM t ORDER BY id")
            (let ((def (gethash "cu" (gethash db *db-pg-cursors*))))
              (assert-fetch (exec-fetch db '(:fetch :next 1 "cu") nil) '("id") '((1)) "FETCH 1" "cu fetch")
              (assert-eq (gethash "cu" (gethash db *db-pg-cursors*)) def "pg-cursor-def untouched"))
            (ex "ROLLBACK")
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
