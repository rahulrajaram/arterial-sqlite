#!/usr/bin/env python3
"""Wave 28 S99 regression tests:
1. S12 s12_13: pg_temp.<table> resolution (and no fallback to public table).
2. S12 s12_22: DROP TABLE ... RESTRICT raises 2BP01 on direct & transitive views;
   DROP TABLE ... CASCADE drops dependent views and strips child FKs.
3. S12 s12_33: ALTER TABLE ... ADD COLUMN ... SERIAL backfills non-empty tables
   and advances the sequence (both autocommit and inside TX after DROP COLUMN).
4. S12 s12_32/s12_35: DROP COLUMN inside an aborted TX rolled back by COMMIT
   never leaks to peer or main.
5. Direct AST execution of S96's stmt-alter-add-constraint (:primary-key,
   :unique with/without nulls-not-distinct, :check, :foreign-key with
   on-delete cascade and deferrable/initially-deferred, not-valid).
6. Direct AST execution of S96's stmt-drop-table extra-names and cascade
   (atomic multi-table drop, if-exists, 42P01, 2BP01).
"""

from __future__ import annotations

import os
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
TESTS_DIR = os.path.dirname(os.path.abspath(__file__))
if TESTS_DIR not in sys.path:
    sys.path.insert(0, TESTS_DIR)

import pg_oracle  # noqa: E402

ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _base_env(dialect: str = "pg", **extra: str) -> dict[str, str]:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.update(extra)
    return env


def _start_pgwire(db_path: str):
    env = _base_env(
        dialect="pg",
        ASQL_MODE="server",
        ASQL_DB=db_path,
        ASQL_PORT="0",
        ASQL_HOST="127.0.0.1",
    )
    proc = subprocess.Popen(
        [ARTERIAL_BIN, LOAD_LISP],
        cwd=REPO_ROOT,
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        text=True,
    )
    ready = proc.stdout.readline().strip()
    if not ready.startswith("READY "):
        proc.kill()
        out, err = proc.communicate()
        raise RuntimeError(f"arterial server failed to start: ready={ready!r} out={out!r} err={err!r}")
    port = int(ready.split()[1])
    return proc, port


def _stop_proc(proc: subprocess.Popen[str]) -> None:
    proc.terminate()
    try:
        proc.wait(timeout=5)
    except subprocess.TimeoutExpired:
        proc.kill()
        proc.wait(timeout=5)
    if proc.stdout is not None:
        proc.stdout.close()
    if proc.stderr is not None:
        proc.stderr.close()


def _run_lisp(body: str) -> subprocess.CompletedProcess[str]:
    script = f"""
(load "{LOAD_LISP}")
(in-package #:asql.exec)
(let ((*sql-dialect* :postgres))
  {body})
"""
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(script)
        path = tf.name
    try:
        return subprocess.run(
            [ARTERIAL_BIN, path],
            cwd=REPO_ROOT,
            env=_base_env(dialect="pg"),
            capture_output=True,
            text=True,
            timeout=30,
        )
    finally:
        os.unlink(path)


class TestW28S99DdlTx(unittest.TestCase):
    def test_pg_temp_qualified_read_and_no_public_fallback(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc, port = _start_pgwire(os.path.join(td, "pgtemp.db"))
            cli = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
            try:
                self.assertIsNone(cli.simple_query("CREATE TABLE pub_only (id INT)")["sqlstate"])
                self.assertIsNone(cli.simple_query("CREATE TEMP TABLE t_src (id INT, note TEXT)")["sqlstate"])
                self.assertIsNone(cli.simple_query("INSERT INTO t_src VALUES (1, 'tmp1'), (2, 'tmp2')")["sqlstate"])
                r = cli.simple_query("SELECT id, note FROM pg_temp.t_src ORDER BY id")
                self.assertIsNone(r["sqlstate"])
                self.assertEqual(r["rows"], [["1", "tmp1"], ["2", "tmp2"]])
                # Explicit pg_temp. must NOT fall through to public table.
                r_miss = cli.simple_query("SELECT id FROM pg_temp.pub_only")
                self.assertEqual(r_miss["sqlstate"], "42P01")
            finally:
                cli.close()
                _stop_proc(proc)

    def test_drop_table_restrict_2bp01_and_cascade(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc, port = _start_pgwire(os.path.join(td, "drop.db"))
            cli = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
            try:
                self.assertIsNone(cli.simple_query("CREATE TABLE s12_restr (id INT)")["sqlstate"])
                self.assertIsNone(cli.simple_query("CREATE VIEW v_restr AS SELECT id FROM s12_restr")["sqlstate"])
                self.assertIsNone(cli.simple_query("CREATE VIEW v_restr2 AS SELECT id FROM v_restr")["sqlstate"])

                r_restr = cli.simple_query("DROP TABLE s12_restr RESTRICT")
                self.assertEqual(r_restr["sqlstate"], "2BP01")
                self.assertIn("cannot drop table s12_restr", r_restr["error_message"])

                # Table and both views still exist.
                self.assertIsNone(cli.simple_query("SELECT id FROM s12_restr")["sqlstate"])
                self.assertIsNone(cli.simple_query("SELECT id FROM v_restr2")["sqlstate"])

                # CASCADE drops table and both dependent views.
                self.assertIsNone(cli.simple_query("DROP TABLE s12_restr CASCADE")["sqlstate"])
                self.assertEqual(cli.simple_query("SELECT id FROM s12_restr")["sqlstate"], "42P01")
                self.assertEqual(cli.simple_query("SELECT id FROM v_restr")["sqlstate"], "42P01")
                self.assertEqual(cli.simple_query("SELECT id FROM v_restr2")["sqlstate"], "42P01")
            finally:
                cli.close()
                _stop_proc(proc)

    def test_add_column_serial_backfill_and_tx_drop_add(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc, port = _start_pgwire(os.path.join(td, "serial.db"))
            main = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
            peer = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
            try:
                self.assertIsNone(main.simple_query("CREATE TABLE s12_used (id SERIAL, name TEXT)")["sqlstate"])
                self.assertIsNone(main.simple_query("INSERT INTO s12_used (name) VALUES ('u1'), ('u2')")["sqlstate"])

                # Drop + re-add SERIAL inside a TX and commit.
                self.assertIsNone(main.simple_query("BEGIN")["sqlstate"])
                self.assertIsNone(main.simple_query("ALTER TABLE s12_used DROP COLUMN id")["sqlstate"])
                self.assertIsNone(main.simple_query("ALTER TABLE s12_used ADD COLUMN id SERIAL")["sqlstate"])
                r_commit = main.simple_query("COMMIT")
                self.assertIsNone(r_commit["sqlstate"])
                self.assertEqual(r_commit["command_tag"], "COMMIT")

                r_peer = peer.simple_query("SELECT id, name FROM s12_used ORDER BY name")
                self.assertIsNone(r_peer["sqlstate"])
                self.assertEqual(r_peer["rows"], [["1", "u1"], ["2", "u2"]])

                # Next insert advances sequence to 3.
                r_ins = peer.simple_query("INSERT INTO s12_used (name) VALUES ('u3') RETURNING id, name")
                self.assertIsNone(r_ins["sqlstate"])
                self.assertEqual(r_ins["rows"], [["3", "u3"]])
            finally:
                peer.close()
                main.close()
                _stop_proc(proc)

    def test_aborted_tx_drop_column_does_not_leak_past_commit_rollback(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc, port = _start_pgwire(os.path.join(td, "aborted.db"))
            main = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
            peer = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
            try:
                self.assertIsNone(main.simple_query("CREATE TABLE t_rb (id INT, name TEXT)")["sqlstate"])
                self.assertIsNone(main.simple_query("INSERT INTO t_rb VALUES (1, 'a'), (2, 'b')")["sqlstate"])

                self.assertIsNone(main.simple_query("BEGIN")["sqlstate"])
                self.assertIsNone(main.simple_query("ALTER TABLE t_rb DROP COLUMN id")["sqlstate"])
                # Force TX abort with duplicate column error.
                r_fail = main.simple_query("ALTER TABLE t_rb ADD COLUMN name TEXT")
                self.assertEqual(r_fail["sqlstate"], "42701")
                self.assertEqual(r_fail["tx_status"], "E")

                r_commit = main.simple_query("COMMIT")
                self.assertIsNone(r_commit["sqlstate"])
                self.assertEqual(r_commit["command_tag"], "ROLLBACK")
                self.assertEqual(r_commit["tx_status"], "I")

                for cli in (peer, main):
                    r = cli.simple_query("SELECT id, name FROM t_rb ORDER BY id")
                    self.assertIsNone(r["sqlstate"])
                    self.assertEqual(r["rows"], [["1", "a"], ["2", "b"]])
            finally:
                peer.close()
                main.close()
                _stop_proc(proc)

    def test_s96_stmt_alter_add_constraint_direct_ast(self) -> None:
        res = _run_lisp(
            """
            (let ((db (open-db ":memory:")))
              (flet ((err-code (thunk)
                       (handler-case (progn (funcall thunk) nil)
                         (sql-runtime-error (e) (asql-error-code e)))))
                ;; Setup parent and child tables.
                (execute-sql db "CREATE TABLE depts (id INT, name TEXT)" nil)
                (execute-sql db "INSERT INTO depts VALUES (10, 'eng'), (20, 'ops')" nil)
                (execute-sql db "CREATE TABLE emps (id INT, dept_id INT, code TEXT, sal INT)" nil)
                (execute-sql db "INSERT INTO emps VALUES (1, 10, 'a', 100), (2, 20, 'b', 200)" nil)

                ;; PK on depts(id)
                (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                    :table "depts" :cname "pk_depts"
                                    :kind :primary-key :columns '("id")) nil)
                ;; Second PK rejected with 42P16
                (assert (equal "42P16"
                               (err-code (lambda ()
                                           (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                                               :table "depts" :cname "pk_depts2"
                                                               :kind :primary-key :columns '("name")) nil)))))
                ;; PK enforced on subsequent INSERT
                (assert (equal "23505"
                               (err-code (lambda ()
                                           (execute-sql db "INSERT INTO depts VALUES (10, 'dup')" nil)))))

                ;; UNIQUE on emps(code)
                (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                    :table "emps" :cname "uq_emps_code"
                                    :kind :unique :columns '("code")) nil)
                (assert (equal "23505"
                               (err-code (lambda ()
                                           (execute-sql db "INSERT INTO emps VALUES (3, 10, 'a', 150)" nil)))))

                ;; CHECK sal > 0 (violation fails with 23514)
                (assert (equal "23514"
                               (err-code (lambda ()
                                           (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                                               :table "emps" :cname "chk_bad"
                                                               :kind :check
                                                               :check-expr (asql.sql::make-binary-expr
                                                                            :op :gt
                                                                            :left (asql.sql::make-col-expr :name "sal")
                                                                            :right (asql.sql::make-lit-expr :value 150)))
                                                           nil)))))
                (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                    :table "emps" :cname "chk_sal"
                                    :kind :check
                                    :check-expr (asql.sql::make-binary-expr
                                                 :op :gt
                                                 :left (asql.sql::make-col-expr :name "sal")
                                                 :right (asql.sql::make-lit-expr :value 0)))
                                nil)
                (assert (equal "23514"
                               (err-code (lambda ()
                                           (execute-sql db "INSERT INTO emps VALUES (3, 10, 'c', -5)" nil)))))

                ;; FK emps(dept_id) REFERENCES depts ON DELETE CASCADE (omitted parent cols -> PK)
                (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                    :table "emps" :cname "fk_emps_dept"
                                    :kind :foreign-key :columns '("dept_id")
                                    :fk-def (asql.sql::make-fk-def :parent "depts" :cols nil
                                                                   :on-delete :cascade
                                                                   :on-update :no-action
                                                                   :deferrable nil
                                                                   :initially-deferred nil
                                                                   :match-type :simple))
                                nil)
                (execute-sql db "PRAGMA foreign_keys = ON" nil)
                (assert (equal "23503"
                               (err-code (lambda ()
                                           (execute-sql db "INSERT INTO emps VALUES (3, 99, 'c', 50)" nil)))))
                ;; Cascade delete removes emps in dept 10
                (execute-sql db "DELETE FROM depts WHERE id = 10" nil)
                (let ((r (execute-sql db "SELECT id FROM emps ORDER BY id" nil)))
                  (assert (equal '((2)) (result-rows r)) ()
                          "expected ((2)), got ~S" (result-rows r)))

                ;; NOT VALID skips existing bad row validation
                (execute-sql db "CREATE TABLE nv (x INT)" nil)
                (execute-sql db "INSERT INTO nv VALUES (-1)" nil)
                (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                    :table "nv" :cname "chk_nv"
                                    :kind :check :not-valid t
                                    :check-expr (asql.sql::make-binary-expr
                                                 :op :gt
                                                 :left (asql.sql::make-col-expr :name "x")
                                                 :right (asql.sql::make-lit-expr :value 0)))
                                nil)

                ;; NOT VALID on PK/UNIQUE rejected with 0A000 (PG 17.12 parity)
                (assert (equal "0A000"
                               (err-code (lambda ()
                                           (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                                               :table "nv" :cname "pk_nv"
                                                               :kind :primary-key :columns '("x")
                                                               :not-valid t) nil)))))
                (assert (equal "0A000"
                               (err-code (lambda ()
                                           (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                                               :table "nv" :cname "uq_nv"
                                                               :kind :unique :columns '("x")
                                                               :not-valid t) nil)))))
                ;; Historical NOT VALID CHECK must NOT block adding a separate valid CHECK
                (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                    :table "nv" :cname "chk_nv_ok"
                                    :kind :check
                                    :check-expr (asql.sql::make-binary-expr
                                                 :op :lt
                                                 :left (asql.sql::make-col-expr :name "x")
                                                 :right (asql.sql::make-lit-expr :value 10)))
                                nil)

                ;; UNIQUE NULLS NOT DISTINCT enforced in Wave 52 (S256) -> 23505 on duplicate NULLs
                (execute-sql db "CREATE TABLE nnd (x INT)" nil)
                (execute-sql db "INSERT INTO nnd VALUES (NULL), (NULL)" nil)
                (assert (equal "23505"
                               (err-code (lambda ()
                                           (exec-statement db (asql.sql:make-stmt-alter-add-constraint
                                                               :table "nnd" :cname "uq_nnd"
                                                               :kind :unique :columns '("x")
                                                               :nulls-not-distinct t) nil)))))

                (format t "OK_ADD_CONSTRAINT~%")))
            """
        )
        self.assertEqual(res.returncode, 0, f"stdout={res.stdout}\nstderr={res.stderr}")
        self.assertIn("OK_ADD_CONSTRAINT", res.stdout)

    def test_s96_stmt_drop_table_extra_names_and_cascade_direct_ast(self) -> None:
        res = _run_lisp(
            """
            (let ((db (open-db ":memory:")))
              (flet ((err-code (thunk)
                       (handler-case (progn (funcall thunk) nil)
                         (sql-runtime-error (e) (asql-error-code e)))))
                (execute-sql db "CREATE TABLE a (id INT)" nil)
                (execute-sql db "CREATE TABLE b (id INT)" nil)
                (execute-sql db "CREATE VIEW vb AS SELECT id FROM b" nil)

                ;; Missing second table fails atomically (a still exists)
                (assert (equal "42P01"
                               (err-code (lambda ()
                                           (exec-statement db (asql.sql::make-stmt-drop-table
                                                               :name "a" :extra-names '("no_such")
                                                               :if-exists nil :cascade nil) nil)))))
                (assert (find-table db "a"))

                ;; Dependent view on second table fails 2BP01 atomically (neither dropped)
                (assert (equal "2BP01"
                               (err-code (lambda ()
                                           (exec-statement db (asql.sql::make-stmt-drop-table
                                                               :name "a" :extra-names '("b")
                                                               :if-exists nil :cascade nil) nil)))))
                (assert (find-table db "a"))
                (assert (find-table db "b"))
                (assert (db-lookup-view db nil "vb"))

                ;; Multi-table DROP with IF EXISTS and CASCADE drops a, b, and vb
                (exec-statement db (asql.sql::make-stmt-drop-table
                                    :name "a" :extra-names '("missing_ok" "b")
                                    :if-exists t :cascade t) nil)
                (assert (null (find-table db "a")))
                (assert (null (find-table db "b")))
                (assert (null (db-lookup-view db nil "vb")))

                ;; TEMP view shadowing permanent table is NOT dropped by DROP perm CASCADE
                (execute-sql db "CREATE TABLE sh (id INT)" nil)
                (execute-sql db "CREATE TEMP TABLE sh (id INT)" nil)
                (execute-sql db "CREATE TEMP VIEW v_sh AS SELECT id FROM sh" nil)
                (exec-statement db (asql.sql::make-stmt-drop-table
                                    :name "public.sh" :cascade nil) nil)
                (assert (null (find-table db "sh")))
                (assert (db-lookup-view db "temp" "v_sh"))
                (assert (gethash "sh" (db-temp-tables db)))

                ;; DROP TABLE pg_temp.v_sh raises 42809 (recognized as view)
                (assert (equal "42809"
                               (err-code (lambda ()
                                           (exec-statement db (asql.sql::make-stmt-drop-table
                                                               :name "pg_temp.v_sh" :if-exists nil :cascade nil) nil)))))

                ;; Multi-table DROP of parent + child where surviving child also references parent
                (execute-sql db "PRAGMA foreign_keys = ON" nil)
                (execute-sql db "CREATE TABLE p1 (id INT PRIMARY KEY)" nil)
                (execute-sql db "CREATE TABLE c_drop (pid INT REFERENCES p1(id))" nil)
                (execute-sql db "CREATE TABLE c_keep (pid INT REFERENCES p1(id))" nil)
                (execute-sql db "INSERT INTO p1 VALUES (1)" nil)
                (execute-sql db "INSERT INTO c_keep VALUES (1)" nil)
                (assert (equal "23503"
                               (err-code (lambda ()
                                           (exec-statement db (asql.sql::make-stmt-drop-table
                                                               :name "p1" :extra-names '("c_drop")
                                                               :if-exists nil :cascade nil) nil)))))
                (assert (find-table db "p1"))
                (assert (find-table db "c_drop"))
                (assert (find-table db "c_keep"))

                (format t "OK_MULTI_DROP~%")))
            """
        )
        self.assertEqual(res.returncode, 0, f"stdout={res.stdout}\nstderr={res.stderr}")
        self.assertIn("OK_MULTI_DROP", res.stdout)


if __name__ == "__main__":
    unittest.main()
