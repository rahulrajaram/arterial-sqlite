#!/usr/bin/env python3
"""Wave 26 S87 regression tests:
1. DML statements with attached CTEs (WITH t AS (...) INSERT/UPDATE/DELETE ... RETURNING)
   in PG eval, isolated pgwire TX (perm + TEMP), and SQLite dialect.
2. PR #28 fixes:
   - Isolated TX / savepoint SERIAL sequence preservation across RENAME COLUMN (+ DROP/ROLLBACK)
   - fk-child-specs-referencing perm-only default when parent-tbl is omitted
   - %uc-node-compact ancestor merge size guard (never force-copies huge immediate parent)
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


def _run_eval(sql: str, dialect: str = "pg", db: str = ":memory:") -> subprocess.CompletedProcess[str]:
    env = _base_env(dialect=dialect, ASQL_MODE="eval", ASQL_DB=db, ASQL_SQL=sql)
    return subprocess.run(
        [ARTERIAL_BIN, LOAD_LISP],
        cwd=REPO_ROOT,
        env=env,
        capture_output=True,
        text=True,
        timeout=30,
    )


def _start_pgwire(db_path: str):
    env = _base_env(dialect="pg", ASQL_MODE="server", ASQL_DB=db_path, ASQL_PORT="0", ASQL_HOST="127.0.0.1")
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
    client = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
    return proc, client


def _stop_pgwire(proc, client) -> None:
    try:
        client.close()
    finally:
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


def _q(client, sql: str) -> list[list[str]]:
    res = client.simple_query(sql)
    if res.get("error"):
        raise AssertionError(f"SQL failed: {sql!r} -> {res['error']}")
    return res.get("rows") or []


class TestDmlCtes(unittest.TestCase):
    DML_CTE_SQL = """
CREATE TABLE y (a INTEGER);
INSERT INTO y VALUES (1), (2), (3);
WITH t AS (SELECT a FROM y) INSERT INTO y SELECT a + 20 FROM t RETURNING *;
WITH t AS (SELECT a FROM y) UPDATE y SET a = y.a - 10 FROM t WHERE y.a > 20 AND t.a = y.a RETURNING y.a;
WITH RECURSIVE t(a) AS (SELECT 11 UNION ALL SELECT a + 1 FROM t WHERE a < 50)
  DELETE FROM y USING t WHERE t.a = y.a RETURNING y.a;
SELECT a FROM y ORDER BY a;
"""

    def test_pg_eval_dml_ctes(self) -> None:
        cp = _run_eval(self.DML_CTE_SQL, dialect="pg")
        self.assertEqual(cp.returncode, 0, msg=cp.stderr)
        lines = [ln.strip() for ln in cp.stdout.splitlines() if ln.strip()]
        self.assertEqual(
            lines,
            ["21", "22", "23", "11", "12", "13", "11", "12", "13", "1", "2", "3"],
        )

    def test_sqlite_eval_dml_ctes(self) -> None:
        sql = """
CREATE TABLE y (a INTEGER);
INSERT INTO y VALUES (1), (2), (3);
WITH t AS (SELECT a FROM y) INSERT INTO y SELECT a + 20 FROM t RETURNING a;
WITH t AS (SELECT a FROM y) UPDATE y SET a = y.a - 10 FROM t WHERE y.a > 20 AND t.a = y.a RETURNING y.a;
WITH RECURSIVE t(a) AS (SELECT 11 UNION ALL SELECT a + 1 FROM t WHERE a < 50)
  DELETE FROM y WHERE a IN (SELECT a FROM t) RETURNING a;
SELECT a FROM y ORDER BY a;
"""
        cp = _run_eval(sql, dialect="sqlite")
        self.assertEqual(cp.returncode, 0, msg=cp.stderr)
        lines = [ln.strip() for ln in cp.stdout.splitlines() if ln.strip()]
        self.assertEqual(
            lines,
            ["21", "22", "23", "11", "12", "13", "11", "12", "13", "1", "2", "3"],
        )

    def test_pgwire_isolated_tx_perm_and_temp(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc, c = _start_pgwire(os.path.join(td, "t.db"))
            try:
                _q(c, "CREATE TABLE y (a INTEGER)")
                _q(c, "INSERT INTO y VALUES (1), (2), (3)")
                _q(c, "BEGIN")
                self.assertEqual(
                    _q(c, "WITH t AS (SELECT a FROM y) INSERT INTO y SELECT a + 20 FROM t RETURNING *"),
                    [["21"], ["22"], ["23"]],
                )
                self.assertEqual(
                    _q(c, "WITH t AS (SELECT a FROM y) UPDATE y SET a = y.a - 10 FROM t WHERE y.a > 20 AND t.a = y.a RETURNING y.a"),
                    [["11"], ["12"], ["13"]],
                )
                self.assertEqual(
                    _q(c, "WITH RECURSIVE t(a) AS (SELECT 11 UNION ALL SELECT a + 1 FROM t WHERE a < 50) DELETE FROM y USING t WHERE t.a = y.a RETURNING y.a"),
                    [["11"], ["12"], ["13"]],
                )
                _q(c, "COMMIT")
                self.assertEqual(_q(c, "SELECT a FROM y ORDER BY a"), [["1"], ["2"], ["3"]])

                _q(c, "BEGIN")
                _q(c, "CREATE TEMP TABLE yt (a INTEGER)")
                _q(c, "INSERT INTO yt VALUES (1), (2), (3)")
                self.assertEqual(
                    _q(c, "WITH t AS (SELECT a FROM yt) INSERT INTO yt SELECT a + 20 FROM t RETURNING *"),
                    [["21"], ["22"], ["23"]],
                )
                self.assertEqual(
                    _q(c, "WITH t AS (SELECT a FROM yt) UPDATE yt SET a = yt.a - 10 FROM t WHERE yt.a > 20 AND t.a = yt.a RETURNING yt.a"),
                    [["11"], ["12"], ["13"]],
                )
                self.assertEqual(
                    _q(c, "WITH RECURSIVE t(a) AS (SELECT 11 UNION ALL SELECT a + 1 FROM t WHERE a < 50) DELETE FROM yt USING t WHERE t.a = yt.a RETURNING yt.a"),
                    [["11"], ["12"], ["13"]],
                )
                _q(c, "COMMIT")
                self.assertEqual(_q(c, "SELECT a FROM yt ORDER BY a"), [["1"], ["2"], ["3"]])
            finally:
                _stop_pgwire(proc, c)


class TestSerialRenameRollback(unittest.TestCase):
    def test_pgwire_serial_rename_sequences_never_rollback(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc, c = _start_pgwire(os.path.join(td, "s.db"))
            try:
                # Case A: simple RENAME + INSERT + ROLLBACK
                _q(c, "CREATE TABLE t1 (a SERIAL, b INT)")
                _q(c, "INSERT INTO t1 (b) VALUES (1)")
                _q(c, "BEGIN")
                _q(c, "ALTER TABLE t1 RENAME COLUMN a TO c")
                _q(c, "INSERT INTO t1 (b) VALUES (2)")
                _q(c, "ROLLBACK")
                _q(c, "INSERT INTO t1 (b) VALUES (3)")
                self.assertEqual(_q(c, "SELECT a, b FROM t1 ORDER BY b"), [["1", "1"], ["3", "3"]])

                # Case B: nested SAVEPOINT + double RENAME + ROLLBACK TO + ROLLBACK
                _q(c, "CREATE TABLE t2 (a SERIAL, b INT)")
                _q(c, "INSERT INTO t2 (b) VALUES (1)")
                _q(c, "BEGIN")
                _q(c, "ALTER TABLE t2 RENAME COLUMN a TO c")
                _q(c, "INSERT INTO t2 (b) VALUES (2)")
                _q(c, "SAVEPOINT sp")
                _q(c, "ALTER TABLE t2 RENAME COLUMN c TO d")
                _q(c, "INSERT INTO t2 (b) VALUES (3)")
                _q(c, "ROLLBACK TO sp")
                _q(c, "INSERT INTO t2 (b) VALUES (4)")
                self.assertEqual(
                    _q(c, "SELECT c, b FROM t2 ORDER BY b"),
                    [["1", "1"], ["2", "2"], ["4", "4"]],
                )
                _q(c, "ROLLBACK")
                _q(c, "INSERT INTO t2 (b) VALUES (5)")
                self.assertEqual(_q(c, "SELECT a, b FROM t2 ORDER BY b"), [["1", "1"], ["5", "5"]])

                # Case C: RENAME + INSERT + DROP + ROLLBACK
                _q(c, "CREATE TABLE t3 (a SERIAL, b INT)")
                _q(c, "INSERT INTO t3 (b) VALUES (1)")
                _q(c, "BEGIN")
                _q(c, "ALTER TABLE t3 RENAME COLUMN a TO c")
                _q(c, "INSERT INTO t3 (b) VALUES (2)")
                _q(c, "ALTER TABLE t3 DROP COLUMN c")
                _q(c, "ROLLBACK")
                _q(c, "INSERT INTO t3 (b) VALUES (3)")
                self.assertEqual(_q(c, "SELECT a, b FROM t3 ORDER BY b"), [["1", "1"], ["3", "3"]])

                # Case D: RENAME round-trip a -> c -> a + INSERT + ROLLBACK
                _q(c, "CREATE TABLE t4 (a SERIAL, b INT)")
                _q(c, "INSERT INTO t4 (b) VALUES (1)")
                _q(c, "BEGIN")
                _q(c, "ALTER TABLE t4 RENAME COLUMN a TO c")
                _q(c, "ALTER TABLE t4 RENAME COLUMN c TO a")
                _q(c, "INSERT INTO t4 (b) VALUES (2)")
                _q(c, "ROLLBACK")
                _q(c, "INSERT INTO t4 (b) VALUES (3)")
                self.assertEqual(_q(c, "SELECT a, b FROM t4 ORDER BY b"), [["1", "1"], ["3", "3"]])

                # Case E: two serial columns starting at gen 0 stay disjoint
                _q(c, "CREATE TABLE t5 (a SERIAL, b SERIAL, x INT)")
                _q(c, "INSERT INTO t5 (x) VALUES (1)")
                _q(c, "BEGIN")
                _q(c, "ALTER TABLE t5 RENAME COLUMN a TO c")
                _q(c, "INSERT INTO t5 (x) VALUES (2)")
                _q(c, "INSERT INTO t5 (b, x) VALUES (99, 3)")
                _q(c, "ROLLBACK")
                _q(c, "INSERT INTO t5 (x) VALUES (4)")
                self.assertEqual(
                    _q(c, "SELECT a, b, x FROM t5 ORDER BY x"),
                    [["1", "1", "1"], ["4", "3", "4"]],
                )

                # Case F: empty table before BEGIN; RENAME + INSERT + ROLLBACK
                _q(c, "CREATE TABLE t6 (a SERIAL, b INT)")
                _q(c, "BEGIN")
                _q(c, "ALTER TABLE t6 RENAME COLUMN a TO c")
                _q(c, "INSERT INTO t6 (b) VALUES (1)")
                _q(c, "ROLLBACK")
                _q(c, "INSERT INTO t6 (b) VALUES (2)")
                self.assertEqual(_q(c, "SELECT a, b FROM t6 ORDER BY b"), [["2", "2"]])

                # Case G: COMMIT after RENAME continues sequence
                _q(c, "CREATE TABLE t7 (a SERIAL, b INT)")
                _q(c, "INSERT INTO t7 (b) VALUES (1)")
                _q(c, "BEGIN")
                _q(c, "ALTER TABLE t7 RENAME COLUMN a TO c")
                _q(c, "INSERT INTO t7 (b) VALUES (2)")
                _q(c, "COMMIT")
                _q(c, "INSERT INTO t7 (b) VALUES (3)")
                self.assertEqual(
                    _q(c, "SELECT c, b FROM t7 ORDER BY b"),
                    [["1", "1"], ["2", "2"], ["3", "3"]],
                )
            finally:
                _stop_pgwire(proc, c)

    def test_pg_eval_serial_rename_rollback(self) -> None:
        sql = """
CREATE TABLE t (a SERIAL, b INT);
INSERT INTO t (b) VALUES (1);
BEGIN;
ALTER TABLE t RENAME COLUMN a TO c;
INSERT INTO t (b) VALUES (2);
SAVEPOINT sp;
ALTER TABLE t RENAME COLUMN c TO d;
INSERT INTO t (b) VALUES (3);
ROLLBACK TO sp;
INSERT INTO t (b) VALUES (4);
ROLLBACK;
INSERT INTO t (b) VALUES (5);
SELECT a, b FROM t ORDER BY b;
"""
        cp = _run_eval(sql, dialect="pg")
        self.assertEqual(cp.returncode, 0, msg=cp.stderr)
        lines = [ln.strip() for ln in cp.stdout.splitlines() if ln.strip()]
        self.assertEqual(lines, ["1\t1", "5\t5"])


class TestPr28EngineInvariants(unittest.TestCase):
    def test_fk_child_specs_perm_default_and_uc_node_compact_guard(self) -> None:
        lisp = r'''
(load "load.lisp")
(in-package #:asql.exec)
(let* ((db (open-db ":memory:"))
       (asql.sql::*sql-dialect* :postgres))
  (execute-sql-multi db "CREATE TABLE p (id INT PRIMARY KEY)")
  (execute-sql-multi db "CREATE TABLE c_perm (id INT PRIMARY KEY, pid INT REFERENCES p(id))")
  (execute-sql-multi db "CREATE TEMP TABLE p (id INT PRIMARY KEY)")
  (execute-sql-multi db "CREATE TEMP TABLE c_temp (id INT PRIMARY KEY, pid INT REFERENCES p(id))")
  (let* ((default-specs (fk-child-specs-referencing db "p"))
         (default-names (mapcar (lambda (s) (asql-table-name (first s))) default-specs))
         (temp-tbl (gethash "p" (db-temp-tables db)))
         (temp-specs (fk-child-specs-referencing db "p" temp-tbl))
         (temp-names (mapcar (lambda (s) (asql-table-name (first s))) temp-specs)))
    (assert (equal default-names '("c_perm")) () "expected perm child only, got ~S" default-names)
    (assert (equal temp-names '("c_temp")) () "expected temp child only, got ~S" temp-names))
  ;; %uc-node-compact must NOT absorb a huge immediate parent when node is small
  (let* ((big-ht (make-hash-table :test 'equal))
         (_ (dotimes (i 1000) (setf (gethash i big-ht) t)))
         (big-node (make-uc-node :ht big-ht :parent nil :size 1000 :depth 6 :shared-p t))
         (small-ht (make-hash-table :test 'equal))
         (__ (setf (gethash 9999 small-ht) t))
         (small-node (make-uc-node :ht small-ht :parent big-node :size 1 :depth 7 :shared-p t))
         (compacted (uc-node-ensure-mutable small-node 1)))
    (declare (ignore _ __))
    (assert (eq (uc-node-parent compacted) small-node) ()
            "expected huge parent not merged; got parent ~S" (uc-node-parent compacted))
    (assert (= (uc-node-depth compacted) 1) ()
            "expected depth reset to 1, got ~D" (uc-node-depth compacted))
    (assert (uc-node-has-key-p compacted 42) ())
    (assert (uc-node-has-key-p compacted 9999) ())
    ;; And 7 more small commits compact cleanly right above big-node without copying big-node
    ;; (compacted starts at depth=1; i=0..5 bring depth to 7; i=6 triggers compaction -> depth=1, parent=big-node)
    (let ((n compacted))
      (uc-node-add-key n 10000)
      (dotimes (i 7)
        (setf (uc-node-shared-p n) t)
        (setq n (uc-node-ensure-mutable n 1))
        (uc-node-add-key n (+ 10001 i)))
      (assert (uc-node-has-key-p n 42) ())
      (assert (uc-node-has-key-p n 9999) ())
      (assert (uc-node-has-key-p n 10007) ())
      (assert (eq (uc-node-parent n) big-node) ()
              "expected run compacted above big-node without copying big-node, got depth=~D size=~D"
              (uc-node-depth n) (uc-node-size n))
      (assert (= (uc-node-depth n) 1) ()
              "expected compacted depth 1 above big-node, got ~D" (uc-node-depth n))
      (assert (= (uc-node-size n) 9) ()
              "expected 9 keys in compacted run (9999, 10000..10007), got ~D" (uc-node-size n))))
  (format t "OK~%"))
'''
        with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as f:
            f.write(lisp)
            path = f.name
        try:
            cp = subprocess.run(
                [ARTERIAL_BIN, path],
                cwd=REPO_ROOT,
                env=_base_env(),
                capture_output=True,
                text=True,
                timeout=30,
            )
            self.assertEqual(cp.returncode, 0, msg=f"stdout={cp.stdout}\nstderr={cp.stderr}")
            self.assertIn("OK", cp.stdout)
        finally:
            os.unlink(path)


if __name__ == "__main__":
    unittest.main()
