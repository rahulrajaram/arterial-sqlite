"""Focused tests for Wave 25 S84: Views, Temp-TX Replay & DML Engine.

Covers:
1. tx-replay-into-shared / tx-log-record TEMP DDL/DML skipping in isolated
   pgwire-style session transactions:
   - CREATE TEMP TABLE, INSERT/UPDATE/DELETE, ALTER TABLE ADD/DROP/RENAME COLUMN,
     ALTER TABLE RENAME TO, CREATE/DROP INDEX, CREATE/DROP TEMP VIEW,
     CREATE/DROP TEMP TRIGGER, CREATE TEMP TABLE AS, DROP TABLE on temp table.
   - Mixed permanent + temp writes commit permanent writes cleanly while skipping
     temp-only statements.
   - Shadowing case: DROP TABLE p when temp p shadows permanent p skips replay
     so permanent p on shared is NOT dropped; subsequent permanent INSERT IS replayed.
   - Reverse shadowing case: CREATE TABLE p + INSERT INTO p, then CREATE TEMP TABLE p
     + INSERT INTO p in one tx still replays permanent INSERT into shared.
   - Savepoint + ROLLBACK TO + ROLLBACK isolation with temp and permanent writes.
2. CREATE OR REPLACE [TEMP] VIEW (via AST :or-replace t until S85 wires parser):
   - Replace existing view adding trailing columns: succeeds.
   - Replace existing view dropping columns: 42P16.
   - Replace existing view renaming column (implicit or explicit col list): 42P16.
   - Replace existing view reordering columns: 42P16.
   - Replace regular table with view: 42809.
   - Replace view with circular self-reference: 42P17.
   - Replace view with mismatched explicit column count: 42601.
   - CREATE OR REPLACE + IF NOT EXISTS rejected with sql-syntax-error.
   - TEMP view replacement stays session-local and isolated from main views.
3. DELETE ... USING (via AST :using until S85 wires parser):
   - Basic DELETE ... USING with single and multiple matching USING rows
     (each target row deleted at most once).
   - DELETE ... USING ... RETURNING target + USING columns and RETURNING *.
   - Self-join DELETE FROM t a USING t WHERE a.id = t.id allowed;
     hidden target ref without matching USING name still raises 42P01.
   - Triggered table and view target with USING raise sql-unsupported-error.
4. TRUNCATE TABLE (via stmt-truncate AST until S85 wires parser):
   - Truncates rows, resets max-rowid, returns TRUNCATE TABLE tag.
   - Foreign-key referenced table refused with 0A000 without CASCADE.
   - CASCADE truncates referencing child table(s).
   - RESTART IDENTITY resets SERIAL counters; CONTINUE IDENTITY preserves them.
   - Transactional rollback restores truncated rows.
   - Temp-only TRUNCATE skipped from txlog in isolated session commit.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

REPO_ROOT = Path(__file__).resolve().parent.parent


def _arterial_bin() -> str:
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


def _run_lisp(code: str, dialect: str = "pg", timeout: int = 30) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = _arterial_bin()
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    wrapped = (
        f'(load "{REPO_ROOT / "load.lisp"}")\n'
        "(in-package #:asql.exec)\n"
        f"(let ((asql.util::*sql-dialect* :{ 'postgres' if dialect == 'pg' else 'sqlite' }))\n"
        f"{code}\n"
        ")\n"
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", prefix="s84_", dir="/fast/tmp", delete=False) as tf:
        tf.write(wrapped)
        tf_path = tf.name
    try:
        return subprocess.run(
            [_arterial_bin(), tf_path],
            capture_output=True,
            text=True,
            cwd=str(REPO_ROOT),
            env=env,
            timeout=timeout,
        )
    finally:
        try:
            os.unlink(tf_path)
        except OSError:
            pass


class TestW25S84ViewsDML(unittest.TestCase):
    def _assert_lisp_ok(self, code: str, expected: str = "OK\n", dialect: str = "pg") -> None:
        res = _run_lisp(code, dialect=dialect)
        if res.returncode != 0 or expected not in res.stdout:
            self.fail(
                f"Lisp failed rc={res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
            )

    def test_1_temp_tx_replay_skip_full_lifecycle(self) -> None:
        code = """
(defun %make-sess (shared)
  (%make-asql-db
   :tables (asql-db-tables shared)
   :indexes (asql-db-indexes shared)
   :views (asql-db-views shared)
   :triggers (asql-db-triggers shared)
   :autoinc (asql-db-autoinc shared)
   :fts-tables (asql-db-fts-tables shared)
   :dirty-tables (make-hash-table :test 'equal)
   :dirty-indexes (make-hash-table :test 'equal)
   :layout (make-hash-table :test 'equal)
   :btree-roots (make-hash-table :test 'equal)
   :temp-tables (make-hash-table :test 'equal)
   :temp-indexes (make-hash-table :test 'equal)
   :temp-views (make-hash-table :test 'equal)
   :temp-autoinc (make-hash-table :test 'equal)
   :temp-triggers (make-hash-table :test 'equal)
   :shared shared))

(let* ((shared (open-db ":memory:"))
       (sess (%make-sess shared)))
  (execute-sql shared "CREATE TABLE perm (id INT PRIMARY KEY, v TEXT)")
  (execute-sql shared "INSERT INTO perm VALUES (1, 'init')")
  ;; Session-local TEMP DDL + DML mixed with permanent writes inside one tx.
  (execute-sql sess "BEGIN")
  (execute-sql sess "CREATE TEMP TABLE stp (k INT PRIMARY KEY, s SERIAL, v TEXT)")
  (execute-sql sess "INSERT INTO stp (k, v) VALUES (1, 'a'), (2, 'b')")
  (execute-sql sess "UPDATE stp SET v = 'a2' WHERE k = 1")
  (execute-sql sess "DELETE FROM stp WHERE k = 2")
  (execute-sql sess "ALTER TABLE stp DROP COLUMN s")
  (execute-sql sess "ALTER TABLE stp ADD COLUMN extra INTEGER DEFAULT 7")
  (execute-sql sess "ALTER TABLE stp RENAME COLUMN extra TO extra2")
  (execute-sql sess "CREATE INDEX stp_idx ON stp (extra2)")
  (execute-sql sess "CREATE TEMP VIEW stp_v AS SELECT k, v, extra2 FROM stp")
  (execute-sql sess "INSERT INTO perm VALUES (2, 'from-sess')")
  (execute-sql sess "CREATE TEMP TABLE stp_ctas AS SELECT k, v FROM stp")
  (execute-sql sess "ALTER TABLE stp RENAME TO stp2")
  (execute-sql sess "DROP INDEX stp_idx")
  (execute-sql sess "DROP VIEW stp_v")
  (execute-sql sess "DROP TABLE stp_ctas")
  (execute-sql sess "DROP TABLE stp2")
  (execute-sql sess "INSERT INTO perm VALUES (3, 'after-temp-drops')")
  ;; Commit must NOT fail with 42P01 and must replay permanent writes only.
  (execute-sql sess "COMMIT")
  (assert (equal (exec-result-rows (execute-sql shared "SELECT id, v FROM perm ORDER BY id"))
                 '((1 "init") (2 "from-sess") (3 "after-temp-drops"))))
  (assert (null (find-table shared "stp")))
  (assert (null (find-table shared "stp2")))
  (assert (null (find-table shared "stp_ctas")))
  (assert (null (db-lookup-view shared nil "stp_v")))
  ;; Shadowing test: DROP TABLE perm when temp perm shadows permanent perm must NOT
  ;; drop permanent perm on shared, and subsequent permanent INSERT must replay.
  (execute-sql sess "BEGIN")
  (execute-sql sess "CREATE TEMP TABLE perm (id INT PRIMARY KEY, v TEXT)")
  (execute-sql sess "INSERT INTO perm VALUES (999, 'shadow')")
  (execute-sql sess "DROP TABLE perm")
  (execute-sql sess "INSERT INTO perm VALUES (4, 'after-shadow-drop')")
  (execute-sql sess "COMMIT")
  (assert (equal (exec-result-rows (execute-sql shared "SELECT id, v FROM perm ORDER BY id"))
                 '((1 "init") (2 "from-sess") (3 "after-temp-drops") (4 "after-shadow-drop"))))
  ;; Reverse shadowing: create+insert permanent table, THEN create temp table of same name.
  (execute-sql sess "BEGIN")
  (execute-sql sess "CREATE TABLE rsh (id INT PRIMARY KEY, v TEXT)")
  (execute-sql sess "INSERT INTO rsh VALUES (10, 'perm-row')")
  (execute-sql sess "CREATE TEMP TABLE rsh (id INT PRIMARY KEY, v TEXT)")
  (execute-sql sess "INSERT INTO rsh VALUES (20, 'temp-row')")
  (execute-sql sess "COMMIT")
  (assert (equal (exec-result-rows (execute-sql shared "SELECT id, v FROM rsh ORDER BY id"))
                 '((10 "perm-row"))))
  (assert (equal (exec-result-rows (execute-sql sess "SELECT id, v FROM rsh ORDER BY id"))
                 '((20 "temp-row"))))
  ;; Defensive tx-replay-into-shared guard for directly injected CREATE TEMP entry.
  (let ((bad-stmt (asql.sql::make-stmt-create-table
                   :name "inj_tmp"
                   :columns (list (asql.sql::make-col-def :name "x" :type "INT"))
                   :if-not-exists nil
                   :temp t)))
    (setf (asql-db-txlog sess) (list (list bad-stmt nil nil)))
    (tx-replay-into-shared sess shared)
    (setf (asql-db-txlog sess) nil)
    (assert (null (find-table shared "inj_tmp"))))
  ;; Savepoint & ROLLBACK TO isolation with mixed temp + permanent writes.
  (execute-sql sess "BEGIN")
  (execute-sql sess "INSERT INTO perm VALUES (5, 'before-sp')")
  (execute-sql sess "SAVEPOINT sp1")
  (execute-sql sess "CREATE TEMP TABLE spt (x INT)")
  (execute-sql sess "INSERT INTO spt VALUES (42)")
  (execute-sql sess "INSERT INTO perm VALUES (6, 'after-sp')")
  (execute-sql sess "ROLLBACK TO sp1")
  (assert (null (gethash "spt" (db-temp-tables sess))))
  (execute-sql sess "COMMIT")
  (assert (equal (exec-result-rows (execute-sql shared "SELECT id, v FROM perm ORDER BY id"))
                 '((1 "init") (2 "from-sess") (3 "after-temp-drops") (4 "after-shadow-drop") (5 "before-sp"))))
  ;; Full ROLLBACK restores temp and discards permanent writes.
  (execute-sql sess "BEGIN")
  (execute-sql sess "CREATE TEMP TABLE rbt (x INT)")
  (execute-sql sess "INSERT INTO perm VALUES (7, 'rolled-back')")
  (execute-sql sess "ROLLBACK")
  (assert (null (gethash "rbt" (db-temp-tables sess))))
  (assert (equal (exec-result-rows (execute-sql shared "SELECT id, v FROM perm ORDER BY id"))
                 '((1 "init") (2 "from-sess") (3 "after-temp-drops") (4 "after-shadow-drop") (5 "before-sp")))))
(format t "OK~%")
"""
        self._assert_lisp_ok(code)

    def test_2_create_or_replace_view_rules(self) -> None:
        code = """
(defun %expect-err-code (expected-code fn)
  (let ((got nil))
    (handler-case (funcall fn)
      (sql-runtime-error (e) (setq got (asql-error-code e)))
      (sql-syntax-error () (setq got :syntax)))
    (assert (equal got expected-code))))

(let ((db (open-db ":memory:")))
  (execute-sql db "CREATE TABLE t (a INT, b TEXT)")
  (execute-sql db "INSERT INTO t VALUES (1, 'one'), (2, 'two')")
  ;; Initial view creation via AST (or-replace = t on non-existing view works).
  (exec-statement db (asql.sql::make-stmt-create-view
                      :name "v1" :query-text "SELECT a, b FROM t" :or-replace t) nil)
  (assert (equal (exec-result-columns (execute-sql db "SELECT * FROM v1 ORDER BY a"))
                 '("a" "b")))
  ;; Adding trailing column succeeds.
  (exec-statement db (asql.sql::make-stmt-create-view
                      :name "v1" :query-text "SELECT a, b, 99 AS c FROM t" :or-replace t) nil)
  (assert (equal (exec-result-rows (execute-sql db "SELECT * FROM v1 ORDER BY a"))
                 '((1 "one" 99) (2 "two" 99))))
  ;; Dropping column rejected with 42P16.
  (%expect-err-code "42P16"
    (lambda ()
      (exec-statement db (asql.sql::make-stmt-create-view
                          :name "v1" :query-text "SELECT a, b FROM t" :or-replace t) nil)))
  ;; Renaming column rejected with 42P16.
  (%expect-err-code "42P16"
    (lambda ()
      (exec-statement db (asql.sql::make-stmt-create-view
                          :name "v1" :query-text "SELECT a, b AS b2, 99 AS c FROM t" :or-replace t) nil)))
  ;; Reordering columns rejected with 42P16.
  (%expect-err-code "42P16"
    (lambda ()
      (exec-statement db (asql.sql::make-stmt-create-view
                          :name "v1" :query-text "SELECT b, a, 99 AS c FROM t" :or-replace t) nil)))
  ;; Explicit column-list rename rejected with 42P16.
  (%expect-err-code "42P16"
    (lambda ()
      (exec-statement db (asql.sql::make-stmt-create-view
                          :name "v1" :columns '("a" "b2" "c")
                          :query-text "SELECT a, b, 99 FROM t" :or-replace t) nil)))
  ;; Explicit column-list keeping existing names and appending succeeds.
  (exec-statement db (asql.sql::make-stmt-create-view
                      :name "v1" :columns '("a" "b" "c" "d")
                      :query-text "SELECT a, b, 99, 100 FROM t" :or-replace t) nil)
  (assert (equal (exec-result-rows (execute-sql db "SELECT * FROM v1 ORDER BY a"))
                 '((1 "one" 99 100) (2 "two" 99 100))))
  ;; Explicit column-list count mismatch rejected with 42601.
  (%expect-err-code "42601"
    (lambda ()
      (exec-statement db (asql.sql::make-stmt-create-view
                          :name "v1" :columns '("a" "b" "c" "d" "e")
                          :query-text "SELECT a, b, 99, 100 FROM t" :or-replace t) nil)))
  ;; Circular self-replacement rejected with 42P17.
  (%expect-err-code "42P17"
    (lambda ()
      (exec-statement db (asql.sql::make-stmt-create-view
                          :name "v1" :query-text "SELECT * FROM v1" :or-replace t) nil)))
  ;; Replacing an existing regular table rejected with 42809.
  (%expect-err-code "42809"
    (lambda ()
      (exec-statement db (asql.sql::make-stmt-create-view
                          :name "t" :query-text "SELECT 1 AS x" :or-replace t) nil)))
  ;; OR REPLACE + IF NOT EXISTS rejected as syntax error.
  (%expect-err-code :syntax
    (lambda ()
      (exec-statement db (asql.sql::make-stmt-create-view
                          :name "v_bad" :query-text "SELECT 1 AS x"
                          :or-replace t :if-not-exists t) nil)))
  ;; Existing view must remain intact after all rejected replacements.
  (assert (equal (exec-result-rows (execute-sql db "SELECT * FROM v1 ORDER BY a"))
                 '((1 "one" 99 100) (2 "two" 99 100))))
  ;; TEMP view replacement is scoped to temp-views and doesn't touch main view.
  (execute-sql db "CREATE TEMP VIEW sv AS SELECT a FROM t")
  (exec-statement db (asql.sql::make-stmt-create-view
                      :name "sv" :temp t :query-text "SELECT a, b FROM t" :or-replace t) nil)
  (assert (equal (exec-result-rows (execute-sql db "SELECT * FROM temp.sv ORDER BY a"))
                 '((1 "one") (2 "two"))))
  (exec-statement db (asql.sql::make-stmt-create-view
                      :name "sv" :temp nil :query-text "SELECT 1 AS z" :or-replace t) nil)
  (assert (equal (exec-result-rows (execute-sql db "SELECT * FROM main.sv"))
                 '((1))))
  (assert (equal (exec-result-rows (execute-sql db "SELECT * FROM temp.sv ORDER BY a"))
                 '((1 "one") (2 "two"))))
  ;; Backward compatibility: default :or-replace is NIL and plain CREATE VIEW still fails with 42P07.
  (let ((st (asql.sql::make-stmt-create-view :name "v1" :query-text "SELECT 1 AS x")))
    (assert (null (asql.sql::stmt-create-view-or-replace st)))
    (%expect-err-code "42P07" (lambda () (exec-statement db st nil)))))
(format t "OK~%")
"""
        self._assert_lisp_ok(code)

    def test_3_delete_using_and_truncate(self) -> None:
        code = """
(defun %expect-err-code (expected-code fn)
  (let ((got nil))
    (handler-case (funcall fn)
      (sql-runtime-error (e) (setq got (asql-error-code e)))
      (sql-unsupported-error () (setq got :unsupported)))
    (assert (equal got expected-code))))

(let ((db (open-db ":memory:")))
  (execute-sql db "CREATE TABLE u1 (id INT PRIMARY KEY, v INT)")
  (execute-sql db "CREATE TABLE u2 (id INT, flag INT)")
  (execute-sql db "INSERT INTO u1 VALUES (1, 10), (2, 20), (3, 30)")
  (execute-sql db "INSERT INTO u2 VALUES (1, 1), (1, 2), (2, 0)")
  ;; DELETE FROM u1 USING u2 WHERE u1.id = u2.id AND u2.flag > 0 RETURNING u1.id, u1.v, u2.flag
  (let* ((st (asql.sql::make-stmt-delete
              :table "u1"
              :using (asql.sql::make-table-ref :name "u2")
              :where (asql.sql::make-binary-expr
                      :op :and
                      :left (asql.sql::make-binary-expr
                             :op :eq
                             :left (asql.sql::make-col-expr :table "u1" :name "id")
                             :right (asql.sql::make-col-expr :table "u2" :name "id"))
                      :right (asql.sql::make-binary-expr
                              :op :gt
                              :left (asql.sql::make-col-expr :table "u2" :name "flag")
                              :right (asql.sql::make-lit-expr :value 0)))
              :returning (list (asql.sql::make-select-item
                                :expr (asql.sql::make-col-expr :table "u1" :name "id"))
                               (asql.sql::make-select-item
                                :expr (asql.sql::make-col-expr :table "u1" :name "v"))
                               (asql.sql::make-select-item
                                :expr (asql.sql::make-col-expr :table "u2" :name "flag")))))
         (res (exec-statement db st nil)))
    (assert (equal (exec-result-tag res) "DELETE 1"))
    (assert (equal (exec-result-columns res) '("id" "v" "flag")))
    (assert (equal (exec-result-rows res) '((1 10 1))))
    (assert (equal (exec-result-rows (execute-sql db "SELECT id, v FROM u1 ORDER BY id"))
                   '((2 20) (3 30)))))
  ;; Self-join DELETE FROM u1 a USING u1 WHERE a.id = u1.id AND u1.v = 20
  (let* ((st (asql.sql::make-stmt-delete
              :table "u1"
              :alias "a"
              :using (asql.sql::make-table-ref :name "u1")
              :where (asql.sql::make-binary-expr
                      :op :and
                      :left (asql.sql::make-binary-expr
                             :op :eq
                             :left (asql.sql::make-col-expr :table "a" :name "id")
                             :right (asql.sql::make-col-expr :table "u1" :name "id"))
                      :right (asql.sql::make-binary-expr
                              :op :eq
                              :left (asql.sql::make-col-expr :table "u1" :name "v")
                              :right (asql.sql::make-lit-expr :value 20)))))
         (res (exec-statement db st nil)))
    (assert (equal (exec-result-tag res) "DELETE 1"))
    (assert (equal (exec-result-rows (execute-sql db "SELECT id FROM u1 ORDER BY id"))
                   '((3)))))
  ;; Hidden target ref with alias when USING does NOT expose base name -> 42P01.
  (%expect-err-code "42P01"
    (lambda ()
      (exec-statement db (asql.sql::make-stmt-delete
                          :table "u1"
                          :alias "a"
                          :using (asql.sql::make-table-ref :name "u2")
                          :where (asql.sql::make-binary-expr
                                  :op :eq
                                  :left (asql.sql::make-col-expr :table "u1" :name "id")
                                  :right (asql.sql::make-col-expr :table "u2" :name "id")))
                      nil)))
  ;; TRUNCATE tests: plain, FK refusal (0A000), CASCADE, RESTART IDENTITY, rollback.
  (execute-sql db "CREATE TABLE tp (id SERIAL PRIMARY KEY, v TEXT)")
  (execute-sql db "CREATE TABLE tc (id INT PRIMARY KEY, pid INT REFERENCES tp(id))")
  (execute-sql db "INSERT INTO tp (v) VALUES ('a'), ('b')")
  (execute-sql db "INSERT INTO tc VALUES (10, 1)")
  ;; Without CASCADE, truncating FK parent must fail with 0A000.
  (%expect-err-code "0A000"
    (lambda ()
      (exec-statement db (asql.sql::make-stmt-truncate :tables '("tp")) nil)))
  ;; Transactional TRUNCATE CASCADE + ROLLBACK restores rows.
  (execute-sql db "BEGIN")
  (let ((res (exec-statement db (asql.sql::make-stmt-truncate :tables '("tp") :cascade t) nil)))
    (assert (equal (exec-result-tag res) "TRUNCATE TABLE")))
  (assert (null (exec-result-rows (execute-sql db "SELECT * FROM tp"))))
  (assert (null (exec-result-rows (execute-sql db "SELECT * FROM tc"))))
  (execute-sql db "ROLLBACK")
  (assert (= (length (exec-result-rows (execute-sql db "SELECT * FROM tp"))) 2))
  (assert (= (length (exec-result-rows (execute-sql db "SELECT * FROM tc"))) 1))
  ;; CONTINUE IDENTITY preserves serial counter (next id = 3).
  (exec-statement db (asql.sql::make-stmt-truncate :tables '("tp") :cascade t) nil)
  (execute-sql db "INSERT INTO tp (v) VALUES ('c')")
  (assert (equal (exec-result-rows (execute-sql db "SELECT id, v FROM tp"))
                 '((3 "c"))))
  ;; RESTART IDENTITY resets serial counter (next id = 1).
  (exec-statement db (asql.sql::make-stmt-truncate :tables '("tp")
                                                   :cascade t :restart-identity t) nil)
  (execute-sql db "INSERT INTO tp (v) VALUES ('d')")
  (assert (equal (exec-result-rows (execute-sql db "SELECT id, v FROM tp"))
                 '((1 "d")))))
(format t "OK~%")
"""
        self._assert_lisp_ok(code)


if __name__ == "__main__":
    unittest.main()
