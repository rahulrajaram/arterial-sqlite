"""Wave 40 Slice S198: ON CONFLICT validation, excluded ambiguity, and partitioned ON CONFLICT.

Covers:
1. ON CONFLICT DO UPDATE without a target specification raises SQLSTATE 42601 in PG dialect.
2. INSERT INTO excluded ... ON CONFLICT (...) DO UPDATE referencing excluded.<col>
   raises SQLSTATE 42P09 (ambiguous table reference) in PG dialect; non-excluded SET succeeds.
3. Declaratively partitioned INSERT ... ON CONFLICT:
   - ON CONFLICT (a) DO NOTHING skips duplicate rows instead of raising 23505.
   - ON CONFLICT (a) DO UPDATE SET b = excluded.b updates the matching leaf row.
   - Parent table name alias works in DO UPDATE WHERE clause.
   - Invalid conflict target (non-unique column) raises SQLSTATE 42P10 even on non-conflicting row.
   - Omitted target with DO UPDATE raises SQLSTATE 42601.
   - Multi-row INSERT ... ON CONFLICT spanning multiple leaf partitions with excluded.<col> WHERE.
   - RETURNING only emits inserted/updated rows (skips DO NOTHING rows).
   - Attached partition with reordered columns remaps ON CONFLICT target and SET indices.
4. SQLite dialect parity (ASQL_DIALECT=sqlite): existing ON CONFLICT behavior preserved.
"""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = "/fast/tmp/arterial-c56/arterial"


def _find_arterial() -> str:
    bin_path = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial")
    if not bin_path and os.path.exists(DEFAULT_ARTERIAL):
        bin_path = DEFAULT_ARTERIAL
    if not bin_path:
        raise unittest.SkipTest("ARTERIAL_BIN not set and arterial not on PATH")
    return bin_path


def _run_lisp(body: str, dialect: str = "pg") -> str:
    arterial = _find_arterial()
    load_lisp = str(REPO_ROOT / "load.lisp")
    escaped_load = load_lisp.replace("\\", "\\\\").replace('"', '\\"')
    script = f'(load "{escaped_load}" :verbose nil :print nil)\n{body}\n'
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(script)
        script_path = tf.name
    try:
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        env["ASQL_DIALECT"] = dialect
        proc = subprocess.run(
            [arterial, "run", script_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
            )
        return proc.stdout
    finally:
        try:
            os.unlink(script_path)
        except OSError:
            pass


def _parse_kv_lines(out: str) -> dict[str, str]:
    res: dict[str, str] = {}
    for line in out.splitlines():
        if line.startswith("KV\t"):
            _, key, val = line.split("\t", 2)
            res[key] = val
    return res


class TestPgW40S198EngineOnConflict(unittest.TestCase):
    def test_on_conflict_do_update_requires_target_pg(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :postgres)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-err (sql)
             (handler-case
                 (progn (execute-sql db sql) "OK")
               (sql-runtime-error (e)
                 (asql.util:asql-error-code e))))
           (rows (sql) (exec-result-rows (execute-sql db sql)))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    (q "CREATE TABLE ict (key int PRIMARY KEY, fruit text)")
    (q "INSERT INTO ict VALUES (1, 'Apple')")
    ;; DO UPDATE without conflict target -> 42601 in PG
    (kv "no_target_update"
        (q-err "INSERT INTO ict VALUES (1, 'Pear') ON CONFLICT DO UPDATE SET fruit = excluded.fruit"))
    ;; DO NOTHING without conflict target is allowed in PG
    (kv "no_target_nothing"
        (q-err "INSERT INTO ict VALUES (1, 'Pear') ON CONFLICT DO NOTHING"))
    (kv "rows_after" (rows "SELECT key, fruit FROM ict ORDER BY key"))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["no_target_update"], '"42601"')
        self.assertEqual(kv["no_target_nothing"], '"OK"')
        self.assertEqual(kv["rows_after"], '((1 "Apple"))')

    def test_excluded_table_ambiguity_pg(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :postgres)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-err (sql)
             (handler-case
                 (progn (execute-sql db sql) "OK")
               (sql-runtime-error (e)
                 (asql.util:asql-error-code e))))
           (rows (sql) (exec-result-rows (execute-sql db sql)))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    (q "CREATE TABLE excluded (key int PRIMARY KEY, data text)")
    (q "INSERT INTO excluded VALUES (1, '1')")
    ;; Referencing excluded.<col> when target table is named excluded -> 42P09
    (kv "ambig_set"
        (q-err "INSERT INTO excluded VALUES (1, '2') ON CONFLICT (key) DO UPDATE SET data = excluded.data"))
    (kv "ambig_where"
        (q-err "INSERT INTO excluded VALUES (1, '2') ON CONFLICT (key) DO UPDATE SET data = 'fixed' WHERE excluded.data = '2'"))
    ;; Referencing excluded.<col> on a non-conflicting row still raises 42P09
    (kv "ambig_nonconflict"
        (q-err "INSERT INTO excluded VALUES (99, 'new') ON CONFLICT (key) DO UPDATE SET data = excluded.data"))
    ;; Empty input SELECT still raises 42P09
    (kv "ambig_empty"
        (q-err "INSERT INTO excluded SELECT 99, 'new' WHERE false ON CONFLICT (key) DO UPDATE SET data = excluded.data"))
    ;; Without referencing excluded.<col>, DO UPDATE succeeds
    (kv "unambig_set"
        (q-err "INSERT INTO excluded VALUES (1, '2') ON CONFLICT (key) DO UPDATE SET data = 'fixed'"))
    (kv "rows_after" (rows "SELECT key, data FROM excluded ORDER BY key"))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["ambig_set"], '"42P09"')
        self.assertEqual(kv["ambig_where"], '"42P09"')
        self.assertEqual(kv["ambig_nonconflict"], '"42P09"')
        self.assertEqual(kv["ambig_empty"], '"42P09"')
        self.assertEqual(kv["unambig_set"], '"OK"')
        self.assertEqual(kv["rows_after"], '((1 "fixed"))')

    def test_partitioned_insert_on_conflict_pg(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :postgres)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-err (sql)
             (handler-case
                 (progn (execute-sql db sql) "OK")
               (sql-runtime-error (e)
                 (asql.util:asql-error-code e))))
           (rows (sql) (exec-result-rows (execute-sql db sql)))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE pct (a int PRIMARY KEY, b text)") :list '("a"))
    (q "CREATE TABLE pct_1 (a int PRIMARY KEY, b text)")
    (q "CREATE TABLE pct_2 (a int PRIMARY KEY, b text)")
    (q "CREATE TABLE pct_3 (a int PRIMARY KEY, b text)")
    (exec-pg-attach-partition
     db "pct" "pct_1" (make-asql-partition-bound :kind :values :values '(1 2)))
    (exec-pg-attach-partition
     db "pct" "pct_2" (make-asql-partition-bound :kind :values :values '(3)))
    (exec-pg-attach-partition
     db "pct" "pct_3" (make-asql-partition-bound :kind :values :values '(4)))

    (q "INSERT INTO pct VALUES (1, 'a')")
    ;; DO NOTHING skips existing row
    (let ((r (q "INSERT INTO pct VALUES (1, 'x') ON CONFLICT (a) DO NOTHING RETURNING a, b")))
      (kv "dn_tag" (exec-result-tag r))
      (kv "dn_ret" (exec-result-rows r)))
    ;; DO UPDATE updates existing row via excluded.b
    (let ((r (q "INSERT INTO pct VALUES (1, 'b') ON CONFLICT (a) DO UPDATE SET b = excluded.b RETURNING a, b")))
      (kv "du_tag" (exec-result-tag r))
      (kv "du_ret" (exec-result-rows r)))
    ;; Invalid target -> 42P10 even when row does not conflict
    (kv "bad_target"
        (q-err "INSERT INTO pct VALUES (2, 'b') ON CONFLICT (b) DO UPDATE SET a = excluded.a"))
    ;; Omitted target with DO UPDATE -> 42601
    (kv "no_target_part"
        (q-err "INSERT INTO pct VALUES (2, 'b') ON CONFLICT DO UPDATE SET b = excluded.b"))
    ;; Insert new rows and test parent-qualified WHERE
    (q "INSERT INTO pct VALUES (3, 'a'), (4, 'a')")
    (q "INSERT INTO pct (a, b) VALUES (4, 'b') ON CONFLICT (a) DO UPDATE SET b = excluded.b WHERE pct.b = 'a'")
    (kv "after_where_p3" (rows "SELECT a, b FROM pct_3 ORDER BY a"))
    ;; Multi-row across multiple leaves with excluded.b predicate
    (q "INSERT INTO pct (a, b) VALUES (1, 'z'), (2, 'new'), (4, 'b') ON CONFLICT (a) DO UPDATE SET b = excluded.b WHERE excluded.b = 'b'")
    ;; Non-matching DO UPDATE WHERE keeps existing row (1 stays 'b')
    (kv "pct_1_rows" (rows "SELECT a, b FROM pct_1 ORDER BY a"))
    (kv "pct_2_rows" (rows "SELECT a, b FROM pct_2 ORDER BY a"))
    (kv "pct_3_rows" (rows "SELECT a, b FROM pct_3 ORDER BY a"))

    ;; Attached partition with reordered columns
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE rp (a int PRIMARY KEY, b text)") :range '("a"))
    (q "CREATE TABLE rp_1 (b text, a int PRIMARY KEY)")
    (exec-pg-attach-partition
     db "rp" "rp_1" (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (q "INSERT INTO rp (a, b) VALUES (5, 'old')")
    (let ((r (q "INSERT INTO rp (a, b) VALUES (5, 'new') ON CONFLICT (a) DO UPDATE SET b = excluded.b RETURNING *")))
      (kv "rp_ret_cols" (exec-result-columns r))
      (kv "rp_ret_rows" (exec-result-rows r)))
    (kv "rp_1_rows" (rows "SELECT a, b FROM rp_1 ORDER BY a"))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["dn_tag"], '"INSERT 0 0"')
        self.assertEqual(kv["dn_ret"], "NIL")
        self.assertEqual(kv["du_tag"], '"INSERT 0 1"')
        self.assertEqual(kv["du_ret"], '((1 "b"))')
        self.assertEqual(kv["bad_target"], '"42P10"')
        self.assertEqual(kv["no_target_part"], '"42601"')
        self.assertEqual(kv["after_where_p3"], '((4 "b"))')
        self.assertEqual(kv["pct_1_rows"], '((1 "b") (2 "new"))')
        self.assertEqual(kv["pct_2_rows"], '((3 "a"))')
        self.assertEqual(kv["pct_3_rows"], '((4 "b"))')
        self.assertEqual(kv["rp_ret_cols"], '("a" "b")')
        self.assertEqual(kv["rp_ret_rows"], '((5 "new"))')
        self.assertEqual(kv["rp_1_rows"], '((5 "new"))')

    def test_sqlite_dialect_parity(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :sqlite)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (rows (sql) (exec-result-rows (execute-sql db sql)))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    (q "CREATE TABLE excluded (k INTEGER PRIMARY KEY, data TEXT)")
    (q "INSERT INTO excluded VALUES (1, 'one')")
    (q "INSERT INTO excluded VALUES (1, 'two') ON CONFLICT (k) DO UPDATE SET data = excluded.data")
    (kv "sqlite_excluded_rows" (rows "SELECT k, data FROM excluded"))
    (kv "sqlite_target_any"
        (resolve-upsert-target (find-table db "excluded") :any db :update))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="sqlite"))
        self.assertEqual(kv["sqlite_excluded_rows"], '((1 "two"))')
        self.assertEqual(kv["sqlite_target_any"], ":ANY")


if __name__ == "__main__":
    unittest.main()
