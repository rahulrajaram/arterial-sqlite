"""Wave 41 Slice S202: Wire stmt-insert-alias in src/exec/engine.lisp.

Covers:
1. exec-insert-conflicts with stmt-insert-alias:
   - DO UPDATE SET / WHERE referencing alias.<col> updates and filters correctly.
   - RETURNING alias.<col> and RETURNING alias.* project under the alias.
   - Referencing the unaliased table name in RETURNING when aliased fails with 42P01.
2. AS excluded ambiguity check (SQLSTATE 42P09) in PostgreSQL dialect:
   - INSERT INTO t AS excluded ... ON CONFLICT ... DO UPDATE referencing excluded.<col>
     in SET or WHERE raises 42P09.
   - Without referencing excluded.<col>, DO UPDATE succeeds.
   - INSERT INTO excluded AS t ... (aliased away from excluded) allows excluded.<col>.
3. Declaratively partitioned INSERT with stmt-insert-alias:
   - ON CONFLICT DO UPDATE SET / WHERE / RETURNING with alias works.
   - Non-conflict RETURNING alias.* works.
   - Empty input RETURNING alias.* returns the expected column names.
   - Partitioned INSERT AS excluded referencing excluded.<col> raises 42P09.
4. SQLite dialect parity (ASQL_DIALECT=sqlite):
   - Existing ON CONFLICT behavior preserved; AS excluded does not raise 42P09.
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


class TestPgW41S202InsertAlias(unittest.TestCase):
    def test_insert_conflicts_alias_pg(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :postgres)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-alias (sql alias)
             (let ((stmt (asql.sql:parse-sql sql)))
               (setf (asql.sql::stmt-insert-alias stmt) alias)
               (exec-statement db stmt nil)))
           (q-alias-err (sql alias)
             (handler-case
                 (progn (q-alias sql alias) "OK")
               (sql-runtime-error (e)
                 (asql.util:asql-error-code e))))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    (q "CREATE TABLE tgt (id int PRIMARY KEY, v text)")
    (q "INSERT INTO tgt VALUES (1, 'old'), (2, 'keep')")
    ;; Alias used in DO UPDATE SET, WHERE, and RETURNING
    (let ((r (q-alias
              "INSERT INTO tgt VALUES (1, 'new'), (2, 'skip'), (3, 'fresh') ON CONFLICT (id) DO UPDATE SET v = ta.v || ':' || excluded.v WHERE ta.v = 'old' RETURNING ta.id, ta.v"
              "ta")))
      (kv "upd_cols" (exec-result-columns r))
      (kv "upd_rows" (exec-result-rows r)))
    ;; RETURNING ta.* works with alias
    (let ((r (q-alias
              "INSERT INTO tgt VALUES (4, 'star') ON CONFLICT (id) DO NOTHING RETURNING ta.*"
              "ta")))
      (kv "star_cols" (exec-result-columns r))
      (kv "star_rows" (exec-result-rows r)))
    ;; Unaliased table name in RETURNING star fails with 42P01 when aliased
    (kv "orig_star_err"
        (q-alias-err
         "INSERT INTO tgt VALUES (5, 'x') ON CONFLICT (id) DO NOTHING RETURNING tgt.*"
         "ta"))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["upd_cols"], '("id" "v")')
        self.assertEqual(kv["upd_rows"], '((1 "old:new") (3 "fresh"))')
        self.assertEqual(kv["star_cols"], '("id" "v")')
        self.assertEqual(kv["star_rows"], '((4 "star"))')
        self.assertEqual(kv["orig_star_err"], '"42P01"')

    def test_insert_alias_excluded_ambiguity_pg(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :postgres)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-alias (sql alias)
             (let ((stmt (asql.sql:parse-sql sql)))
               (setf (asql.sql::stmt-insert-alias stmt) alias)
               (exec-statement db stmt nil)))
           (q-alias-err (sql alias)
             (handler-case
                 (progn (q-alias sql alias) "OK")
               (sql-runtime-error (e)
                 (asql.util:asql-error-code e))))
           (rows (sql) (exec-result-rows (execute-sql db sql)))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    (q "CREATE TABLE t (id int PRIMARY KEY, data text)")
    (q "INSERT INTO t VALUES (1, '1')")
    ;; INSERT INTO t AS excluded ... referencing excluded.data -> 42P09
    (kv "as_excl_set"
        (q-alias-err
         "INSERT INTO t VALUES (1, '2') ON CONFLICT (id) DO UPDATE SET data = excluded.data"
         "excluded"))
    (kv "as_excl_where"
        (q-alias-err
         "INSERT INTO t VALUES (1, '2') ON CONFLICT (id) DO UPDATE SET data = 'fixed' WHERE excluded.data = '2'"
         "excluded"))
    ;; Without referencing excluded.<col>, AS excluded succeeds
    (kv "as_excl_ok"
        (q-alias-err
         "INSERT INTO t VALUES (1, '2') ON CONFLICT (id) DO UPDATE SET data = 'fixed'"
         "excluded"))
    ;; Table literally named excluded, aliased away to 'safe' -> allowed
    (q "CREATE TABLE excluded (id int PRIMARY KEY, data text)")
    (q "INSERT INTO excluded VALUES (1, 'a')")
    (kv "renamed_ok"
        (q-alias-err
         "INSERT INTO excluded VALUES (1, 'b') ON CONFLICT (id) DO UPDATE SET data = excluded.data"
         "safe"))
    (kv "renamed_rows" (rows "SELECT id, data FROM excluded ORDER BY id"))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["as_excl_set"], '"42P09"')
        self.assertEqual(kv["as_excl_where"], '"42P09"')
        self.assertEqual(kv["as_excl_ok"], '"OK"')
        self.assertEqual(kv["renamed_ok"], '"OK"')
        self.assertEqual(kv["renamed_rows"], '((1 "b"))')

    def test_partitioned_insert_alias_pg(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :postgres)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-alias (sql alias)
             (let ((stmt (asql.sql:parse-sql sql)))
               (setf (asql.sql::stmt-insert-alias stmt) alias)
               (%pg-exec-partition-insert db stmt nil)))
           (q-alias-err (sql alias)
             (handler-case
                 (progn (q-alias sql alias) "OK")
               (sql-runtime-error (e)
                 (asql.util:asql-error-code e))))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE pt (a int PRIMARY KEY, b text)") :list '("a"))
    (q "CREATE TABLE pt_1 (a int PRIMARY KEY, b text)")
    (exec-pg-attach-partition
     db "pt" "pt_1" (make-asql-partition-bound :kind :values :values '(1 2)))
    ;; Non-conflict RETURNING with alias
    (let ((r (q-alias "INSERT INTO pt VALUES (1, 'old') RETURNING pa.*" "pa")))
      (kv "ins_cols" (exec-result-columns r))
      (kv "ins_rows" (exec-result-rows r)))
    ;; ON CONFLICT DO UPDATE with alias in SET, WHERE, RETURNING
    (let ((r (q-alias
              "INSERT INTO pt VALUES (1, 'new') ON CONFLICT (a) DO UPDATE SET b = pa.b || ':' || excluded.b WHERE pa.b = 'old' RETURNING pa.a, pa.b"
              "pa")))
      (kv "upd_rows" (exec-result-rows r)))
    ;; Empty input RETURNING with alias
    (let ((r (q-alias
              "INSERT INTO pt SELECT 2, 'x' WHERE false RETURNING pa.*"
              "pa")))
      (kv "empty_cols" (exec-result-columns r))
      (kv "empty_rows" (exec-result-rows r)))
    ;; Partitioned AS excluded ambiguity -> 42P09
    (kv "part_excl_err"
        (q-alias-err
         "INSERT INTO pt VALUES (1, 'z') ON CONFLICT (a) DO UPDATE SET b = excluded.b"
         "excluded"))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["ins_cols"], '("a" "b")')
        self.assertEqual(kv["ins_rows"], '((1 "old"))')
        self.assertEqual(kv["upd_rows"], '((1 "old:new"))')
        self.assertEqual(kv["empty_cols"], '("a" "b")')
        self.assertEqual(kv["empty_rows"], 'NIL')
        self.assertEqual(kv["part_excl_err"], '"42P09"')

    def test_insert_alias_sqlite_parity(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :sqlite)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-alias (sql alias)
             (let ((stmt (asql.sql:parse-sql sql)))
               (setf (asql.sql::stmt-insert-alias stmt) alias)
               (exec-statement db stmt nil)))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    (q "CREATE TABLE sq (id INTEGER PRIMARY KEY, v TEXT)")
    (q "INSERT INTO sq VALUES (1, 'a')")
    ;; In SQLite dialect, AS excluded does NOT raise 42P09
    (let ((r (q-alias
              "INSERT INTO sq VALUES (1, 'b') ON CONFLICT (id) DO UPDATE SET v = excluded.v RETURNING id, v"
              "excluded")))
      (kv "sq_excl_rows" (exec-result-rows r)))
    ;; Normal alias works in RETURNING and WHERE
    (let ((r (q-alias
              "INSERT INTO sq VALUES (1, 'c') ON CONFLICT (id) DO UPDATE SET v = sa.v || excluded.v WHERE sa.v = 'b' RETURNING sa.id, sa.v"
              "sa")))
      (kv "sq_alias_rows" (exec-result-rows r)))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="sqlite"))
        self.assertEqual(kv["sq_excl_rows"], '((1 "b"))')
        self.assertEqual(kv["sq_alias_rows"], '((1 "bc"))')


if __name__ == "__main__":
    unittest.main()
