#!/usr/bin/env python3
"""Wave 29 S105 regression tests:
1. S6 FK mismatch after ADD CONSTRAINT + RENAME COLUMN:
   - table-level / ADD CONSTRAINT FKs in asql-table-foreign-keys are rewritten
     when the referenced parent column is renamed.
   - rename-parent-col-in-fks preserves ON UPDATE CASCADE and MATCH FULL via
     copy-fk-def.
   - self-referencing ADD CONSTRAINT FK follows child and parent column renames.
2. PR #30 Medium: CREATE OR REPLACE VIEW rejects incompatible column type change
   with SQLSTATE 42P16 when type info is available, while allowing compatible
   replacements (same type, appended column, 32-bit int literal for INT column).
3. PR #30 Medium: ALTER TABLE ... RENAME TO on a TEMP table rewrites TEMP views
   referencing the old name without mutating permanent views shadowing the name.
4. PR #30 Medium: ALTER TABLE temp.t RENAME TO t2 and pg_temp.t RENAME TO t2
   resolve the TEMP catalog explicitly (and raise 42P01 if missing).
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


class TestW29S105DdlFk(unittest.TestCase):
    def test_add_constraint_fk_survives_parent_rename_and_cascade(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc, port = _start_pgwire(os.path.join(td, "s6_fk.db"))
            cli = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
            try:
                stmts = [
                    "CREATE TABLE depts (dept_id SERIAL, code TEXT, CONSTRAINT uq_dept_code UNIQUE (code))",
                    "CREATE TABLE employees (emp_id INT, dept_id INT, email TEXT, legacy_col TEXT)",
                    "ALTER TABLE depts ADD CONSTRAINT pk_depts PRIMARY KEY (dept_id)",
                    "ALTER TABLE employees ADD CONSTRAINT pk_emp PRIMARY KEY (emp_id)",
                    "ALTER TABLE employees ADD CONSTRAINT uq_emp_email UNIQUE (email)",
                    "ALTER TABLE employees ADD CONSTRAINT chk_emp_id CHECK (emp_id > 0)",
                    "ALTER TABLE employees ADD CONSTRAINT fk_emp_dept FOREIGN KEY (dept_id) "
                    "REFERENCES depts(dept_id) ON UPDATE CASCADE ON DELETE SET NULL",
                    "ALTER TABLE depts RENAME COLUMN dept_id TO id",
                    "ALTER TABLE employees DROP COLUMN legacy_col",
                    "INSERT INTO depts (code) VALUES ('ENG'), ('OPS')",
                    "INSERT INTO employees (emp_id, dept_id, email) VALUES (1, 1, 'a@x'), (2, 2, 'b@x')",
                    "UPDATE depts SET id = 10 WHERE code = 'ENG'",
                    "DELETE FROM depts WHERE code = 'OPS'",
                ]
                for sql in stmts:
                    res = cli.simple_query(sql)
                    self.assertIsNone(res["sqlstate"], f"failed SQL: {sql} -> {res}")

                r = cli.simple_query("SELECT emp_id, dept_id, email FROM employees ORDER BY emp_id")
                self.assertIsNone(r["sqlstate"])
                self.assertEqual(r["rows"], [["1", "10", "a@x"], ["2", None, "b@x"]])

                bad = cli.simple_query("INSERT INTO employees (emp_id, dept_id, email) VALUES (3, 999, 'c@x')")
                self.assertEqual(bad["sqlstate"], "23503")
            finally:
                cli.close()
                _stop_proc(proc)

    def test_self_referencing_add_constraint_fk_rename_column(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc, port = _start_pgwire(os.path.join(td, "self_fk.db"))
            cli = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
            try:
                for sql in [
                    "CREATE TABLE nodes (nid INT PRIMARY KEY, pid INT)",
                    "ALTER TABLE nodes ADD CONSTRAINT fk_self FOREIGN KEY (pid) REFERENCES nodes(nid) ON UPDATE CASCADE",
                    "ALTER TABLE nodes RENAME COLUMN nid TO id",
                    "INSERT INTO nodes VALUES (1, NULL), (2, 1)",
                    "UPDATE nodes SET id = 10 WHERE id = 1",
                ]:
                    res = cli.simple_query(sql)
                    self.assertIsNone(res["sqlstate"], f"failed SQL: {sql} -> {res}")

                r = cli.simple_query("SELECT id, pid FROM nodes ORDER BY id")
                self.assertIsNone(r["sqlstate"])
                self.assertEqual(r["rows"], [["2", "10"], ["10", None]])
            finally:
                cli.close()
                _stop_proc(proc)

    def test_create_or_replace_view_rejects_type_change_42p16(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc, port = _start_pgwire(os.path.join(td, "view_type.db"))
            cli = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
            try:
                self.assertIsNone(cli.simple_query("CREATE TABLE items (id INT, name TEXT)")["sqlstate"])
                self.assertIsNone(cli.simple_query("INSERT INTO items VALUES (1, 'a')")["sqlstate"])
                self.assertIsNone(cli.simple_query("CREATE VIEW v_items AS SELECT id, name FROM items")["sqlstate"])

                # Changing column type int -> text must fail with 42P16.
                bad = cli.simple_query("CREATE OR REPLACE VIEW v_items AS SELECT name AS id, name FROM items")
                self.assertEqual(bad["sqlstate"], "42P16", f"expected 42P16, got {bad}")

                # Changing via explicit cast int -> text must fail with 42P16.
                bad2 = cli.simple_query("CREATE OR REPLACE VIEW v_items AS SELECT id::text AS id, name FROM items")
                self.assertEqual(bad2["sqlstate"], "42P16", f"expected 42P16, got {bad2}")

                # Compatible replacement appending a column succeeds.
                ok = cli.simple_query("CREATE OR REPLACE VIEW v_items AS SELECT id, name, id * 2 AS dbl FROM items")
                self.assertIsNone(ok["sqlstate"], f"expected OK, got {ok}")

                # Replacing INT column with 32-bit integer literal succeeds (matches PG17).
                ok2 = cli.simple_query("CREATE OR REPLACE VIEW v_items AS SELECT 1 AS id, name, id * 2 AS dbl FROM items")
                self.assertIsNone(ok2["sqlstate"], f"expected OK, got {ok2}")

                # Replacing INT column with oversized (>int64) literal (numeric) fails with 42P16.
                bad3 = cli.simple_query(
                    "CREATE OR REPLACE VIEW v_items AS SELECT 99999999999999999999 AS id, name, id * 2 AS dbl FROM items"
                )
                self.assertEqual(bad3["sqlstate"], "42P16", f"expected 42P16, got {bad3}")
            finally:
                cli.close()
                _stop_proc(proc)

    def test_temp_table_rename_rewrites_temp_view_and_supports_qualifiers(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            proc, port = _start_pgwire(os.path.join(td, "temp_rename.db"))
            cli = pg_oracle.PgWireClient("127.0.0.1", port, user="postgres", database="postgres")
            try:
                # Permanent table + view with same name to verify isolation.
                for sql in [
                    "CREATE TABLE t_ren (id INT)",
                    "INSERT INTO t_ren VALUES (100)",
                    "CREATE VIEW v_perm AS SELECT id FROM t_ren",
                    "CREATE TEMP TABLE t_ren (id INT)",
                    "INSERT INTO temp.t_ren VALUES (1), (2)",
                    "CREATE TEMP VIEW v_tmp AS SELECT id FROM t_ren",
                ]:
                    res = cli.simple_query(sql)
                    self.assertIsNone(res["sqlstate"], f"failed SQL: {sql} -> {res}")

                # Rename via explicit temp. qualifier.
                self.assertIsNone(cli.simple_query("ALTER TABLE temp.t_ren RENAME TO t_ren2")["sqlstate"])
                rt = cli.simple_query("SELECT id FROM v_tmp ORDER BY id")
                self.assertIsNone(rt["sqlstate"])
                self.assertEqual(rt["rows"], [["1"], ["2"]])

                # Permanent view must still see permanent table's row.
                rp = cli.simple_query("SELECT id FROM v_perm ORDER BY id")
                self.assertIsNone(rp["sqlstate"])
                self.assertEqual(rp["rows"], [["100"]])

                # Rename via explicit pg_temp. qualifier.
                self.assertIsNone(cli.simple_query("ALTER TABLE pg_temp.t_ren2 RENAME TO t_ren3")["sqlstate"])
                rt2 = cli.simple_query("SELECT id FROM v_tmp ORDER BY id")
                self.assertIsNone(rt2["sqlstate"])
                self.assertEqual(rt2["rows"], [["1"], ["2"]])

                # Missing temp table with explicit qualifier must error 42P01.
                miss = cli.simple_query("ALTER TABLE pg_temp.no_such_tbl RENAME TO x")
                self.assertEqual(miss["sqlstate"], "42P01", f"expected 42P01, got {miss}")

                # Renaming TEMP table to collide with an existing TEMP view must error 42P07.
                coll = cli.simple_query("ALTER TABLE temp.t_ren3 RENAME TO v_tmp")
                self.assertEqual(coll["sqlstate"], "42P07", f"expected 42P07, got {coll}")
            finally:
                cli.close()
                _stop_proc(proc)


if __name__ == "__main__":
    unittest.main()
