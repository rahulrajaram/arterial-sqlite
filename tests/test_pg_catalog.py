#!/usr/bin/env python3
"""Unit tests for Slice S3: pg_catalog & information_schema introspection."""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""


def run_sql_script(sql: str, timeout: int = 30) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    return subprocess.run(
        [str(BIN_PATH), "--memory"],
        input=sql,
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )


def strip_shell_lines(stdout: str) -> list[str]:
    """Strip banner lines and leading 'arterial-sql> ' prompt prefixes."""
    out: list[str] = []
    for raw in stdout.splitlines():
        line = raw
        while line.startswith("arterial-sql> "):
            line = line[len("arterial-sql> "):]
        if line == "arterial-sql>":
            continue
        s = line.strip()
        if not s:
            continue
        if s.startswith("arterial-sql ") or s.startswith("Type .help"):
            continue
        out.append(s)
    return out


def run_single_query(sql: str, timeout: int = 30) -> list[list[str]]:
    """Run SQL in a fresh :memory: session and return parsed data rows."""
    proc = run_sql_script(sql.rstrip().rstrip(";") + ";\n", timeout=timeout)
    if proc.returncode != 0:
        raise AssertionError(
            f"SQL failed (rc={proc.returncode}): {sql}\nstdout:\n{proc.stdout}\nstderr:\n{proc.stderr}"
        )
    rows: list[list[str]] = []
    for s in strip_shell_lines(proc.stdout):
        if "|" in s:
            rows.append([part.strip() for part in s.split("|")])
        else:
            rows.append([s])
    return rows


@unittest.skipUnless(
    BIN_PATH.is_file() and bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "bin/arterial-sql or arterial binary unavailable",
)
class TestPgCatalog(unittest.TestCase):
    def test_stable_oids_across_earlier_table_insertion(self) -> None:
        script = (
            "CREATE TABLE m_items (id INT PRIMARY KEY, name TEXT NOT NULL);\n"
            "SELECT 'M1', oid, relname FROM pg_catalog.pg_class WHERE relname = 'm_items';\n"
            "CREATE TABLE a_alpha (id INT);\n"
            "SELECT 'M2', oid, relname FROM pg_catalog.pg_class WHERE relname = 'm_items';\n"
            "SELECT 'A2', oid, relname FROM pg_catalog.pg_class WHERE relname = 'a_alpha';\n"
        )
        proc = run_sql_script(script)
        self.assertEqual(proc.returncode, 0, proc.stderr)

        found: dict[str, int] = {}
        for line in strip_shell_lines(proc.stdout):
            parts = [p.strip() for p in line.split("|")]
            if len(parts) == 3 and parts[0] in ("M1", "M2", "A2"):
                found[parts[0]] = int(parts[1])

        self.assertIn("M1", found, proc.stdout)
        self.assertIn("M2", found, proc.stdout)
        self.assertIn("A2", found, proc.stdout)
        self.assertEqual(found["M1"], found["M2"], "m_items OID shifted after adding a_alpha")
        self.assertGreaterEqual(found["M1"], 16384)
        self.assertGreaterEqual(found["A2"], 16384)
        self.assertNotEqual(found["M1"], found["A2"])

    def test_pg_type_expanded_columns(self) -> None:
        rows = run_single_query(
            "SELECT oid, typname, typnamespace, typtype, typbasetype, "
            "typcategory, typlen, typbyval, typelem, typarray "
            "FROM pg_catalog.pg_type WHERE typname = 'int4'"
        )
        self.assertEqual(len(rows), 1, rows)
        r = rows[0]
        self.assertEqual(r[0], "23")
        self.assertEqual(r[1], "int4")
        self.assertEqual(r[2], "11")
        self.assertEqual(r[3], "b")
        self.assertEqual(r[4], "0")
        self.assertEqual(r[5], "N")
        self.assertEqual(r[6], "4")
        self.assertEqual(r[7], "1")
        self.assertEqual(r[8], "0")
        self.assertEqual(r[9], "1007")

    def test_pg_class_expanded_columns_and_relkinds(self) -> None:
        script = (
            "CREATE TABLE users (id INT PRIMARY KEY, email TEXT NOT NULL CHECK (length(email) > 0));\n"
            "INSERT INTO users VALUES (1, 'a@b.com'), (2, 'c@d.com');\n"
            "CREATE UNIQUE INDEX idx_users_email ON users (email);\n"
            "CREATE VIEW active_users AS SELECT id, email FROM users;\n"
            "SELECT relname, relnamespace, relowner, relkind, reltuples, relpages, "
            "relpersistence, relhasindex, relchecks "
            "FROM pg_catalog.pg_class ORDER BY relname;\n"
        )
        proc = run_sql_script(script)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        by_name: dict[str, list[str]] = {}
        for line in strip_shell_lines(proc.stdout):
            parts = [p.strip() for p in line.split("|")]
            if len(parts) == 9:
                by_name[parts[0]] = parts

        self.assertIn("users", by_name, proc.stdout)
        self.assertIn("idx_users_email", by_name, proc.stdout)
        self.assertIn("active_users", by_name, proc.stdout)

        u = by_name["users"]
        self.assertEqual(u[1], "2200")
        self.assertEqual(u[2], "10")
        self.assertEqual(u[3], "r")
        self.assertEqual(u[4], "2")
        self.assertEqual(u[5], "1")
        self.assertEqual(u[6], "p")
        self.assertEqual(u[7], "1")
        self.assertEqual(u[8], "1")

        self.assertEqual(by_name["idx_users_email"][3], "i")
        self.assertEqual(by_name["active_users"][3], "v")

    def test_pg_catalog_virtual_tables(self) -> None:
        script = (
            "CREATE TABLE orders (id INT PRIMARY KEY, total NUMERIC);\n"
            "CREATE INDEX idx_orders_total ON orders (total);\n"
            "CREATE VIEW order_ids AS SELECT id FROM orders;\n"
            "SELECT 'ATTR', attname, atttypid, attnum, attnotnull, attisdropped "
            "FROM pg_catalog.pg_attribute a JOIN pg_catalog.pg_class c ON a.attrelid = c.oid "
            "WHERE c.relname = 'orders' ORDER BY attnum;\n"
            "SELECT 'DB', oid, datname, datdba, encoding FROM pg_catalog.pg_database;\n"
            "SELECT 'SET', name, setting FROM pg_catalog.pg_settings WHERE name = 'server_version';\n"
            "SELECT 'ROLE', oid, rolname, rolsuper, rolcanlogin FROM pg_catalog.pg_roles;\n"
            "SELECT 'USER', oid, rolname, rolsuper, rolcanlogin FROM pg_catalog.pg_user;\n"
            "SELECT 'TBL', schemaname, tablename, tableowner FROM pg_catalog.pg_tables WHERE tablename = 'orders';\n"
            "SELECT 'VW', schemaname, viewname, viewowner, definition FROM pg_catalog.pg_views WHERE viewname = 'order_ids';\n"
            "SELECT 'IDX', schemaname, tablename, indexname, indexdef FROM pg_catalog.pg_indexes WHERE indexname = 'idx_orders_total';\n"
        )
        proc = run_sql_script(script)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        out = proc.stdout

        self.assertIn("ATTR|id|23|1|1|0", out)
        self.assertIn("ATTR|total|1700|2|0|0", out)
        self.assertIn("DB|13442|arterial|10|6", out)
        self.assertIn("SET|server_version|15.0", out)
        self.assertIn("ROLE|10|postgres|1|1", out)
        self.assertIn("USER|10|postgres|1|1", out)
        self.assertIn("TBL|public|orders|postgres", out)
        self.assertIn("VW|public|order_ids|postgres|", out)
        self.assertIn("IDX|public|orders|idx_orders_total|CREATE INDEX idx_orders_total ON orders (total)", out)

    def test_information_schema_tables(self) -> None:
        script = (
            "CREATE TABLE items (id INT PRIMARY KEY, label VARCHAR(64));\n"
            "CREATE VIEW item_labels AS SELECT label FROM items;\n"
            "SELECT 'SCH', catalog_name, schema_name, schema_owner "
            "FROM information_schema.schemata ORDER BY schema_name;\n"
            "SELECT 'TBL', table_catalog, table_schema, table_name, table_type "
            "FROM information_schema.tables ORDER BY table_name;\n"
            "SELECT 'COL', table_name, column_name, ordinal_position, is_nullable, data_type "
            "FROM information_schema.columns WHERE table_name = 'items' ORDER BY ordinal_position;\n"
            "SELECT 'VW', table_catalog, table_schema, table_name "
            "FROM information_schema.views WHERE table_name = 'item_labels';\n"
        )
        proc = run_sql_script(script)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        out = proc.stdout

        self.assertIn("SCH|arterial|information_schema|postgres", out)
        self.assertIn("SCH|arterial|pg_catalog|postgres", out)
        self.assertIn("SCH|arterial|public|postgres", out)
        self.assertIn("TBL|arterial|public|item_labels|VIEW", out)
        self.assertIn("TBL|arterial|public|items|BASE TABLE", out)
        self.assertIn("COL|items|id|1|NO|integer", out)
        self.assertIn("COL|items|label|2|YES|character varying", out)
        self.assertIn("VW|arterial|public|item_labels", out)

    def test_pg_introspection_scalar_functions(self) -> None:
        rows = run_single_query(
            "SELECT current_database(), pg_backend_pid() > 0, pg_is_in_recovery(), "
            "pg_table_is_visible(16384), format_type(23, -1), format_type(1043, -1), "
            "format_type(1043, 64), format_type(700, -1), format_type(701, -1), "
            "format_type(1083, -1), format_type(1042, 12), "
            "format_type(1043, NULL), "
            "pg_get_userbyid(10), pg_get_userbyid(999)"
        )
        self.assertEqual(len(rows), 1, rows)
        r = rows[0]
        self.assertEqual(r[0], "arterial")
        self.assertEqual(r[1], "1")
        self.assertEqual(r[2], "0")
        self.assertEqual(r[3], "1")
        self.assertEqual(r[4], "integer")
        self.assertEqual(r[5], "character varying")
        self.assertEqual(r[6], "character varying(60)")
        self.assertEqual(r[7], "real")
        self.assertEqual(r[8], "double precision")
        self.assertEqual(r[9], "time without time zone")
        self.assertEqual(r[10], "character(8)")
        self.assertEqual(r[11], "character varying")
        self.assertEqual(r[12], "postgres")
        self.assertEqual(r[13], "unknown (OID=999)")


if __name__ == "__main__":
    unittest.main()
