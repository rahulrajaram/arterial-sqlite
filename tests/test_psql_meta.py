#!/usr/bin/env python3
"""Unit tests for Slice S21: pg_catalog additions for psql \\dt/\\dn/\\d and regex ops."""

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
class TestPsqlMeta(unittest.TestCase):
    def test_pg_am_rows_and_columns(self) -> None:
        rows = run_single_query("SELECT oid, amname FROM pg_catalog.pg_am ORDER BY oid")
        self.assertEqual(rows, [["2", "heap"], ["403", "btree"]])

    def test_pg_class_relam_for_table_index_view(self) -> None:
        script = (
            "CREATE TABLE items (id INT PRIMARY KEY, name TEXT);\n"
            "CREATE INDEX idx_items_name ON items (name);\n"
            "CREATE VIEW item_names AS SELECT name FROM items;\n"
            "SELECT relname, relkind, relam FROM pg_catalog.pg_class ORDER BY relname;\n"
        )
        proc = run_sql_script(script)
        self.assertEqual(proc.returncode, 0, proc.stderr)
        by_name: dict[str, tuple[str, str]] = {}
        for line in strip_shell_lines(proc.stdout):
            parts = [p.strip() for p in line.split("|")]
            if len(parts) == 3:
                by_name[parts[0]] = (parts[1], parts[2])
        self.assertEqual(by_name.get("items"), ("r", "2"))
        self.assertEqual(by_name.get("idx_items_name"), ("i", "403"))
        self.assertEqual(by_name.get("item_names"), ("v", "0"))

    def test_pg_namespace_nspowner(self) -> None:
        rows = run_single_query(
            "SELECT oid, nspname, nspowner FROM pg_catalog.pg_namespace ORDER BY oid"
        )
        self.assertEqual(
            rows,
            [
                ["11", "pg_catalog", "10"],
                ["2200", "public", "10"],
                ["13441", "information_schema", "10"],
            ],
        )

    def test_eval_binary_regex_operators(self) -> None:
        lisp = (
            f'(load "{REPO_ROOT}/load.lisp") '
            "(let ((ec (asql.exec::make-ectx))) "
            "  (labels ((ev (op l r) "
            "             (asql.exec::eval-expr "
            "               (asql.sql:make-binary-expr "
            "                 :op op "
            "                 :left (asql.sql:make-lit-expr :value l) "
            "                 :right (asql.sql:make-lit-expr :value r)) "
            "               ec)) "
            "           (fmt (v) (if (asql.exec::sql-null-p v) \"NULL\" (princ-to-string v)))) "
            "    (format t \"~A|~A|~A|~A|~A|~A|~A|~A|~A|~A~%\" "
            "      (fmt (ev :pg-regex \"pg_toast\" \"^pg_\")) "
            "      (fmt (ev :pg-regex \"public\" \"^pg_\")) "
            "      (fmt (ev :pg-regex \"PG_toast\" \"^pg_\")) "
            "      (fmt (ev :pg-regex-ci \"PG_toast\" \"^pg_\")) "
            "      (fmt (ev :pg-not-regex \"pg_toast\" \"^pg_\")) "
            "      (fmt (ev :pg-not-regex \"public\" \"^pg_\")) "
            "      (fmt (ev :pg-not-regex-ci \"PG_toast\" \"^pg_\")) "
            "      (fmt (ev :pg-not-regex-ci \"public\" \"^pg_\")) "
            "      (fmt (ev :pg-regex \"pg_toast\" \"^(pg_|information_schema)\")) "
            "      (fmt (ev :pg-regex :null \"^pg_\"))) "
            "    (format t \"~A|~A~%\" "
            "      (fmt (ev :pg-regex \"pg_toast\" :null)) "
            "      (fmt (ev :pg-not-regex :null \"^pg_\")))))"
        )
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        env.pop("ASQL_MODE", None)
        proc = subprocess.run(
            [DEFAULT_ARTERIAL, "eval", "-p", lisp],
            text=True,
            capture_output=True,
            cwd=str(REPO_ROOT),
            env=env,
            timeout=30,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr + proc.stdout)
        lines = [ln.strip() for ln in proc.stdout.splitlines() if ln.strip() and "|" in ln]
        self.assertGreaterEqual(len(lines), 2, proc.stdout)
        self.assertEqual(lines[-2], "1|0|0|1|0|1|0|1|1|NULL")
        self.assertEqual(lines[-1], "NULL|NULL")


if __name__ == "__main__":
    unittest.main()
