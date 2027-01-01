#!/usr/bin/env python3
"""Unit tests for the arterial-sql interactive shell and CLI wrapper."""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""


def run_cli(
    args: list[str],
    stdin_text: str | None = None,
    env_extra: dict[str, str] | None = None,
    timeout: int = 30,
) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    if env_extra:
        env.update(env_extra)
    return subprocess.run(
        [str(BIN_PATH), *args],
        input=stdin_text,
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )


def run_shell(
    script: str,
    db_path: str = ":memory:",
    timeout: int = 30,
) -> subprocess.CompletedProcess[str]:
    args = ["--memory"] if db_path == ":memory:" else [db_path]
    return run_cli(args, stdin_text=script, timeout=timeout)


@unittest.skipUnless(
    BIN_PATH.is_file() and bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "bin/arterial-sql or arterial binary unavailable",
)
class TestArterialSqlShell(unittest.TestCase):
    def test_help_and_version(self) -> None:
        h = run_cli(["--help"])
        self.assertEqual(h.returncode, 0, h.stderr)
        self.assertIn("Usage: arterial-sql", h.stdout)
        self.assertIn("--command", h.stdout)
        self.assertIn("--memory", h.stdout)

        v = run_cli(["--version"])
        self.assertEqual(v.returncode, 0, v.stderr)
        self.assertIn("arterial-sql 0.1.0", v.stdout)

    def test_bad_cli_usage(self) -> None:
        bad_flag = run_cli(["--no-such-flag"])
        self.assertEqual(bad_flag.returncode, 2)
        self.assertIn("unknown option", bad_flag.stderr)

        conflict = run_cli(["--memory", "some.db"])
        self.assertEqual(conflict.returncode, 2)
        self.assertIn("cannot specify both", conflict.stderr)

        missing_sql = run_cli(["-c"])
        self.assertEqual(missing_sql.returncode, 2)
        self.assertIn("requires a SQL argument", missing_sql.stderr)

    def test_command_mode_eval(self) -> None:
        res = run_cli(["--memory", "-c", "SELECT 2 + 3, 'ok';"])
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "5\tok")

    def test_shell_help_and_exit_commands(self) -> None:
        res = run_shell(".help\n.quit\n")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertIn("arterial-sql 0.1.0 (:memory:)", res.stdout)
        self.assertIn("arterial-sql> ", res.stdout)
        self.assertIn(".tables", res.stdout)
        self.assertIn(".schema", res.stdout)
        self.assertIn(".mode", res.stdout)
        self.assertIn(".quit", res.stdout)
        self.assertIn(".exit", res.stdout)

        res_exit = run_shell(".exit\n")
        self.assertEqual(res_exit.returncode, 0, res_exit.stderr)

    def test_multiline_and_semicolon_in_string(self) -> None:
        script = (
            "CREATE TABLE notes\n"
            "  (id INTEGER PRIMARY KEY, body TEXT);\n"
            "INSERT INTO notes VALUES\n"
            "  (1, 'hello; world');\n"
            "SELECT id, body FROM notes;\n"
            ".quit\n"
        )
        res = run_shell(script)
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stderr, "")
        self.assertIn("          ...> ", res.stdout)
        self.assertIn("1|hello; world", res.stdout)

    def test_tables_and_schema(self) -> None:
        script = (
            "CREATE TABLE alpha (id INTEGER PRIMARY KEY, name TEXT);\n"
            "CREATE TABLE beta (k INTEGER, v TEXT);\n"
            ".tables\n"
            ".schema\n"
            ".schema alpha\n"
            ".quit\n"
        )
        res = run_shell(script)
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stderr, "")
        self.assertIn("alpha\n", res.stdout)
        self.assertIn("beta\n", res.stdout)
        self.assertIn("CREATE TABLE alpha", res.stdout)
        self.assertIn("CREATE TABLE beta", res.stdout)
        # Filter output after ".schema alpha" prompt should contain alpha, not beta
        schema_alpha_section = res.stdout.split("CREATE TABLE beta")[-1]
        self.assertIn("CREATE TABLE alpha", schema_alpha_section)

    def test_output_modes(self) -> None:
        script = (
            "CREATE TABLE items (id INTEGER, label TEXT);\n"
            "INSERT INTO items VALUES (1, 'a,b');\n"
            "INSERT INTO items VALUES (2, 'say \"hi\"');\n"
            ".mode\n"
            ".mode tabs\n"
            "SELECT id, label FROM items WHERE id = 1;\n"
            ".mode csv\n"
            "SELECT id, label FROM items ORDER BY id;\n"
            ".mode badmode\n"
            ".mode list\n"
            "SELECT id, label FROM items WHERE id = 1;\n"
            ".quit\n"
        )
        res = run_shell(script)
        self.assertEqual(res.returncode, 0)
        self.assertIn("list", res.stdout)
        self.assertIn("1\ta,b", res.stdout)
        self.assertIn('1,"a,b"', res.stdout)
        self.assertIn('2,"say ""hi"""', res.stdout)
        self.assertIn("unknown mode 'badmode'", res.stderr)
        self.assertIn("1|a,b", res.stdout)

    def test_error_recovery_and_unknown_dot_command(self) -> None:
        script = (
            ".bogus\n"
            "SELEC broken;\n"
            "SELECT 42;\n"
            ".quit\n"
        )
        res = run_shell(script)
        self.assertEqual(res.returncode, 0)
        self.assertIn("unknown command '.bogus'", res.stderr)
        self.assertIn("Error (", res.stderr)
        self.assertIn("42", res.stdout)

    def test_file_backed_persistence(self) -> None:
        with tempfile.TemporaryDirectory(prefix="asql-shell-test-") as tmp:
            db = str(pathlib.Path(tmp) / "persist.db")
            r1 = run_shell(
                "CREATE TABLE t (id INTEGER PRIMARY KEY, val TEXT);\n"
                "INSERT INTO t VALUES (1, 'saved');\n"
                ".quit\n",
                db_path=db,
            )
            self.assertEqual(r1.returncode, 0, r1.stderr)
            self.assertTrue(pathlib.Path(db).is_file())

            r2 = run_shell("SELECT id, val FROM t;\n.quit\n", db_path=db)
            self.assertEqual(r2.returncode, 0, r2.stderr)
            self.assertIn("1|saved", r2.stdout)


if __name__ == "__main__":
    unittest.main()
