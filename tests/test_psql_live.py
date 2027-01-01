#!/usr/bin/env python3
"""Live PostgreSQL psql compatibility regression suite.

Runs real unmodified psql meta-commands (\\dt, \\dn, \\dv, \\di, \\l, \\du,
\\d <table>) and basic SQL against arterial-sql. Pass PSQL_BIN (and optional
LD_LIBRARY_PATH) on the environment to enable; skips cleanly when absent.
"""

from __future__ import annotations

import os
import pathlib
import select
import shutil
import subprocess
import tempfile
import time
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""
DEFAULT_PSQL = os.environ.get("PSQL_BIN") or shutil.which("psql") or ""


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL)
    and pathlib.Path(DEFAULT_ARTERIAL).is_file()
    and bool(DEFAULT_PSQL)
    and pathlib.Path(DEFAULT_PSQL).is_file(),
    "arterial or psql binary unavailable",
)
class TestLivePsql(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.mkdtemp(prefix="asql-psql-live-")
        env = os.environ.copy()
        env.update(
            {
                "ASQL_ROOT": str(REPO_ROOT),
                "ASQL_MODE": "server",
                "ASQL_DB": os.path.join(cls._tmp, "live.db"),
                "ASQL_HOST": "127.0.0.1",
                "ASQL_PORT": "0",
                "ASQL_WORKERS": "1",
                "ASQL_DIALECT": "pg",
            }
        )
        cls._srv = subprocess.Popen(
            [DEFAULT_ARTERIAL, "run", str(REPO_ROOT / "load.lisp")],
            env=env,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
        )
        cls._port = None
        deadline = time.monotonic() + 30.0
        while True:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                break
            ready, _, _ = select.select([cls._srv.stdout], [], [], remaining)
            if not ready:
                break
            line = cls._srv.stdout.readline()
            if not line:
                break
            if line.startswith("READY "):
                cls._port = int(line.split()[1])
                break
        if cls._port is None:
            cls._srv.terminate()
            shutil.rmtree(cls._tmp, ignore_errors=True)
            raise RuntimeError("arterial-sql server did not emit READY <port>")
        setup = cls._run_psql(
            "CREATE TABLE items (id INT PRIMARY KEY, name TEXT NOT NULL); "
            "INSERT INTO items VALUES (1, 'widget'); "
            "CREATE VIEW item_names AS SELECT name FROM items; "
            "CREATE INDEX idx_items_name ON items (name);"
        )
        if setup.returncode != 0:
            cls._srv.terminate()
            shutil.rmtree(cls._tmp, ignore_errors=True)
            raise RuntimeError(f"schema setup failed (rc={setup.returncode}): {setup.stderr}")

    @classmethod
    def tearDownClass(cls) -> None:
        if getattr(cls, "_srv", None) is not None:
            cls._srv.terminate()
            try:
                cls._srv.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls._srv.kill()
        if getattr(cls, "_tmp", None):
            shutil.rmtree(cls._tmp, ignore_errors=True)

    @classmethod
    def _run_psql(cls, cmd: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [
                DEFAULT_PSQL,
                "-h",
                "127.0.0.1",
                "-p",
                str(cls._port),
                "-U",
                "postgres",
                "-d",
                "arterial",
                "-v",
                "ON_ERROR_STOP=1",
                "-c",
                cmd,
            ],
            capture_output=True,
            text=True,
            timeout=15,
        )

    def test_basic_sql_and_exact_mod(self) -> None:
        r = self._run_psql(
            "SELECT id, name, 1.5 % 0.4, 'Abc' LIKE 'abc', 'Abc' ILIKE 'abc' FROM items;"
        )
        self.assertEqual(r.returncode, 0, r.stderr)
        self.assertIn("widget", r.stdout)
        self.assertIn("0.3", r.stdout)
        self.assertIn("f", r.stdout)
        self.assertIn("t", r.stdout)

    def test_dt_dn_dv_di(self) -> None:
        dt = self._run_psql(r"\dt")
        self.assertEqual(dt.returncode, 0, dt.stderr)
        self.assertIn("items", dt.stdout)

        dn = self._run_psql(r"\dn")
        self.assertEqual(dn.returncode, 0, dn.stderr)
        self.assertIn("public", dn.stdout)

        dv = self._run_psql(r"\dv")
        self.assertEqual(dv.returncode, 0, dv.stderr)
        self.assertIn("item_names", dv.stdout)

        di = self._run_psql(r"\di")
        self.assertEqual(di.returncode, 0, di.stderr)
        self.assertIn("idx_items_name", di.stdout)

    def test_l_and_du(self) -> None:
        l_res = self._run_psql(r"\l")
        self.assertEqual(l_res.returncode, 0, l_res.stderr)
        self.assertIn("arterial", l_res.stdout)
        self.assertIn("UTF8", l_res.stdout)

        du = self._run_psql(r"\du")
        self.assertEqual(du.returncode, 0, du.stderr)
        self.assertIn("Superuser", du.stdout)
        self.assertIn("Create role", du.stdout)
        self.assertIn("Create DB", du.stdout)

    def test_describe_table_items(self) -> None:
        d = self._run_psql(r"\d items")
        self.assertEqual(d.returncode, 0, d.stderr)
        self.assertIn('Table "public.items"', d.stdout)
        self.assertIn("integer", d.stdout)
        self.assertIn("not null", d.stdout)
        self.assertIn("idx_items_name", d.stdout)
        self.assertNotIn("INVALID", d.stdout)


if __name__ == "__main__":
    unittest.main()
