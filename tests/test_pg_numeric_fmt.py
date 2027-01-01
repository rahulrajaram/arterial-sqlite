#!/usr/bin/env python3
"""Tests for PG-mode NUMERIC(p, s) / DECIMAL(p, s) trailing-zero formatting in pgwire."""

from __future__ import annotations

import os
import pathlib
import shutil
import socket
import subprocess
import sys
import tempfile
import time
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _start_server(db_path: str, dialect: str) -> tuple[subprocess.Popen[bytes], int]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_MODE"] = "server"
    env["ASQL_DIALECT"] = dialect
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = pg_oracle.PG_DEFAULT_HOST
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = "1"
    proc = subprocess.Popen(
        [DEFAULT_ARTERIAL, "run", str(REPO_ROOT / "load.lisp")],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )
    deadline = time.monotonic() + 30.0
    assert proc.stdout is not None and proc.stderr is not None
    while time.monotonic() < deadline:
        line = proc.stdout.readline()
        if not line:
            err = proc.stderr.read().decode("utf-8", "replace")
            raise RuntimeError(f"arterial-sql exited early ({proc.returncode}): {err}")
        text = line.decode("utf-8", "replace").strip()
        if text.startswith("READY "):
            return proc, int(text.split()[1])
    proc.kill()
    raise RuntimeError("arterial-sql did not emit READY in time")


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestPgNumericFmt(unittest.TestCase):
    _pg_srv: subprocess.Popen[bytes] | None = None
    _pg_port: int = 0
    _sq_srv: subprocess.Popen[bytes] | None = None
    _sq_port: int = 0
    _tmp: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = os.environ.get("TMPDIR") or tempfile.gettempdir()
        cls._tmp = tempfile.mkdtemp(prefix="asql-numfmt-", dir=base_tmp)
        cls._pg_srv, cls._pg_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls._tmp, "pg.db")
        )
        cls._sq_srv, cls._sq_port = _start_server(
            os.path.join(cls._tmp, "sqlite.db"), "sqlite"
        )
        pg = cls._pg_client()
        try:
            pg.simple_query(
                "CREATE TABLE acct (id INTEGER PRIMARY KEY, amt NUMERIC(12, 2), "
                "rate DECIMAL(10, 3), dbl DOUBLE PRECISION, raw_num NUMERIC)"
            )
            pg.simple_query(
                "INSERT INTO acct (id, amt, rate, dbl, raw_num) VALUES "
                "(1, 0, 1.5, 1.5, 12.5), "
                "(2, 199, 2.0, 2.0, 199.0), "
                "(3, 12.5, 0, 0.0, 0.0), "
                "(4, 25871.94, 3.125, 3.25, 3.25), "
                "(5, -12.5, -0.1, -0.5, -1.5)"
            )
        finally:
            pg.close()

        sq = cls._sq_client()
        try:
            sq.simple_query("CREATE TABLE sq_acct (id INTEGER PRIMARY KEY, amt NUMERIC(12, 2))")
            sq.simple_query("INSERT INTO sq_acct (id, amt) VALUES (1, 0), (2, 199.0), (3, 12.5)")
        finally:
            sq.close()

    @classmethod
    def tearDownClass(cls) -> None:
        for srv in (cls._pg_srv, cls._sq_srv):
            if srv is not None:
                srv.terminate()
                try:
                    srv.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    srv.kill()
                if srv.stdout is not None:
                    srv.stdout.close()
                if srv.stderr is not None:
                    srv.stderr.close()
        cls._pg_srv = None
        cls._sq_srv = None
        if cls._tmp:
            shutil.rmtree(cls._tmp, ignore_errors=True)
            cls._tmp = ""

    @classmethod
    def _pg_client(cls) -> pg_oracle.PgWireClient:
        return pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            cls._pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )

    @classmethod
    def _sq_client(cls) -> pg_oracle.PgWireClient:
        return pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            cls._sq_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )

    def test_numeric_column_values(self) -> None:
        c = self._pg_client()
        try:
            res = c.simple_query("SELECT id, amt, rate FROM acct ORDER BY id")
            self.assertIsNone(res["sqlstate"], res)
            self.assertEqual(
                res["rows"],
                [
                    ["1", "0.00", "1.500"],
                    ["2", "199.00", "2.000"],
                    ["3", "12.50", "0.000"],
                    ["4", "25871.94", "3.125"],
                    ["5", "-12.50", "-0.100"],
                ],
            )
        finally:
            c.close()

    def test_sum_coalesce_and_arithmetic(self) -> None:
        c = self._pg_client()
        try:
            res = c.simple_query(
                "SELECT SUM(amt), COALESCE(SUM(amt), 0), "
                "COALESCE((SELECT SUM(amt) FROM acct WHERE id = 999), 0), "
                "SUM(amt) - 26070.94 "
                "FROM acct"
            )
            self.assertIsNone(res["sqlstate"], res)
            self.assertEqual(res["rows"], [["26070.94", "26070.94", "0.00", "0.00"]])
        finally:
            c.close()

    def test_cte_and_window_propagation(self) -> None:
        c = self._pg_client()
        try:
            res = c.simple_query(
                "WITH totals AS (SELECT id, SUM(amt) AS s FROM acct WHERE id IN (1, 2) GROUP BY id) "
                "SELECT id, s, SUM(s) OVER () FROM totals ORDER BY id"
            )
            self.assertIsNone(res["sqlstate"], res)
            self.assertEqual(
                res["rows"],
                [
                    ["1", "0.00", "199.00"],
                    ["2", "199.00", "199.00"],
                ],
            )
        finally:
            c.close()

    def test_returning_numeric_scale(self) -> None:
        c = self._pg_client()
        try:
            ins = c.simple_query(
                "INSERT INTO acct (id, amt, rate, dbl, raw_num) "
                "VALUES (100, 199.00, 1.2, 1.2, 1.2) RETURNING id, amt, rate"
            )
            self.assertIsNone(ins["sqlstate"], ins)
            self.assertEqual(ins["rows"], [["100", "199.00", "1.200"]])

            upd = c.simple_query(
                "UPDATE acct SET amt = 0 WHERE id = 100 RETURNING id, amt"
            )
            self.assertIsNone(upd["sqlstate"], upd)
            self.assertEqual(upd["rows"], [["100", "0.00"]])

            dele = c.simple_query("DELETE FROM acct WHERE id = 100 RETURNING id, amt")
            self.assertIsNone(dele["sqlstate"], dele)
            self.assertEqual(dele["rows"], [["100", "0.00"]])
        finally:
            c.close()

    def test_cast_numeric_literal_and_typmod(self) -> None:
        c = self._pg_client()
        try:
            res = c.simple_query(
                "SELECT CAST('12.50' AS NUMERIC), CAST('0.00' AS NUMERIC), "
                "CAST(199 AS NUMERIC(12, 2)), CAST(12.5 AS DECIMAL(8, 3))"
            )
            self.assertIsNone(res["sqlstate"], res)
            self.assertEqual(res["rows"], [["12.50", "0.00", "199.00", "12.500"]])
        finally:
            c.close()

    def test_non_scaled_types_unaffected(self) -> None:
        c = self._pg_client()
        try:
            res = c.simple_query("SELECT id, dbl, raw_num FROM acct ORDER BY id")
            self.assertIsNone(res["sqlstate"], res)
            self.assertEqual(
                res["rows"],
                [
                    ["1", "1.5", "12.5"],
                    ["2", "2.0", "199.0"],
                    ["3", "0.0", "0.0"],
                    ["4", "3.25", "3.25"],
                    ["5", "-0.5", "-1.5"],
                ],
            )
        finally:
            c.close()

    def test_sqlite_mode_unaffected(self) -> None:
        c = self._sq_client()
        try:
            res = c.simple_query("SELECT id, amt FROM sq_acct ORDER BY id")
            self.assertIsNone(res["sqlstate"], res)
            self.assertEqual(
                res["rows"],
                [
                    ["1", "0"],
                    ["2", "199"],
                    ["3", "12.5"],
                ],
            )
        finally:
            c.close()


if __name__ == "__main__":
    unittest.main()
