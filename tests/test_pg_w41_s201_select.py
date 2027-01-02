#!/usr/bin/env python3
"""Wave 41 (S201): pg_input_error_info(string, type) TVF in FROM."""
from __future__ import annotations

import os
import pathlib
import shutil
import signal
import subprocess
import tempfile
import unittest

from tests.pg_oracle import (
    PG_DEFAULT_DB,
    PG_DEFAULT_HOST,
    PG_DEFAULT_USER,
    PG_SERVER_STOP_TIMEOUT_S,
    PgWireClient,
    _start_arterial_server,
)
from tests.test_pg_w29_s107_ops import _start_pg_server

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL") or "arterial"
PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW41S201Select(unittest.TestCase):
    workdir: str = ""
    pgdata: str = ""
    pg_port: int = 0
    pg_env: dict[str, str] = {}
    art_proc: subprocess.Popen[bytes] | None = None
    art_port: int = 0
    pg_client: PgWireClient
    art_client: PgWireClient

    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
        if not os.path.isdir(base_tmp):
            base_tmp = tempfile.gettempdir()
        cls.workdir = tempfile.mkdtemp(prefix="asql_w41_s201_", dir=base_tmp)
        cls.pgdata = os.path.join(cls.workdir, "pgdata")
        cls.artdb = os.path.join(cls.workdir, "art.db")

        cls.pg_port, cls.pg_env = _start_pg_server(cls.pgdata)
        cls.art_proc, cls.art_port = _start_arterial_server(
            str(REPO_ROOT), ARTERIAL_BIN, cls.artdb
        )
        cls.pg_client = PgWireClient(
            PG_DEFAULT_HOST, cls.pg_port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
        )
        cls.art_client = PgWireClient(
            PG_DEFAULT_HOST, cls.art_port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
        )

    @classmethod
    def tearDownClass(cls) -> None:
        for attr in ("pg_client", "art_client"):
            client = getattr(cls, attr, None)
            if client is not None:
                try:
                    client.close()
                except Exception:
                    pass
        if cls.art_proc is not None:
            cls.art_proc.terminate()
            try:
                cls.art_proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
            except subprocess.TimeoutExpired:
                cls.art_proc.send_signal(signal.SIGKILL)
                cls.art_proc.wait(timeout=5)
        if cls.pgdata and os.path.isdir(cls.pgdata):
            subprocess.run(
                [os.path.join(PG_BIN, "pg_ctl"), "-D", cls.pgdata, "-m", "immediate", "stop"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if cls.workdir:
            shutil.rmtree(cls.workdir, ignore_errors=True)

    def assert_error_info_parity(self, sql: str, *, expect_exact_msg: bool = False) -> None:
        pg_res = self.pg_client.simple_query(sql)
        art_res = self.art_client.simple_query(sql)
        self.assertIsNone(pg_res["sqlstate"], f"PG failed on {sql}: {pg_res}")
        self.assertIsNone(art_res["sqlstate"], f"Arterial failed on {sql}: {art_res}")
        self.assertEqual(art_res["columns"], pg_res["columns"], f"Columns mismatch for {sql}")
        self.assertEqual(len(art_res["rows"]), len(pg_res["rows"]), f"Row count mismatch for {sql}")
        for pg_row, art_row in zip(pg_res["rows"], art_res["rows"]):
            col_map_pg = dict(zip(pg_res["columns"], pg_row))
            col_map_art = dict(zip(art_res["columns"], art_row))
            self.assertEqual(
                col_map_art.get("sql_error_code"),
                col_map_pg.get("sql_error_code"),
                f"sql_error_code mismatch for {sql}: art={col_map_art} pg={col_map_pg}",
            )
            if col_map_pg.get("sql_error_code") is None:
                self.assertEqual(art_row, pg_row, f"Valid row mismatch for {sql}")
            else:
                if "message" in col_map_art:
                    self.assertIsNotNone(
                        col_map_art.get("message"),
                        f"Expected non-NULL message for invalid input {sql}",
                    )
                    if expect_exact_msg:
                        self.assertEqual(
                            col_map_art.get("message"),
                            col_map_pg.get("message"),
                            f"message mismatch for {sql}",
                        )
                if "ordinality" in col_map_art:
                    self.assertEqual(
                        col_map_art.get("ordinality"),
                        col_map_pg.get("ordinality"),
                        f"ordinality mismatch for {sql}",
                    )

    def assert_error_code_parity(self, sql: str) -> None:
        pg_res = self.pg_client.simple_query(sql)
        art_res = self.art_client.simple_query(sql)
        self.assertIsNotNone(pg_res["sqlstate"], f"Expected PG error on {sql}: {pg_res}")
        self.assertIsNotNone(art_res["sqlstate"], f"Expected Arterial error on {sql}: {art_res}")
        self.assertEqual(
            art_res["sqlstate"],
            pg_res["sqlstate"],
            f"SQLSTATE mismatch for {sql}: art={art_res} pg={pg_res}",
        )

    def test_valid_inputs_return_all_null_row(self) -> None:
        for sql in (
            "SELECT * FROM pg_input_error_info('42', 'int4')",
            "SELECT * FROM pg_input_error_info('true', 'bool')",
            "SELECT * FROM pg_input_error_info('3.14', 'float8')",
            "SELECT * FROM pg_input_error_info('123.45', 'numeric(5,2)')",
            "SELECT * FROM pg_input_error_info('{1,2,3}', 'integer[]')",
            "SELECT * FROM pg_input_error_info('{\"a\":true}', 'json')",
            "SELECT * FROM pg_input_error_info('{\"a\":1}', 'jsonb')",
            "SELECT * FROM pg_input_error_info(E'\\\\xDeAdBeEf', 'bytea')",
            "SELECT * FROM pg_input_error_info('2025-01-02', 'date')",
            "SELECT * FROM pg_input_error_info(NULL, 'int4')",
            "SELECT * FROM pg_input_error_info('42', NULL)",
        ):
            with self.subTest(sql=sql):
                self.assert_error_info_parity(sql)

    def test_wave40_regress_invalid_inputs(self) -> None:
        for sql in (
            "SELECT * FROM pg_input_error_info('{1,zed}', 'integer[]')",
            "SELECT * FROM pg_input_error_info('junk', 'bool')",
            "SELECT * FROM pg_input_error_info('1e4000', 'float8')",
            "SELECT * FROM pg_input_error_info('10000000000000000000', 'int8')",
            "SELECT * FROM pg_input_error_info('{\"a\":true', 'json')",
            "SELECT * FROM pg_input_error_info('{\"a\":true', 'jsonb')",
            "SELECT * FROM pg_input_error_info('{\"a\":1e1000000}', 'jsonb')",
            "SELECT * FROM pg_input_error_info(E'\\\\xDeAdBeE', 'bytea')",
            "SELECT * FROM pg_input_error_info(E'\\\\xDeAdBeEx', 'bytea')",
            "SELECT * FROM pg_input_error_info(E'foo\\\\99bar', 'bytea')",
        ):
            with self.subTest(sql=sql):
                self.assert_error_info_parity(sql)

    def test_projection_aliases_and_ordinality(self) -> None:
        self.assert_error_info_parity(
            "SELECT message, sql_error_code FROM pg_input_error_info('junk', 'int4')"
        )
        self.assert_error_info_parity(
            "SELECT e.sql_error_code, e.ordinality "
            "FROM pg_input_error_info('junk', 'bool') WITH ORDINALITY AS e"
        )

    def test_invalid_type_typmod_and_arity(self) -> None:
        for sql in (
            "SELECT * FROM pg_input_error_info('42', 'nosuchtype')",
            "SELECT * FROM pg_input_error_info('42', 'numeric(0)')",
            "SELECT * FROM pg_input_error_info('42')",
        ):
            with self.subTest(sql=sql):
                self.assert_error_code_parity(sql)

    def test_sqlite_dialect_unaffected(self) -> None:
        env = dict(os.environ)
        env["ASQL_DIALECT"] = "sqlite"
        env["ASQL_MODE"] = "eval"
        env["ASQL_DB"] = ":memory:"
        env["ASQL_SQL"] = "SELECT typeof(1), typeof(1.5), typeof('a'), typeof(NULL);"
        proc = subprocess.run(
            [ARTERIAL_BIN, str(REPO_ROOT / "load.lisp")],
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(proc.returncode, 0, f"SQLite smoke failed: {proc.stderr}")
        self.assertIn("integer", proc.stdout)
        self.assertIn("real", proc.stdout)
        self.assertIn("text", proc.stdout)
        self.assertIn("null", proc.stdout)


if __name__ == "__main__":
    unittest.main()
