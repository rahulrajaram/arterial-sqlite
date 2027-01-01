#!/usr/bin/env python3
"""W24 S78 differential & dialect-isolation tests for PG17 float8/float4 formatting."""
from __future__ import annotations

import os
import pathlib
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = (
    os.environ.get("ARTERIAL_BIN")
    or shutil.which("arterial")
    or "/fast/tmp/arterial-c56/arterial"
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402
from test_pgwire_wave2 import (  # noqa: E402
    OID_FLOAT4,
    OID_FLOAT8,
    _PgConn,
    _parse_messages,
)


def _resolve_pg() -> tuple[str | None, str | None]:
    pg_bin = os.environ.get("PG_BIN")
    if not pg_bin:
        found = shutil.which("initdb")
        pg_bin = os.path.dirname(os.path.realpath(found)) if found else None
    pg_lib = os.environ.get("PG_LIB")
    return pg_bin, pg_lib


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
    assert proc.stdout is not None and proc.stderr is not None
    while True:
        line = proc.stdout.readline()
        if not line:
            err = proc.stderr.read().decode("utf-8", "replace")
            raise RuntimeError(f"arterial-sql exited early ({proc.returncode}): {err}")
        text = line.decode("utf-8", "replace").strip()
        if text.startswith("READY "):
            return proc, int(text.split()[1])


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestW24S78Float8Fmt(unittest.TestCase):
    tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_pg_proc: subprocess.Popen[bytes] | None = None
    art_pg_port: int = 0
    art_pg: pg_oracle.PgWireClient | None = None
    art_sq_proc: subprocess.Popen[bytes] | None = None
    art_sq: pg_oracle.PgWireClient | None = None
    pg_dir: str | None = None
    pg_bin: str | None = None
    pg_env: dict[str, str] | None = None
    pg_client: pg_oracle.PgWireClient | None = None

    @classmethod
    def setUpClass(cls) -> None:
        pg_bin, pg_lib = _resolve_pg()
        if not pg_bin or not os.path.isfile(os.path.join(pg_bin, "initdb")):
            raise unittest.SkipTest("PostgreSQL 17 binaries unavailable (set PG_BIN)")
        cls.pg_bin = pg_bin
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s78_", dir="/fast/tmp")

        cls.art_pg_proc, cls.art_pg_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.tmpdir.name, "art_pg.db")
        )
        cls.art_pg = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            cls.art_pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

        cls.art_sq_proc, sq_port_art = _start_server(
            os.path.join(cls.tmpdir.name, "art_sq.db"), "sqlite"
        )
        cls.art_sq = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            sq_port_art,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

        cls.pg_dir = os.path.join(cls.tmpdir.name, "pgdata")
        cls.pg_env = os.environ.copy()
        cls.pg_env["LC_ALL"] = "C"
        if pg_lib:
            existing = cls.pg_env.get("LD_LIBRARY_PATH", "")
            cls.pg_env["LD_LIBRARY_PATH"] = f"{pg_lib}:{existing}" if existing else pg_lib
        subprocess.run(
            [
                os.path.join(pg_bin, "initdb"),
                "-D",
                cls.pg_dir,
                "-U",
                pg_oracle.PG_DEFAULT_USER,
                "--auth=trust",
                "-E",
                "UTF8",
                "--locale=C",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        pg_port = pg_oracle._pick_free_port()
        subprocess.run(
            [
                os.path.join(pg_bin, "pg_ctl"),
                "-D",
                cls.pg_dir,
                "-l",
                os.path.join(cls.tmpdir.name, "pg.log"),
                "-o",
                f"-p {pg_port} -k {cls.tmpdir.name} -h 127.0.0.1",
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
        )
        cls.pg_client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        for client in (cls.art_pg, cls.art_sq, cls.pg_client):
            if client is not None:
                client.close()
        for proc in (cls.art_pg_proc, cls.art_sq_proc):
            if proc is not None:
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
        if cls.pg_dir and cls.pg_bin and cls.pg_env:
            subprocess.run(
                [os.path.join(cls.pg_bin, "pg_ctl"), "-D", cls.pg_dir, "stop", "-m", "fast"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()

    def _assert_pg_match(self, sql: str) -> None:
        assert self.pg_client is not None and self.art_pg is not None
        pg = self.pg_client.simple_query(sql)
        art = self.art_pg.simple_query(sql)
        self.assertIsNone(pg["sqlstate"], f"PG failed on {sql}: {pg}")
        self.assertIsNone(art["sqlstate"], f"ART failed on {sql}: {art}")
        self.assertEqual(art["rows"], pg["rows"], f"PG parity mismatch for: {sql}")

    def test_float8_float4_shortest_decimal_and_sci_thresholds(self) -> None:
        queries = [
            "SELECT 0.0::float8, '-0.0'::float8, 0.0::float4, '-0.0'::float4",
            "SELECT 1.2345678901234e+200::float8, 1.2345678901234e-200::float8, "
            "-1.2345678901234e+200::float8, -1.2345678901234e-200::float8",
            "SELECT 999999999999999::float8, 1000000000000000::float8, 999999999999999.9::float8, "
            "0.0001::float8, 0.00009999999999999999::float8, 1e-5::float8",
            "SELECT 999999::float4, 1000000::float4, 99999.9::float4, 100000.1::float4, "
            "0.0001::float4, 0.0000999999::float4, 1.401298e-45::float4, 3.4028235e+38::float4",
            "SELECT '5e-324'::float8, '2.2250738585072014E-308'::float8, '1.7976931348623157e308'::float8",
            # Ryu strict-open-interval & tie-to-even cases from float8.sql
            "SELECT '1e23'::float8, '18014398509481992'::float8, '20266198323167248'::float8, "
            "'2.98023223876953125e-8'::float8",
            # ::text casts use PG float8out format
            "SELECT (0.0::float8)::text, ('-0.0'::float8)::text, "
            "(1.2345678901234e+200::float8)::text, (1.2345678901234e-200::float8)::text",
            # NaN / Infinity
            "SELECT 'NaN'::float8, 'Infinity'::float8, '-Infinity'::float8, "
            "'NaN'::float4, 'Infinity'::float4, '-Infinity'::float4",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self._assert_pg_match(q)

    def test_float8_tbl_round_ceil_floor(self) -> None:
        assert self.pg_client is not None and self.art_pg is not None
        for c in (self.pg_client, self.art_pg):
            c.simple_query("DROP TABLE IF EXISTS s78_f8")
            c.simple_query("CREATE TEMP TABLE s78_f8 (f1 float8)")
            c.simple_query(
                "INSERT INTO s78_f8 VALUES ('0.0'), ('1004.30'), ('-34.84'), "
                "('1.2345678901234e+200'), ('1.2345678901234e-200')"
            )
        for q in (
            "SELECT * FROM s78_f8",
            "SELECT f1, f1 * '-10' AS x FROM s78_f8 WHERE f1 > 0.0",
            "SELECT f1, round(f1) AS r, ceil(f1) AS c, floor(f1) AS fl FROM s78_f8",
        ):
            with self.subTest(sql=q):
                self._assert_pg_match(q)

    def test_extra_float_digits_setting_parity(self) -> None:
        assert self.pg_client is not None and self.art_pg is not None
        try:
            for efd in ("0", "-1", "-2", "-15", "3", "1"):
                for c in (self.pg_client, self.art_pg):
                    res = c.simple_query(f"SET extra_float_digits = {efd}")
                    self.assertIsNone(res["sqlstate"], res)
                with self.subTest(efd=efd):
                    if efd in ("0", "-1", "-2", "-15"):
                        self._assert_pg_match(
                            "SELECT sinh(1.0::float8), cosh(1.0::float8), tanh(1.0::float8), "
                            "acosh(2.0::float8), atanh(0.5::float8), exp(ln(1004.3::float8))"
                        )
                    else:
                        self._assert_pg_match(
                            "SELECT sinh(1.0::float8), cosh(1.0::float8), tanh(1.0::float8), "
                            "exp(ln(1004.3::float8))"
                        )
                    self._assert_pg_match(
                        "SELECT 1.2345678901234567::float8, 1.2345678901234e+200::float8, "
                        "1.2345678901234e-200::float8, 999999999999999.9::float8, "
                        "12345.05::float4, 123456.789::float4, 1.401298e-45::float4"
                    )
            for c in (self.pg_client, self.art_pg):
                c.simple_query("RESET extra_float_digits")
            self._assert_pg_match("SELECT sinh(1.0::float8), exp(ln(1004.3::float8))")
        finally:
            for c in (self.pg_client, self.art_pg):
                c.simple_query("RESET extra_float_digits")

    def test_extended_binary_and_text_specials(self) -> None:
        conn = _PgConn(pg_oracle.PG_DEFAULT_HOST, self.art_pg_port)
        try:
            # Binary round-trip for finite and non-finite float4/float8
            cases = [
                (OID_FLOAT8, struct.pack("!d", 1.2345678901234e200)),
                (OID_FLOAT8, struct.pack("!d", -0.0)),
                (OID_FLOAT8, b"\x7f\xf8\x00\x00\x00\x00\x00\x00"),  # NaN
                (OID_FLOAT8, b"\x7f\xf0\x00\x00\x00\x00\x00\x00"),  # +Inf
                (OID_FLOAT8, b"\xff\xf0\x00\x00\x00\x00\x00\x00"),  # -Inf
                (OID_FLOAT4, struct.pack("!f", 12345.05)),
                (OID_FLOAT4, b"\x7f\xc0\x00\x00"),                  # NaN
                (OID_FLOAT4, b"\x7f\x80\x00\x00"),                  # +Inf
                (OID_FLOAT4, b"\xff\x80\x00\x00"),                  # -Inf
            ]
            for oid, raw in cases:
                msgs = conn.extended_query("SELECT $1", [oid], [1], [raw], [1])
                _, rows, err = _parse_messages(msgs)
                self.assertIsNone(err, err)
                self.assertEqual(rows, [[raw]])

            # Extended query text format for special floats bound in binary
            msgs = conn.extended_query(
                "SELECT $1, $2, $3",
                [OID_FLOAT8, OID_FLOAT8, OID_FLOAT8],
                [1, 1, 1],
                [
                    b"\x7f\xf8\x00\x00\x00\x00\x00\x00",
                    b"\x7f\xf0\x00\x00\x00\x00\x00\x00",
                    b"\xff\xf0\x00\x00\x00\x00\x00\x00",
                ],
                [0, 0, 0],
            )
            _, rows, err = _parse_messages(msgs)
            self.assertIsNone(err, err)
            self.assertEqual(rows, [[b"NaN", b"Infinity", b"-Infinity"]])
        finally:
            conn.close()

    def test_copy_stdout_float_formatting(self) -> None:
        conn = _PgConn(pg_oracle.PG_DEFAULT_HOST, self.art_pg_port)
        try:
            _parse_messages(conn.simple_query("DROP TABLE IF EXISTS s78_cp"))
            _parse_messages(conn.simple_query("CREATE TEMP TABLE s78_cp (x float8)"))
            _parse_messages(
                conn.simple_query(
                    "INSERT INTO s78_cp VALUES (0.0), ('-0.0'), (1.2345678901234e+200), (1.2345678901234e-200)"
                )
            )
            msgs = conn.simple_query("COPY s78_cp TO STDOUT")
            copy_lines = [payload.decode("utf-8") for tag, payload in msgs if tag == b"d"]
            self.assertEqual(
                copy_lines,
                ["0\n", "-0\n", "1.2345678901234e+200\n", "1.2345678901234e-200\n"],
            )
        finally:
            conn.close()

    def test_sqlite_dialect_preserved(self) -> None:
        assert self.art_sq is not None
        res = self.art_sq.simple_query(
            "SELECT CAST(0 AS REAL), CAST('-0.0' AS REAL), CAST(-3 AS REAL), CAST(0.0 AS TEXT)"
        )
        self.assertIsNone(res["sqlstate"], res)
        self.assertEqual(res["rows"], [["0.0", "-0.0", "-3.0", "0.0"]])


if __name__ == "__main__":
    unittest.main()
