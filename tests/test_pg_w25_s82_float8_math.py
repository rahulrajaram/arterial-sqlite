#!/usr/bin/env python3
"""W25 S82 differential & dialect-isolation tests for PG17 float8 special math."""
from __future__ import annotations

import os
import pathlib
import shutil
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
class TestW25S82Float8Math(unittest.TestCase):
    tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_pg_proc: subprocess.Popen[bytes] | None = None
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
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s82_", dir="/fast/tmp")

        cls.art_pg_proc, pg_port_art = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.tmpdir.name, "art_pg.db")
        )
        cls.art_pg = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            pg_port_art,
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

    def _assert_pg_parity(self, sql: str) -> None:
        assert self.pg_client is not None and self.art_pg is not None
        pg = self.pg_client.simple_query(sql)
        art = self.art_pg.simple_query(sql)
        self.assertEqual(art["sqlstate"], pg["sqlstate"], f"SQLSTATE mismatch for {sql}: art={art} pg={pg}")
        if pg["sqlstate"] is None:
            self.assertEqual(art["rows"], pg["rows"], f"Rows mismatch for {sql}")

    def test_trunc_float8_and_specials(self) -> None:
        queries = [
            "SELECT trunc(float8 '0'), trunc(float8 '1004.3'), trunc(float8 '-34.84')",
            "SELECT trunc(float8 '1.2345678901234e+200'), trunc(float8 '1.2345678901234e-200')",
            "SELECT trunc(float8 '-0.5'), trunc(float8 '-0.0'), trunc(float8 'NaN'), trunc(float8 'Infinity'), trunc(float8 '-Infinity')",
            "SELECT trunc(NULL::float8)",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self._assert_pg_parity(q)

    def test_power_specials_and_errors(self) -> None:
        queries = [
            "SELECT power(float8 '144', float8 '0.5')",
            "SELECT power(float8 'NaN', float8 '0.5')",
            "SELECT power(float8 '144', float8 'NaN')",
            "SELECT power(float8 'NaN', float8 'NaN')",
            "SELECT power(float8 '-1', float8 'NaN')",
            "SELECT power(float8 '1', float8 'NaN')",
            "SELECT power(float8 'NaN', float8 '0')",
            "SELECT power(float8 'inf', float8 '0')",
            "SELECT power(float8 '-inf', float8 '0')",
            "SELECT power(float8 '0', float8 'inf')",
            "SELECT power(float8 '0', float8 '-inf')",
            "SELECT power(float8 '1', float8 'inf')",
            "SELECT power(float8 '1', float8 '-inf')",
            "SELECT power(float8 '-1', float8 'inf')",
            "SELECT power(float8 '-1', float8 '-inf')",
            "SELECT power(float8 '0.1', float8 'inf')",
            "SELECT power(float8 '-0.1', float8 'inf')",
            "SELECT power(float8 '1.1', float8 'inf')",
            "SELECT power(float8 '-1.1', float8 'inf')",
            "SELECT power(float8 '0.1', float8 '-inf')",
            "SELECT power(float8 '-0.1', float8 '-inf')",
            "SELECT power(float8 '1.1', float8 '-inf')",
            "SELECT power(float8 '-1.1', float8 '-inf')",
            "SELECT power(float8 'inf', float8 '-2')",
            "SELECT power(float8 'inf', float8 '2')",
            "SELECT power(float8 'inf', float8 'inf')",
            "SELECT power(float8 'inf', float8 '-inf')",
            "SELECT power(float8 '-inf', float8 '-2') = '0'",
            "SELECT power(float8 '-inf', float8 '-3')",
            "SELECT power(float8 '-inf', float8 '2')",
            "SELECT power(float8 '-inf', float8 '3')",
            "SELECT power(float8 '-inf', float8 '3.5')",
            "SELECT power(float8 '-inf', float8 'inf')",
            "SELECT power(float8 '-inf', float8 '-inf')",
            "SELECT power(float8 '-0.0', float8 '2'), power(float8 '-0.0', float8 '3'), power(float8 '-0.0', float8 '0')",
            "SELECT power(float8 '-0.0', float8 '-2')",
            "SELECT power(float8 '-2', float8 '0.5')",
            "SELECT power(float8 '-2', float8 '3'), power(float8 '-2', float8 '-3')",
            "SELECT power(float8 '1e200', float8 '2')",
            "SELECT power(float8 '1e-200', float8 '2')",
            "SELECT power(float8 '0.5', float8 '1074')",
            "SELECT power(float8 '0.5', float8 '1075')",
            "SELECT power(NULL::float8, float8 '0'), power(float8 '1', NULL::float8)",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self._assert_pg_parity(q)

    def test_hyperbolic_specials_and_errors(self) -> None:
        queries = [
            "SELECT sinh(float8 'infinity'), sinh(float8 '-infinity'), sinh(float8 'nan'), sinh(float8 '-0.0')",
            "SELECT sinh(float8 '711'), sinh(float8 '-711')",
            "SELECT cosh(float8 'infinity'), cosh(float8 '-infinity'), cosh(float8 'nan'), cosh(float8 '711')",
            "SELECT tanh(float8 'infinity'), tanh(float8 '-infinity'), tanh(float8 'nan'), tanh(float8 '-0.0')",
            "SELECT asinh(float8 'infinity'), asinh(float8 '-infinity'), asinh(float8 'nan'), asinh(float8 '-0.0')",
            "SELECT acosh(float8 'infinity'), acosh(float8 'nan'), acosh(float8 '1.0')",
            "SELECT acosh(float8 '-infinity')",
            "SELECT acosh(float8 '0.5')",
            "SELECT atanh(float8 'nan'), atanh(float8 '1.0'), atanh(float8 '-1.0'), atanh(float8 '-0.0')",
            "SELECT atanh(float8 'infinity')",
            "SELECT atanh(float8 '-infinity')",
            "SELECT atanh(float8 '1.5')",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self._assert_pg_parity(q)

    def test_degree_trig_erf_and_float8send(self) -> None:
        queries = [
            "SELECT x, sind(x), sind(x) IN (-1,-0.5,0,0.5,1) FROM (VALUES (0),(30),(90),(150),(180),(210),(270),(330),(360)) AS t(x)",
            "SELECT x, cosd(x), cosd(x) IN (-1,-0.5,0,0.5,1) FROM (VALUES (0),(60),(90),(120),(180),(240),(270),(300),(360)) AS t(x)",
            "SELECT x, tand(x), tand(x) IN ('-Infinity'::float8,-1,0,1,'Infinity'::float8), cotd(x), cotd(x) IN ('-Infinity'::float8,-1,0,1,'Infinity'::float8) FROM (VALUES (0),(45),(90),(135),(180),(225),(270),(315),(360)) AS t(x)",
            "SELECT x, asind(x), asind(x) IN (-90,-30,0,30,90), acosd(x), acosd(x) IN (0,60,90,120,180) FROM (VALUES (-1),(-0.5),(0),(0.5),(1)) AS t(x)",
            "SELECT x, atand(x), atand(x) IN (-90,-45,0,45,90) FROM (VALUES ('-Infinity'::float8),(-1),(0),(1),('Infinity'::float8)) AS t(x)",
            "SELECT x, y, atan2d(y, x), atan2d(y, x) IN (-90,0,90,180) FROM (SELECT 10*cosd(a), 10*sind(a) FROM generate_series(0, 360, 90) AS t(a)) AS t(x,y)",
            "SELECT sind(float8 'Infinity')",
            "SELECT cosd(float8 '-Infinity')",
            "SELECT asind(float8 '2')",
            "SELECT acosd(float8 '-2')",
            "SELECT float8send('2.2250738585072014E-308'::float8), float8send('NaN'::float8), float8send('Infinity'::float8), float8send('-0.0'::float8)",
        ]
        for q in queries:
            with self.subTest(sql=q):
                self._assert_pg_parity(q)

        assert self.pg_client is not None and self.art_pg is not None
        try:
            for efd in ("-1", "1"):
                self.pg_client.simple_query(f"SET extra_float_digits = {efd}")
                self.art_pg.simple_query(f"SET extra_float_digits = {efd}")
                with self.subTest(extra_float_digits=efd):
                    self._assert_pg_parity(
                        "SELECT x, erf(x), erfc(x) FROM (VALUES "
                        "(float8 '-infinity'), (-28), (-6), (-3.4), (-2.1), (-1.1), (-0.45), "
                        "(-1.2e-9), (-2.3e-13), (-1.2e-17), (0), (1.2e-17), (2.3e-13), (1.2e-9), "
                        "(0.45), (1.1), (2.1), (3.4), (6), (28), (float8 'infinity'), (float8 'nan')) AS t(x)"
                    )
        finally:
            self.pg_client.simple_query("RESET extra_float_digits")
            self.art_pg.simple_query("RESET extra_float_digits")

    def test_sqlite_dialect_preserved(self) -> None:
        assert self.art_sq is not None
        res = self.art_sq.simple_query(
            "SELECT trunc(12.9), power(2, 10), power(-2, 0.5), power(1e200, 2), "
            "sinh(1000), acosh(0.5), atanh(2)"
        )
        self.assertIsNone(res["sqlstate"], res)
        self.assertEqual(res["rows"], [["12.0", "1024.0", None, None, None, None, None]])

        for fn in ("erf(1)", "sind(30)", "float8send(1.0)"):
            err = self.art_sq.simple_query(f"SELECT {fn}")
            self.assertEqual(err["sqlstate"], "42883", err)


if __name__ == "__main__":
    unittest.main()
