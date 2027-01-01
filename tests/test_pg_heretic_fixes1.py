#!/usr/bin/env python3
"""Slice S55: Regression tests for Heretic PR #21-#23 review fixes (verified against PG 17.12)."""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import tempfile
import unittest

from tests.test_perf_pgwire import _start_server, _stop_server
from tests.test_pgwire_wave2 import (
    OID_INT2,
    OID_INT4,
    OID_INT8,
    _PgConn,
    _parse_messages,
)

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""


def run_sql(sql: str, dialect: str = "pg", timeout: int = 30) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    env["ASQL_DIALECT"] = dialect
    return subprocess.run(
        [str(BIN_PATH), "--memory", "-c", sql],
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )


@unittest.skipUnless(
    BIN_PATH.is_file() and bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "bin/arterial-sql or arterial binary unavailable",
)
class TestPgHereticFixes1(unittest.TestCase):
    def _assert_pg_last(self, sql: str, expected: str) -> None:
        with self.subTest(sql=sql):
            res = run_sql(sql)
            self.assertEqual(res.returncode, 0, res.stderr)
            lines = [ln for ln in res.stdout.splitlines() if ln != ""]
            self.assertEqual(lines[-1], expected, f"stdout={res.stdout!r}")

    def _assert_pg_err(self, sql: str, code: str, msg_substr: str | None = None) -> None:
        with self.subTest(sql=sql, code=code):
            res = run_sql(sql)
            self.assertNotEqual(res.returncode, 0, f"expected error {code}, got stdout={res.stdout!r}")
            self.assertIn(code, res.stderr, res.stderr)
            if msg_substr is not None:
                self.assertIn(msg_substr, res.stderr, res.stderr)

    # Item 1 & 2: %agg-pg-parse-num-arg non-finite strings + regr_count fast path
    def test_binary_agg_special_float_strings_and_regr_count(self) -> None:
        self._assert_pg_last("SELECT regr_count(1::float8, 'inf');", "1")
        self._assert_pg_last("SELECT regr_count(1::float8, '-inf');", "1")
        self._assert_pg_last("SELECT regr_count(1::float8, 'nan');", "1")
        self._assert_pg_last("SELECT regr_count('Infinity', 2.0);", "1")
        self._assert_pg_last("SELECT covar_pop('inf', 1);", "NaN")
        self._assert_pg_last(
            "CREATE TABLE rc (y FLOAT, x FLOAT);"
            "INSERT INTO rc VALUES (1, 2), (NULL, 3), (4, NULL), ('inf'::float8, 5), (6, 'nan'::float8);"
            "SELECT regr_count(y, x) FROM rc;",
            "3",
        )
        self._assert_pg_err(
            "CREATE TABLE rc_bad (y TEXT, x TEXT);"
            "INSERT INTO rc_bad VALUES ('1', '2'), ('bad', '3');"
            "SELECT regr_count(y, x) FROM rc_bad;",
            "22P02",
        )

    # Item 3: %agg-pg-stats validates non-NULL inputs after seeing a special float
    def test_stats_validates_after_special_float(self) -> None:
        self._assert_pg_err(
            "CREATE TABLE st_bad (x TEXT);"
            "INSERT INTO st_bad VALUES ('NaN'), ('notanum');"
            "SELECT var_pop(x) FROM st_bad;",
            "22P02",
        )
        self._assert_pg_err(
            "CREATE TABLE st_bad2 (x TEXT);"
            "INSERT INTO st_bad2 VALUES ('Infinity'), ('abc');"
            "SELECT stddev_samp(x) FROM st_bad2;",
            "22P02",
        )
        self._assert_pg_last(
            "CREATE TABLE st_ok (x FLOAT);"
            "INSERT INTO st_ok VALUES ('nan'::float8), (1.0), ('infinity'::float8);"
            "SELECT var_pop(x) FROM st_ok;",
            "NaN",
        )

    # Item 4: cbrt always returns double precision (never collapses via pg-maybe-int)
    def test_cbrt_always_double(self) -> None:
        self._assert_pg_last("SELECT cbrt(27) / 2;", "1.5")
        self._assert_pg_last("SELECT cbrt(64) / 8;", "0.5")
        self._assert_pg_last("SELECT cbrt(0.0), cbrt('-0.0'::float8), cbrt(-8);", "0.0\t-0.0\t-2.0")

    # Item 5: to_hex matches live PG 17.12 (int4 literal default -> 32-bit hex)
    def test_to_hex_pg17_parity(self) -> None:
        self._assert_pg_last(
            "SELECT to_hex(-1), to_hex(-1234), to_hex(-2147483648), to_hex(-2147483649);",
            "ffffffff\tfffffb2e\t80000000\tffffffff7fffffff",
        )

    # Item 6: float8 non-finite -> int8 still raises 22003 (verified existing contract)
    def test_special_float8_cast_to_int8_still_22003(self) -> None:
        self._assert_pg_err("SELECT CAST('Infinity'::float8 AS int8);", "22003", "bigint out of range")
        self._assert_pg_err("SELECT CAST('-Infinity'::float8 AS int8);", "22003", "bigint out of range")
        self._assert_pg_err("SELECT CAST('NaN'::float8 AS int8);", "22003", "bigint out of range")

    # Item 7: finite / +/-Infinity preserves IEEE signed zero
    def test_div_by_infinity_signed_zero(self) -> None:
        self._assert_pg_last(
            "SELECT 1.0::float8 / 'Infinity'::float8, "
            "1.0::float8 / '-Infinity'::float8, "
            "(-1.0::float8) / 'Infinity'::float8, "
            "(-1.0::float8) / '-Infinity'::float8;",
            "0.0\t-0.0\t-0.0\t0.0",
        )
        self._assert_pg_last(
            "SELECT 0.0::float8 / '-Infinity'::float8, "
            "'-0.0'::float8 / 'Infinity'::float8, "
            "'-0.0'::float8 / '-Infinity'::float8;",
            "-0.0\t-0.0\t0.0",
        )

    # Item 8: % with Infinity matches live PG 17.12
    def test_mod_with_infinity(self) -> None:
        self._assert_pg_last(
            "SELECT 5.0 % 'Infinity'::float8, "
            "(-5.0) % 'Infinity'::float8, "
            "5.0 % '-Infinity'::float8, "
            "5 % 'Infinity'::float8, "
            "'Infinity'::float8 % 5.0, "
            "'Infinity'::float8 % 'Infinity'::float8;",
            "5.0\t-5.0\t5.0\t5.0\tNaN\tNaN",
        )
        self._assert_pg_err("SELECT 'Infinity'::float8 % 0.0;", "22012")

    # Item 9: bytea hex errors match live PG 17.12 (22023, not 22P02)
    def test_bytea_hex_errors_match_pg17(self) -> None:
        self._assert_pg_err("SELECT E'\\\\xDeAdBeE'::bytea;", "22023")
        self._assert_pg_err("SELECT E'\\\\xDeAdBeEx'::bytea;", "22023")
        self._assert_pg_err("SELECT E'De\\\\678dBeEf'::bytea;", "22P02")

    # Item 10: oversized numeric string/blob cast to int2/int4 reports target type name
    def test_oversized_string_cast_reports_target_type(self) -> None:
        self._assert_pg_err(
            "SELECT CAST('99999999999999999999999' AS int2);",
            "22003",
            "out of range for type smallint",
        )
        self._assert_pg_err(
            "SELECT CAST('99999999999999999999999' AS int4);",
            "22003",
            "out of range for type integer",
        )
        self._assert_pg_err(
            "SELECT CAST('99999999999999999999999' AS int8);",
            "22003",
            "out of range for type bigint",
        )


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable",
)
class TestPgwireIntParamRange(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        cls.tmpdir = tempfile.mkdtemp(prefix="asql_s55_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls.db_path = os.path.join(cls.tmpdir, "s55.db")
        cls.proc, cls.port = _start_server(str(REPO_ROOT), cls.db_path, dialect="pg")

    @classmethod
    def tearDownClass(cls) -> None:
        _stop_server(cls.proc)
        shutil.rmtree(cls.tmpdir, ignore_errors=True)

    # Item 11: declared int2/int4/int8 text params enforce type range -> 22003
    def test_declared_int_text_param_bounds(self) -> None:
        c = _PgConn("127.0.0.1", self.port)
        try:
            ok_cases = [
                (OID_INT2, b"-32768"),
                (OID_INT2, b"32767"),
                (OID_INT4, b"-2147483648"),
                (OID_INT4, b"2147483647"),
                (OID_INT8, b"-9223372036854775808"),
                (OID_INT8, b"9223372036854775807"),
            ]
            for oid, raw in ok_cases:
                with self.subTest(ok_oid=oid, raw=raw):
                    msgs = c.extended_query("SELECT $1", [oid], [0], [raw], [0])
                    _, rows, err = _parse_messages(msgs)
                    self.assertIsNone(err)
                    self.assertEqual(rows, [[raw]])

            err_cases = [
                (OID_INT2, b"40000", "22003", "smallint"),
                (OID_INT2, b"-32769", "22003", "smallint"),
                (OID_INT4, b"9999999999", "22003", "integer"),
                (OID_INT4, b"-2147483649", "22003", "integer"),
                (OID_INT8, b"9223372036854775808", "22003", "bigint"),
                (OID_INT8, b"-9223372036854775809", "22003", "bigint"),
            ]
            for oid, raw, code, ty_name in err_cases:
                with self.subTest(err_oid=oid, raw=raw):
                    msgs = c.extended_query("SELECT $1", [oid], [0], [raw], [0])
                    _, _, err = _parse_messages(msgs)
                    self.assertIsNotNone(err, f"expected {code} for oid={oid} val={raw!r}")
                    fields = {
                        chr(part[0]): part[1:].decode("utf-8", errors="replace")
                        for part in err.split(b"\x00")
                        if part
                    }
                    self.assertEqual(fields.get("C"), code, fields)
                    self.assertIn(ty_name, fields.get("M", ""), fields)
        finally:
            c.close()


if __name__ == "__main__":
    unittest.main()
