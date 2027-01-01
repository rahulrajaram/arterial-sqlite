#!/usr/bin/env python3
"""Tests for Slice S54: PG float8 overflow/underflow 22003, float->int banker's rounding, float4->int8 parity."""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""


def run_sql(
    sql: str,
    dialect: str | None = "pg",
    timeout: int = 30,
) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    if dialect is None:
        env.pop("ASQL_DIALECT", None)
    else:
        env["ASQL_DIALECT"] = dialect
    return subprocess.run(
        [str(BIN_PATH), "--memory", "-c", sql],
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )


def run_lisp(code: str, timeout: int = 30) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    snippet = f'(load "{REPO_ROOT / "load.lisp"}")\n{code}\n'
    return subprocess.run(
        [DEFAULT_ARTERIAL, "/dev/stdin"],
        input=snippet,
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
class TestPgFloat8Int8(unittest.TestCase):
    def _assert_pg_err(self, sql: str, code: str, msg_substr: str | None = None) -> None:
        res = run_sql(sql, dialect="pg")
        self.assertNotEqual(res.returncode, 0, f"expected error {code} for {sql}, got stdout={res.stdout!r}")
        self.assertIn(code, res.stderr, f"expected SQLSTATE {code} in {res.stderr!r} for {sql}")
        if msg_substr is not None:
            self.assertIn(msg_substr, res.stderr, f"expected {msg_substr!r} in {res.stderr!r}")

    def _assert_pg_last(self, sql: str, expected: str) -> None:
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, f"sql={sql}\nstderr={res.stderr}")
        self.assertEqual(res.stdout.strip().splitlines()[-1], expected, f"sql={sql}")

    # 1. float8 overflow/underflow -> SQLSTATE 22003
    def test_float8_overflow_underflow_select_22003(self) -> None:
        for lit in ("10e400", "-10e400", "10e-400", "-10e-400", "1e309", "1e-325", "2.4e-324"):
            with self.subTest(lit=lit):
                self._assert_pg_err(
                    f"SELECT '{lit}'::float8;",
                    "22003",
                    "out of range for type double precision",
                )

    def test_float8_overflow_underflow_insert_22003(self) -> None:
        for lit in ("10e400", "-10e400", "10e-400", "-10e-400"):
            with self.subTest(lit=lit):
                self._assert_pg_err(
                    f"CREATE TEMP TABLE f8t(f1 float8); INSERT INTO f8t(f1) VALUES ('{lit}');",
                    "22003",
                    "out of range for type double precision",
                )

    def test_float8_arithmetic_overflow_22003(self) -> None:
        self._assert_pg_err(
            "SELECT '1.2345678901234e+200'::float8 * '1e200'::float8;",
            "22003",
            "value out of range: overflow",
        )

    # 2. Valid zero, subnormal, normal boundary, and special floats
    def test_float8_valid_zeros_subnormals_specials(self) -> None:
        for lit in ("0", "0.0", "0e-400", "0.0e400", "0.000e-400"):
            with self.subTest(lit=lit):
                res = run_sql(f"SELECT '{lit}'::float8;", dialect="pg")
                self.assertEqual(res.returncode, 0, f"lit={lit} stderr={res.stderr}")
                self.assertEqual(float(res.stdout.strip().splitlines()[-1]), 0.0)

        for lit in ("-0.0", "-0.0e400"):
            with self.subTest(lit=lit):
                res = run_sql(f"SELECT '{lit}'::float8;", dialect="pg")
                self.assertEqual(res.returncode, 0, f"lit={lit} stderr={res.stderr}")
                self.assertEqual(float(res.stdout.strip().splitlines()[-1]), 0.0)

        for lit in ("5e-324", "2.5e-324", "2.2250738585072014E-308", "1.7976931348623157e308"):
            with self.subTest(lit=lit):
                res = run_sql(f"SELECT '{lit}'::float8;", dialect="pg")
                self.assertEqual(res.returncode, 0, f"lit={lit} stderr={res.stderr}")
                self.assertGreater(float(res.stdout.strip().splitlines()[-1]), 0.0)

        self._assert_pg_last("SELECT 'NaN'::float8;", "NaN")
        self._assert_pg_last("SELECT '  nan  '::float8;", "NaN")
        self._assert_pg_last("SELECT 'infinity'::float8;", "Infinity")
        self._assert_pg_last("SELECT '  -INFINiTY  '::float8;", "-Infinity")

    # 3. Invalid syntax -> SQLSTATE 22P02
    def test_float8_invalid_syntax_22p02(self) -> None:
        for lit in ("", "     ", "xyz", "1.2.3", "5 . 0", "1e", "N A N", " INFINITY x"):
            with self.subTest(lit=lit):
                self._assert_pg_err(
                    f"SELECT '{lit}'::float8;",
                    "22P02",
                    "invalid input syntax for type double precision",
                )

    # 4. int8 round-to-nearest-even (banker's rounding) for float8 ties
    def test_float8_to_int8_bankers_rounding(self) -> None:
        sql = (
            "SELECT x, x::int8 AS int8_value "
            "FROM (VALUES (-2.5::float8), (-1.5::float8), (-0.5::float8), "
            "(0.0::float8), (0.5::float8), (1.5::float8), (2.5::float8)) t(x);"
        )
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        rows = [line.split("\t") for line in res.stdout.strip().splitlines()[-7:]]
        got = [r[1] for r in rows]
        self.assertEqual(got, ["-2", "-2", "0", "0", "0", "2", "2"])

    # 5. float4 precision rounding and overflow/underflow
    def test_float4_precision_rounding_to_int8(self) -> None:
        self._assert_pg_last("SELECT CAST('36854775807.0'::float4 AS int8);", "36854775808")

    def test_float4_overflow_underflow_22003(self) -> None:
        self._assert_pg_err("SELECT '1e50'::float4;", "22003", "out of range for type real")
        self._assert_pg_err("SELECT '1e-50'::float4;", "22003", "out of range for type real")
        self._assert_pg_err("SELECT '10e400'::float4;", "22003", "out of range for type real")

    # 6. int2 / int4 / int8 range overflow and special floats -> SQLSTATE 22003
    def test_float_to_int_range_checks_22003(self) -> None:
        self._assert_pg_last("SELECT '32767.4'::float8::int2;", "32767")
        self._assert_pg_err("SELECT '32767.6'::float8::int2;", "22003", "smallint out of range")
        self._assert_pg_last("SELECT '-32768.4'::float8::int2;", "-32768")
        self._assert_pg_last("SELECT '-32768.5'::float8::int2;", "-32768")
        self._assert_pg_err("SELECT '-32768.6'::float8::int2;", "22003", "smallint out of range")

        self._assert_pg_last("SELECT '2147483647.4'::float8::int4;", "2147483647")
        self._assert_pg_err("SELECT '2147483647.6'::float8::int4;", "22003", "integer out of range")
        self._assert_pg_last("SELECT '-2147483648.4'::float8::int4;", "-2147483648")
        self._assert_pg_last("SELECT '-2147483648.5'::float8::int4;", "-2147483648")
        self._assert_pg_err("SELECT '-2147483648.6'::float8::int4;", "22003", "integer out of range")

        self._assert_pg_last("SELECT '9223372036854773760'::float8::int8;", "9223372036854773760")
        self._assert_pg_last("SELECT '-9223372036854775808.5'::float8::int8;", "-9223372036854775808")
        self._assert_pg_err("SELECT '9223372036854775808.0'::float8::int8;", "22003", "bigint out of range")
        self._assert_pg_err("SELECT '9223372036854775807'::float8::int8;", "22003", "bigint out of range")
        self._assert_pg_err("SELECT '-9223372036854780000'::float8::int8;", "22003", "bigint out of range")
        self._assert_pg_err("SELECT 'NaN'::float8::int8;", "22003", "bigint out of range")
        self._assert_pg_err("SELECT 'Infinity'::float8::int8;", "22003", "bigint out of range")
        self._assert_pg_err("SELECT '-Infinity'::float8::int8;", "22003", "bigint out of range")

    # 7. pgwire extended-query float4/float8 bind parsing
    def test_pgwire_text_param_float_errors(self) -> None:
        code = """
(in-package #:asql.pgwire)
(flet ((check-err (s oid expect-code)
         (handler-case
             (progn (pg-text-param->value s oid)
                    (format t "FAIL_NO_ERR ~S ~D~%" s oid))
           (asql-error (e)
             (if (string= (asql-error-code e) expect-code)
                 (format t "OK_ERR ~S ~D ~A~%" s oid expect-code)
                 (format t "FAIL_CODE ~S ~D got=~A expect=~A~%" s oid (asql-error-code e) expect-code))))))
  (check-err "10e400" +oid-float8+ "22003")
  (check-err "-10e400" +oid-float8+ "22003")
  (check-err "10e-400" +oid-float8+ "22003")
  (check-err "xyz" +oid-float8+ "22P02")
  (check-err "1e50" +oid-float4+ "22003")
  (check-err "1e-50" +oid-float4+ "22003")
  (let ((f4 (pg-text-param->value "36854775807.0" +oid-float4+)))
    (format t "F4=~D~%" (round f4)))
  (let ((z (pg-text-param->value "0e-400" +oid-float8+)))
    (format t "Z=~S~%" (= z 0.0d0)))
  (let ((nz (pg-text-param->value "-0" +oid-float8+)))
    (format t "NZ_SIGN=~D~%" (logand (ash (asql.util:double-to-u64-bits nz) -63) 1)))
  (format t "NAN=~A~%" (pg-text-param->value "  nan  " +oid-float8+)))
"""
        res = run_lisp(code)
        self.assertEqual(res.returncode, 0, res.stderr)
        lines = [ln for ln in res.stdout.splitlines() if ln.strip()]
        for ln in lines:
            self.assertNotIn("FAIL", ln, res.stdout)
        self.assertIn("OK_ERR \"10e400\" 701 22003", lines)
        self.assertIn("OK_ERR \"10e-400\" 701 22003", lines)
        self.assertIn("OK_ERR \"xyz\" 701 22P02", lines)
        self.assertIn("OK_ERR \"1e50\" 700 22003", lines)
        self.assertIn("OK_ERR \"1e-50\" 700 22003", lines)
        self.assertIn("F4=36854775808", lines)
        self.assertIn("Z=T", lines)
        self.assertIn("NZ_SIGN=1", lines)
        self.assertIn("NAN=NaN", lines)

    def test_float8_arithmetic_underflow_22003(self) -> None:
        self._assert_pg_err("SELECT '1e-300'::float8 * '1e-300'::float8;", "22003", "underflow")
        self._assert_pg_err("SELECT '1e-300'::float8 / '1e300'::float8;", "22003", "underflow")

    # 8. SQLite dialect preservation
    def test_sqlite_dialect_preserved(self) -> None:
        res = run_sql("SELECT CAST('10e400' AS REAL), CAST('xyz' AS REAL), CAST(2.5 AS INTEGER), CAST(-2.5 AS INTEGER);", dialect="sqlite")
        self.assertEqual(res.returncode, 0, res.stderr)
        last = res.stdout.strip().splitlines()[-1]
        self.assertEqual(last, "0.0\t0.0\t2\t-2")


if __name__ == "__main__":
    unittest.main()
