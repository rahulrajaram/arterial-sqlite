#!/usr/bin/env python3
"""Unit tests for Slice S7: PG DDL and strict column typing behind ASQL_DIALECT=pg."""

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
    dialect: str | None = None,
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


def run_lisp(
    form: str,
    dialect: str = "pg",
    timeout: int = 30,
) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env.pop("ASQL_MODE", None)
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_DIALECT"] = dialect
    load_path = str(REPO_ROOT / "load.lisp")
    expr = f'(load "{load_path}") {form}'
    return subprocess.run(
        [DEFAULT_ARTERIAL, "eval", "-p", expr],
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
class TestPgDdlAndStrictTyping(unittest.TestCase):
    def test_pg_rejects_incompatible_integer_insert_22p02(self) -> None:
        for val in ("'abc'", "'not_an_int'", "'12abc'", "'3.14'", "''", "3.5"):
            with self.subTest(val=val):
                sql = f"CREATE TABLE t (x INTEGER); INSERT INTO t VALUES ({val});"
                res = run_sql(sql, dialect="pg")
                self.assertNotEqual(res.returncode, 0, f"expected error for {val}, got stdout={res.stdout!r}")
                self.assertIn("22P02", res.stderr, res.stderr)

    def test_pg_rejects_incompatible_real_numeric_bool_bytea_22p02(self) -> None:
        cases = (
            ("CREATE TABLE t (x REAL); INSERT INTO t VALUES ('abc');", "REAL"),
            ("CREATE TABLE t (x NUMERIC(10, 2)); INSERT INTO t VALUES ('bad');", "NUMERIC"),
            ("CREATE TABLE t (x BOOLEAN); INSERT INTO t VALUES ('maybe');", "BOOLEAN"),
            ("CREATE TABLE t (x BOOL); INSERT INTO t VALUES (2);", "BOOL"),
            ("CREATE TABLE t (x BYTEA); INSERT INTO t VALUES (123);", "BYTEA"),
            ("CREATE TABLE t (x BLOB); INSERT INTO t VALUES (123);", "BLOB"),
        )
        for sql, label in cases:
            with self.subTest(col_type=label):
                res = run_sql(sql, dialect="pg")
                self.assertNotEqual(res.returncode, 0, f"expected error for {label}, got stdout={res.stdout!r}")
                self.assertIn("22P02", res.stderr, res.stderr)

    def test_pg_accepts_valid_inserts_and_pg_column_types(self) -> None:
        sql = (
            "CREATE TABLE pg_types ("
            "c_int2 INT2, c_int4 INT4, c_int8 INT8, c_big BIGINT, c_small SMALLINT, "
            "c_ser SERIAL, c_bser BIGSERIAL, c_sser SMALLSERIAL, "
            "c_bool BOOLEAN, c_b BOOL, "
            "c_num NUMERIC(10, 2), c_dec DECIMAL(8, 3), "
            "c_f4 FLOAT4, c_f8 FLOAT8, "
            "c_vc VARCHAR(32), c_ch CHAR(4), "
            "c_ba BYTEA, c_dt DATE, c_tm TIME, c_ts TIMESTAMP, c_tsz TIMESTAMPTZ, "
            "c_uuid UUID, c_json JSON, c_jsonb JSONB"
            ") STRICT; "
            "INSERT INTO pg_types VALUES ("
            "1, 2, 3, 4, 5, 6, 7, 8, "
            "'true', 'false', "
            "'12.50', 3.25, "
            "1.5, '2.75', "
            "'hello', 'ab', "
            "'rawbytes', '2027-01-01', '12:00:00', '2027-01-01 12:00:00', '2027-01-01T12:00:00Z', "
            "'550e8400-e29b-41d4-a716-446655440000', '{\"a\":1}', '{\"b\":2}'"
            "); "
            "SELECT c_int4, c_bool, c_b, c_num, c_vc, c_uuid FROM pg_types;"
        )
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(
            res.stdout.strip(),
            "2\t1\t0\t12.5\thello\t550e8400-e29b-41d4-a716-446655440000",
        )

    def test_pg_null_allowed_and_numeric_text_parsed(self) -> None:
        sql = (
            "CREATE TABLE t (i INTEGER, r REAL, b BOOLEAN); "
            "INSERT INTO t VALUES (NULL, NULL, NULL), ('42', '3.5', 'yes'); "
            "SELECT i, r, b FROM t;"
        )
        res = run_sql(sql, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "\\N\t\\N\t\\N\n42\t3.5\t1")

    def test_pg_allowed_type_predicate_direct(self) -> None:
        lisp = r'''
(let ((asql.util:*sql-dialect* :postgres))
  (dolist (ty '("INT2" "INT4" "INT8" "BIGINT" "SMALLINT"
                "SERIAL" "BIGSERIAL" "SMALLSERIAL"
                "BOOLEAN" "BOOL" "NUMERIC" "DECIMAL"
                "FLOAT4" "FLOAT8" "DOUBLE PRECISION"
                "VARCHAR" "VARCHAR(50)" "CHARACTER VARYING" "CHARACTER VARYING(20)"
                "CHAR" "CHAR(8)" "CHARACTER" "BYTEA"
                "DATE" "TIME" "TIMESTAMP" "TIMESTAMPTZ"
                "UUID" "JSON" "JSONB"))
    (assert (asql.exec::pg-allowed-type-p ty) () "rejected PG type: ~A" ty))
  (assert (not (asql.exec::pg-allowed-type-p "NOT_A_PG_TYPE")))
  (princ "PG_ALLOWED_TYPES_OK")
  (terpri))
'''
        res = run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, f"stdout={res.stdout}\nstderr={res.stderr}")
        self.assertIn("PG_ALLOWED_TYPES_OK", res.stdout)

    def test_sqlite_dynamic_typing_untouched(self) -> None:
        sql = "CREATE TABLE t (x INTEGER); INSERT INTO t VALUES ('abc'); SELECT x, typeof(x) FROM t;"
        res = run_sql(sql, dialect="sqlite")
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip(), "abc\ttext")

        # Default (unset ASQL_DIALECT) now uses PostgreSQL strict typing (S13 / A1).
        res_default = run_sql(sql, dialect=None)
        self.assertNotEqual(res_default.returncode, 0, f"expected error for default dialect, got stdout={res_default.stdout!r}")
        self.assertIn("22P02", res_default.stderr, res_default.stderr)

    def test_sqlite_strict_still_rejects_pg_only_types(self) -> None:
        res = run_sql("CREATE TABLE t (x UUID) STRICT;", dialect="sqlite")
        self.assertNotEqual(res.returncode, 0, f"expected error, got stdout={res.stdout!r}")
        self.assertIn("unknown datatype", res.stderr.lower(), res.stderr)


if __name__ == "__main__":
    unittest.main()
