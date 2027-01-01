#!/usr/bin/env python3
"""Targeted PG 17.12 regress silent-divergence & error-parity tests (S46).

Covers:
1. strings.sql:42,44-51  E'...' \\uXXXX / \\UXXXXXXXX Unicode escapes & error codes
2. strings.sql:69-78     PG bytea hex ('\\x...') & escape parsing / error codes
3. boolean.sql:94        true::boolean::text / false::boolean::text -> 'true'/'false'
4. int8.sql:134-208      int8 overflow -> SQLSTATE 22003 (no silent float promotion)
5. aggregates.sql:90-112 NaN / Infinity / -Infinity numeric parsing, arith, sum/avg
6. case.sql:62           PG random() in [0.0, 1.0) so random() < 0 is false
Plus SQLite dialect preservation checks for random(), int8 overflow, and BLOB cast.

Note: `FROM generate_series(1,3)` still yields 0 rows until parser.lisp preserves
generate_series arguments (outside S46 file ownership), so aggregate tests run
both directly (`SELECT sum('NaN'::numeric)`) and over VALUES tables.
"""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _run_cli(sql: str, dialect: str = "pg", timeout: int = 30) -> subprocess.CompletedProcess[str]:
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
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestPgRegressSilent1(unittest.TestCase):
    _srv: subprocess.Popen[bytes] | None = None
    _tmp: str = ""
    _client: pg_oracle.PgWireClient | None = None

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.mkdtemp(prefix="asql-s46-silent1-", dir=os.environ.get("TMPDIR", "/tmp"))
        db_path = os.path.join(cls._tmp, "s46.db")
        cls._srv, port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, db_path
        )
        cls._client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._client is not None:
            try:
                cls._client.close()
            except Exception:
                pass
            cls._client = None
        if cls._srv is not None:
            cls._srv.terminate()
            try:
                cls._srv.wait(timeout=10)
            except subprocess.TimeoutExpired:
                cls._srv.kill()
                cls._srv.wait(timeout=5)
            if cls._srv.stdout is not None:
                cls._srv.stdout.close()
            if cls._srv.stderr is not None:
                cls._srv.stderr.close()
            cls._srv = None
        if cls._tmp:
            shutil.rmtree(cls._tmp, ignore_errors=True)
            cls._tmp = ""

    def _q(self, sql: str) -> dict:
        assert self._client is not None
        return self._client.simple_query(sql)

    def _assert_rows(self, sql: str, expected_rows: list[list[str | None]]) -> None:
        res = self._q(sql)
        self.assertIsNone(res["sqlstate"], f"{sql!r} failed: {res}")
        self.assertEqual(res["rows"], expected_rows, f"{sql!r}")

    def _assert_err(self, sql: str, expected_sqlstate: str) -> None:
        res = self._q(sql)
        self.assertEqual(res["sqlstate"], expected_sqlstate, f"{sql!r}: {res}")

    # 1. strings.sql:42, 44-51 — E'...' Unicode escapes
    def test_unicode_escape_strings(self) -> None:
        self._assert_rows("SELECT E'd\\u0061t\\U00000061' AS \"data\"", [["data"]])
        self._assert_rows("SELECT E'\\uD83D\\uDE00'", [["\U0001f600"]])
        self._assert_err("SELECT E'wrong: \\u061'", "22025")
        self._assert_err("SELECT E'wrong: \\U0061'", "22025")
        self._assert_err("SELECT E'wrong: \\udb99'", "42601")
        self._assert_err("SELECT E'wrong: \\udb99xy'", "42601")
        self._assert_err("SELECT E'wrong: \\udb99\\\\'", "42601")
        self._assert_err("SELECT E'wrong: \\udb99\\u0061'", "42601")
        self._assert_err("SELECT E'wrong: \\U0000db99\\U00000061'", "42601")
        self._assert_err("SELECT E'wrong: \\U002FFFFF'", "42601")
        self._assert_err("SELECT E'wrong: \\u0000'", "22021")

    # 2. strings.sql:69-78 — bytea hex and escape parsing
    def test_bytea_hex_and_escape(self) -> None:
        self._assert_rows("SELECT E'\\\\xDeAdBeEf'::bytea", [["\\xdeadbeef"]])
        self._assert_rows("SELECT E'\\\\x De Ad Be Ef '::bytea", [["\\xdeadbeef"]])
        self._assert_rows("SELECT E'\\\\xDe00BeEf'::bytea", [["\\xde00beef"]])
        self._assert_rows("SELECT E'DeAdBeEf'::bytea", [["\\x4465416442654566"]])
        self._assert_rows("SELECT E'De\\\\000dBeEf'::bytea", [["\\x4465006442654566"]])
        self._assert_rows("SELECT E'De\\\\123dBeEf'::bytea", [["\\x4465536442654566"]])
        self._assert_err("SELECT E'\\\\xDeAdBeE'::bytea", "22023")
        self._assert_err("SELECT E'\\\\xDeAdBeEx'::bytea", "22023")
        self._assert_err("SELECT E'De\\\\678dBeEf'::bytea", "22P02")

    # 3. boolean.sql:94 — ::boolean::text
    def test_boolean_cast_to_text(self) -> None:
        self._assert_rows(
            "SELECT true::boolean::text AS true, false::boolean::text AS false",
            [["true", "false"]],
        )
        self._assert_rows("SELECT true::text, false::text, NULL::boolean::text", [["true", "false", None]])
        self._assert_rows("SELECT 1::boolean::text, 0::boolean::text", [["true", "false"]])

    # 4. int8.sql:134-208 — int8 overflow raises 22003
    def test_int8_overflow_raises_22003(self) -> None:
        self._assert_rows("SELECT -('-9223372036854775807'::int8)", [["9223372036854775807"]])
        self._assert_err("SELECT -('-9223372036854775808'::int8)", "22003")
        self._assert_err("SELECT 0::int8 - '-9223372036854775808'::int8", "22003")
        self._assert_err("SELECT '9223372036854775800'::int8 + '9223372036854775800'::int8", "22003")
        self._assert_err("SELECT '-9223372036854775800'::int8 + '-9223372036854775800'::int8", "22003")
        self._assert_err("SELECT '9223372036854775800'::int8 - '-9223372036854775800'::int8", "22003")
        self._assert_err("SELECT '9223372036854775800'::int8 * '9223372036854775800'::int8", "22003")
        self._assert_err("SELECT (-9223372036854775808)::int8 * (-1)::int8", "22003")
        self._assert_err("SELECT (-9223372036854775808)::int8 / (-1)::int8", "22003")
        self._assert_err("SELECT CAST('922337203685477580700.0'::float8 AS int8)", "22003")
        self._assert_err("SELECT CAST('NaN'::float8 AS int8)", "22003")

    # 5. aggregates.sql:90-112 — NaN / Infinity numeric propagation
    def test_nan_and_infinity_numeric_aggregates(self) -> None:
        self._assert_rows(
            "SELECT 'NaN'::numeric, 'Infinity'::numeric, '-infinity'::numeric",
            [["NaN", "Infinity", "-Infinity"]],
        )
        self._assert_rows("SELECT sum('NaN'::numeric), avg('NaN'::numeric)", [["NaN", "NaN"]])
        self._assert_rows(
            "SELECT sum(x::numeric), avg(x::numeric) FROM (SELECT '1' AS x UNION ALL SELECT 'infinity' AS x) v",
            [["Infinity", "Infinity"]],
        )
        self._assert_rows(
            "SELECT sum(x::numeric), avg(x::numeric) FROM (SELECT '-infinity' AS x UNION ALL SELECT 'infinity' AS x) v",
            [["NaN", "NaN"]],
        )
        self._assert_rows(
            "SELECT sum(x::numeric), avg(x::numeric) FROM (SELECT '-infinity' AS x UNION ALL SELECT '-infinity' AS x) v",
            [["-Infinity", "-Infinity"]],
        )
        self._assert_rows(
            "SELECT 'NaN'::numeric + 1, -('Infinity'::numeric), -('-Infinity'::numeric)",
            [["NaN", "-Infinity", "Infinity"]],
        )

    # 6. case.sql:62 — PG random() is in [0.0, 1.0)
    def test_pg_random_range_and_case(self) -> None:
        for _ in range(10):
            self._assert_rows(
                'SELECT \'7\' AS "None", CASE WHEN random() < 0 THEN 1 END AS "NULL on no matches"',
                [["7", None]],
            )
            res = self._q("SELECT random()")
            self.assertIsNone(res["sqlstate"])
            val = float(res["rows"][0][0])
            self.assertGreaterEqual(val, 0.0)
            self.assertLess(val, 1.0)

    # SQLite preservation checks
    def test_sqlite_random_and_int8_and_blob_unchanged(self) -> None:
        res_rand = _run_cli(
            "SELECT typeof(random()), random(), random(), random(), random(), random(), random();",
            dialect="sqlite",
        )
        self.assertEqual(res_rand.returncode, 0, res_rand.stderr)
        parts = res_rand.stdout.strip().splitlines()[-1].split("\t")
        self.assertEqual(parts[0], "integer")
        vals = [int(p) for p in parts[1:]]
        self.assertTrue(any(v < 0 or v >= 2 for v in vals), f"expected int64 random() values: {vals}")

        res_ovf = _run_cli(
            "SELECT typeof(9223372036854775800 + 9223372036854775800), "
            "typeof(-(-9223372036854775808));",
            dialect="sqlite",
        )
        self.assertEqual(res_ovf.returncode, 0, res_ovf.stderr)
        self.assertEqual(res_ovf.stdout.strip().splitlines()[-1], "real\treal")

        res_blob = _run_cli("SELECT hex(CAST('\\xDeAd' AS BLOB));", dialect="sqlite")
        self.assertEqual(res_blob.returncode, 0, res_blob.stderr)
        self.assertEqual(res_blob.stdout.strip().splitlines()[-1], "5C7844654164")


if __name__ == "__main__":
    unittest.main()
