#!/usr/bin/env python3
"""Differential PG 17.12 parity suite for Wave 4 SQL features.

Replays tests/suites/pg/wave4_golden.json against arterial-sql over pgwire
(ASQL_DIALECT=pg) and compares columns, rows/NULLs, SQLSTATE, and tx_status.
Known divergences are asserted with unittest.expectedFailure so they remain
visible without weakening parity checks on the passing steps.
"""
from __future__ import annotations

import json
import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest
from typing import Any

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
GOLDEN_PATH = REPO_ROOT / "tests" / "suites" / "pg" / "wave4_golden.json"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402

KNOWN_DIVERGENCE_STEPS: dict[int, str] = {
    4: "POSITION(sub IN str) syntax rejected with 42601 (expected [['7', '0']])",
    5: "SUBSTRING(s FROM a FOR b) syntax rejected with 42601 (expected [['post', 'gresql']])",
    6: "TRIM([LEADING|TRAILING|BOTH] ch FROM s) rejected with 42601 (expected [['helloxx', 'xxhello', 'hello']])",
    15: "CHAR_LENGTH() missing: 42883 no such function: char_length (expected [['5']])",
    17: "CEIL/CEILING/FLOOR return float strings [['3.0', '-2.0', '2.0', '-3.0']] instead of [['3', '-2', '2', '-3']]",
    18: "ROUND(2.6)/TRUNC(2.9) return float strings [['3.0', '2.57', '2.0']] instead of [['3', '2.57', '2']]",
    19: "TRUNC(x, n) 2-arg form rejected with XX000 wrong number of arguments (expected [['2.56']])",
    20: "POWER/SQRT/MOD return float strings [['1024.0', '9.0', '2.0', '-2.0']] instead of [['1024', '9', '2', '-2']]",
    21: "DIV() missing: 42883 no such function: div (expected [['3', '-3']])",
    28: "= ANY (SELECT ...) rejected with 42601 (expected [['3', 'beta'], ['4', 'gamma']])",
    29: ">= ALL (SELECT ...) rejected with 42601 (expected [['2', 'beta'], ['3', 'beta']])",
    33: "STRING_AGG(col, sep ORDER BY col) aggregate ORDER BY rejected with 42601",
    34: "BOOL_AND() missing: 42883 no such function: bool_and (expected [['1', 't'], ['2', 'f']])",
    35: "BOOL_OR() missing: 42883 no such function: bool_or (expected [['1', 't'], ['2', 't']])",
    38: "CAST('12.50' AS NUMERIC) strips trailing zero: got '12.5' instead of '12.50'",
    42: "CAST(TRUE/FALSE AS TEXT) returns [['1', '0']] instead of [['true', 'false']]",
    51: "FOREIGN KEY violation not enforced on INSERT: got sqlstate=None instead of '23503'",
}


def _diff_step(exp: dict[str, Any], act: dict[str, Any]) -> list[str]:
    diffs: list[str] = []
    for field in ("columns", "rows", "sqlstate", "tx_status"):
        if act.get(field) != exp.get(field):
            diffs.append(f"{field}: expected {exp.get(field)!r}, got {act.get(field)!r}")
    return diffs


def _format_summary_table(
    expected_steps: list[dict[str, Any]],
    actual_steps: list[dict[str, Any]],
) -> str:
    lines: list[str] = []
    passed = 0
    for idx, (exp, act) in enumerate(zip(expected_steps, actual_steps)):
        diffs = _diff_step(exp, act)
        status = "PASS" if not diffs else ("XFAIL" if idx in KNOWN_DIVERGENCE_STEPS else "FAIL")
        if not diffs:
            passed += 1
        sql_preview = exp["sql"] if len(exp["sql"]) <= 68 else exp["sql"][:65] + "..."
        line = f"{idx:02d}  {status:5s}  {sql_preview}"
        if diffs:
            line += f"\n           diff: {'; '.join(diffs)}"
        lines.append(line)
    total = len(expected_steps)
    header = f"PG 17.12 Wave 4 parity: {passed}/{total} exact matches ({len(KNOWN_DIVERGENCE_STEPS)} known xfails)"
    sep = "-" * 78
    return "\n".join(["", sep, header, sep, *lines, sep])


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestPgWave4Diff(unittest.TestCase):
    expected_steps: list[dict[str, Any]] = []
    actual_steps: list[dict[str, Any]] = []
    _srv: subprocess.Popen[bytes] | None = None
    _tmp: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        with GOLDEN_PATH.open("r", encoding="utf-8") as fh:
            golden = json.load(fh)
        cls.expected_steps = golden["steps"]
        sql_list = [step["sql"] for step in cls.expected_steps]
        actual_sha = pg_oracle._compute_input_sha256(sql_list)
        if golden.get("input_sha256") != actual_sha:
            raise AssertionError(
                f"input_sha256 mismatch: recorded={golden.get('input_sha256')} computed={actual_sha}"
            )

        cls._tmp = tempfile.mkdtemp(prefix="asql-wave4-diff-")
        db_path = os.path.join(cls._tmp, "wave4.db")
        cls._srv, port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, db_path
        )
        client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            cls.actual_steps = [client.simple_query(sql) for sql in sql_list]
        finally:
            client.close()

        print(_format_summary_table(cls.expected_steps, cls.actual_steps))

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._srv is not None:
            cls._srv.terminate()
            try:
                cls._srv.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls._srv.kill()
            if cls._srv.stdout is not None:
                cls._srv.stdout.close()
            if cls._srv.stderr is not None:
                cls._srv.stderr.close()
            cls._srv = None
        if cls._tmp:
            shutil.rmtree(cls._tmp, ignore_errors=True)
            cls._tmp = ""

    def _assert_step_matches(self, idx: int) -> None:
        exp = self.expected_steps[idx]
        act = self.actual_steps[idx]
        diffs = _diff_step(exp, act)
        self.assertEqual(
            diffs,
            [],
            f"step {idx} ({exp['sql']!r}) diverged from PG 17.12: {'; '.join(diffs)}",
        )

    def test_all_other_steps_match_pg17(self) -> None:
        self.assertEqual(len(self.actual_steps), len(self.expected_steps))
        unexpected_diffs: list[str] = []
        for idx, (exp, act) in enumerate(zip(self.expected_steps, self.actual_steps)):
            if idx in KNOWN_DIVERGENCE_STEPS:
                continue
            diffs = _diff_step(exp, act)
            if diffs:
                unexpected_diffs.append(
                    f"step {idx} ({exp['sql']!r}): {'; '.join(diffs)}"
                )
        self.assertEqual(unexpected_diffs, [], "\n".join(unexpected_diffs))

    @unittest.expectedFailure
    def test_position_in_syntax(self) -> None:
        # PG: [['7', '0']]; arterial: 42601 expected "(" (near "hello world")
        self._assert_step_matches(4)

    @unittest.expectedFailure
    def test_substring_from_for_syntax(self) -> None:
        # PG: [['post', 'gresql']]; arterial: 42601 expected ")" (near "from")
        self._assert_step_matches(5)

    @unittest.expectedFailure
    def test_trim_leading_trailing_both_from_syntax(self) -> None:
        # PG: [['helloxx', 'xxhello', 'hello']]; arterial: 42601 expected ")" (near "x")
        self._assert_step_matches(6)

    @unittest.expectedFailure
    def test_char_length_function(self) -> None:
        # PG: [['5']]; arterial: 42883 no such function: char_length
        self._assert_step_matches(15)

    @unittest.expectedFailure
    def test_ceil_ceiling_floor_numeric_formatting(self) -> None:
        # PG: [['3', '-2', '2', '-3']]; arterial: [['3.0', '-2.0', '2.0', '-3.0']]
        self._assert_step_matches(17)

    @unittest.expectedFailure
    def test_round_trunc_numeric_formatting(self) -> None:
        # PG: [['3', '2.57', '2']]; arterial: [['3.0', '2.57', '2.0']]
        self._assert_step_matches(18)

    @unittest.expectedFailure
    def test_trunc_two_arg(self) -> None:
        # PG: [['2.56']]; arterial: XX000 wrong number of arguments to function trunc()
        self._assert_step_matches(19)

    @unittest.expectedFailure
    def test_power_sqrt_mod_numeric_formatting(self) -> None:
        # PG: [['1024', '9', '2', '-2']]; arterial: [['1024.0', '9.0', '2.0', '-2.0']]
        self._assert_step_matches(20)

    @unittest.expectedFailure
    def test_div_function(self) -> None:
        # PG: [['3', '-3']]; arterial: 42883 no such function: div
        self._assert_step_matches(21)

    @unittest.expectedFailure
    def test_any_subquery(self) -> None:
        # PG: [['3', 'beta'], ['4', 'gamma']]; arterial: 42601 expected an expression (near "select")
        self._assert_step_matches(28)

    @unittest.expectedFailure
    def test_all_subquery(self) -> None:
        # PG: [['2', 'beta'], ['3', 'beta']]; arterial: 42601 expected an expression (near "all")
        self._assert_step_matches(29)

    @unittest.expectedFailure
    def test_string_agg_order_by(self) -> None:
        # PG: [['1', 'alpha,beta,delta'], ['2', 'beta,gamma']]; arterial: 42601 expected ")" (near "order")
        self._assert_step_matches(33)

    @unittest.expectedFailure
    def test_bool_and_aggregate(self) -> None:
        # PG: [['1', 't'], ['2', 'f']]; arterial: 42883 no such function: bool_and
        self._assert_step_matches(34)

    @unittest.expectedFailure
    def test_bool_or_aggregate(self) -> None:
        # PG: [['1', 't'], ['2', 't']]; arterial: 42883 no such function: bool_or
        self._assert_step_matches(35)

    @unittest.expectedFailure
    def test_cast_numeric_preserves_scale(self) -> None:
        # PG: [['42', '42', '12.50', 't']]; arterial: [['42', '42', '12.5', 't']]
        self._assert_step_matches(38)

    @unittest.expectedFailure
    def test_cast_boolean_to_text(self) -> None:
        # PG: [['true', 'false']]; arterial: [['1', '0']]
        self._assert_step_matches(42)

    @unittest.expectedFailure
    def test_foreign_key_violation_sqlstate(self) -> None:
        # PG: sqlstate='23503'; arterial: sqlstate=None (orphan row inserted)
        self._assert_step_matches(51)


if __name__ == "__main__":
    unittest.main()
