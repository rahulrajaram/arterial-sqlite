#!/usr/bin/env python3
"""Differential PG 17.12 parity suite for Wave 3 SQL features.

Replays tests/suites/pg/wave3_golden.json against arterial-sql over pgwire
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
GOLDEN_PATH = REPO_ROOT / "tests" / "suites" / "pg" / "wave3_golden.json"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402

# Steps that currently diverge from PostgreSQL 17.12:
#   33: SELECT TRUE -> PG [['t']], arterial [['1']]
#   34: SELECT FALSE -> PG [['f']], arterial [['0']]
#   41: SELECT GREATEST(3, 1, 9, 2) AS g, LEAST(3, 1, 9, 2) AS l -> arterial SQLSTATE 42883
#   42: SELECT GREATEST('a', 'c', 'b') AS gs, LEAST('a', 'c', 'b') AS ls -> arterial SQLSTATE 42883
KNOWN_DIVERGENCE_STEPS: dict[int, str] = {
    33: "PG returns [['t']], arterial returns [['1']]",
    34: "PG returns [['f']], arterial returns [['0']]",
    41: "GREATEST/LEAST unimplemented: arterial returns SQLSTATE 42883",
    42: "GREATEST/LEAST unimplemented: arterial returns SQLSTATE 42883",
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
    header = f"PG 17.12 Wave 3 parity: {passed}/{total} exact matches"
    sep = "-" * 78
    return "\n".join(["", sep, header, sep, *lines, sep])


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestPgWave3Diff(unittest.TestCase):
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

        cls._tmp = tempfile.mkdtemp(prefix="asql-wave3-diff-")
        db_path = os.path.join(cls._tmp, "wave3.db")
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
    def test_divergent_select_true(self) -> None:
        self._assert_step_matches(33)

    @unittest.expectedFailure
    def test_divergent_select_false(self) -> None:
        self._assert_step_matches(34)

    @unittest.expectedFailure
    def test_divergent_greatest_least_numeric(self) -> None:
        self._assert_step_matches(41)

    @unittest.expectedFailure
    def test_divergent_greatest_least_text(self) -> None:
        self._assert_step_matches(42)


if __name__ == "__main__":
    unittest.main()
