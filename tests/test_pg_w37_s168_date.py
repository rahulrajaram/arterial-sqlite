#!/usr/bin/env python3
"""Wave 37 (S168): Audit & fixes in src/exec/builtins-date.lisp.

Scope note: src/exec/builtins-date.lisp contains only the SQLite date/time
builtins (fn-date, fn-datetime, fn-time, fn-strftime, fn-julianday,
fn-unixepoch, fn-timediff) and shared calendar helpers (dt-days-from-civil,
dt-civil-from-days, dt-days-in-month, dt-now).  PG scalar dispatch for
to_char/to_date/to_timestamp/age/make_interval/justify_*/date_bin/date_trunc
lives outside this file in src/exec/operators.lisp (not owned by S168).

Fixes verified against SQLite 3.53.1:
  1. dt-parse-zone rejects out-of-range offsets (hh > 14 or mm > 59), returning
     NULL instead of shifting dates by arbitrary offsets.
  2. dt-format-spec %f rounds fractional milliseconds half-up (capped at 999)
     instead of truncating after double-float subtraction (fixing
     '2020-01-01 12:34:56.789' -> '56.788').
"""
from __future__ import annotations

import os
import pathlib
import shutil
import sqlite3
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL") or "arterial"


def _run_arterial_sql(queries: list[str]) -> list[str]:
    load_path = str(REPO_ROOT / "load.lisp")
    quoted = " ".join('"' + q.replace("\\", "\\\\").replace('"', '\\"') + '"' for q in queries)
    lisp = f"""
(load "{load_path}")
(let ((db (asql.exec:open-db ":memory:")))
  (dolist (q (list {quoted}))
    (let* ((res (asql.exec:execute-sql db q))
           (val (caar (asql.exec::exec-result-rows res))))
      (format t "~A~%" (if (eq val :sql-null) "NULL" val)))))
"""
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(lisp)
        tmp_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, tmp_path],
            capture_output=True,
            text=True,
            timeout=30,
            check=True,
        )
        return [line for line in proc.stdout.splitlines() if line != ""]
    finally:
        try:
            os.unlink(tmp_path)
        except OSError:
            pass


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN)),
    "arterial binary unavailable",
)
class TestPgW37S168Date(unittest.TestCase):
    def test_strftime_f_and_parse_zone_parity_with_sqlite(self) -> None:
        queries = [
            "SELECT strftime('%f', '2020-01-01 12:34:56.789')",
            "SELECT strftime('%f', '2020-01-01 12:34:56.0001')",
            "SELECT strftime('%f', '2020-01-01 12:34:56.0005')",
            "SELECT strftime('%f', '2020-01-01 12:34:56.5004')",
            "SELECT strftime('%f', '2020-01-01 12:34:56.5005')",
            "SELECT strftime('%f', '2020-01-01 12:34:56.9994')",
            "SELECT strftime('%f', '2020-01-01 12:34:56.9995')",
            "SELECT strftime('%f', '2020-01-01 12:34:56.9999')",
            "SELECT datetime('2020-01-01 00:00:00+14:00')",
            "SELECT datetime('2020-01-01 00:00:00+14:59')",
            "SELECT datetime('2020-01-01 00:00:00-14:00')",
            "SELECT datetime('2020-01-01 00:00:00-14:01')",
            "SELECT datetime('2020-01-01 00:00:00+15:00')",
            "SELECT datetime('2020-01-01 00:00:00+25:00')",
            "SELECT datetime('2020-01-01 00:00:00+00:59')",
            "SELECT datetime('2020-01-01 00:00:00+00:60')",
            "SELECT datetime('2020-01-01 00:00:00+02:30')",
            "SELECT datetime('2020-01-01 00:00:00-02:30')",
            "SELECT date('2024-02-29', '+1 year')",
            "SELECT date('2026-01-31', '+1 month')",
            "SELECT unixepoch('2020-01-01', ' subsec ')",
        ]
        conn = sqlite3.connect(":memory:")
        try:
            expected = [
                "NULL" if v is None else str(v)
                for q in queries
                for (v,) in [conn.execute(q).fetchone()]
            ]
        finally:
            conn.close()

        actual = _run_arterial_sql(queries)
        self.assertEqual(actual, expected)


if __name__ == "__main__":
    unittest.main()
