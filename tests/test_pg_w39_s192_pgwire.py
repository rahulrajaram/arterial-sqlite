#!/usr/bin/env python3
"""Tests for Wave 39 S192: PGWire numeric float TimeZone offset parsing."""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = (
    os.environ.get("ARTERIAL_BIN")
    or shutil.which("arterial")
    or "/fast/tmp/arterial-c56/arterial"
)


def _run_lisp(code: str, dialect: str = "pg") -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env.pop("ASQL_MODE", None)
    env["ASQL_DIALECT"] = dialect
    program = (
        f'(load "{REPO_ROOT / "load.lisp"}") '
        '(let ((asql.util:*sql-dialect* '
        '(or (asql.util:parse-dialect-name (asql.util:get-env "ASQL_DIALECT")) :sqlite))) '
        f"{code})"
    )
    return subprocess.run(
        [DEFAULT_ARTERIAL, "eval", "-p", program],
        env=env,
        text=True,
        capture_output=True,
        timeout=30,
    )


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable",
)
class TestPgW39S192PgwireTzFloat(unittest.TestCase):
    def test_parse_numeric_tz_hours_float_exponents(self) -> None:
        lisp = r"""
(progn
  (dolist (case '(("10.5"    37800 "<+10:30>-10:30")
                  ("10.5d0"  37800 "<+10:30>-10:30")
                  ("10.5D0"  37800 "<+10:30>-10:30")
                  ("-5.5d0" -19800 "<-05:30>+05:30")
                  ("0.0d0"       0 "<+00>-00")
                  ("+5.75d0" 20700 "<+05:45>-05:45")
                  ("1.05d1"  37800 "<+10:30>-10:30")
                  ("105d-1"  37800 "<+10:30>-10:30")
                  ("1e1"     36000 "<+10>-10")
                  ("-8"     -28800 "<-08>+08")))
    (destructuring-bind (input exp-sec exp-name) case
      (multiple-value-bind (sec name) (asql.pgwire::pg-parse-numeric-tz-hours input)
        (assert (eql sec exp-sec) ()
                "input ~S: expected sec ~S, got ~S" input exp-sec sec)
        (assert (equal name exp-name) ()
                "input ~S: expected name ~S, got ~S" input exp-name name))))
  (dolist (bad '("" "+" "-" "." "10.5d" "10.5d+" "10.5d0d0" "10.5.0" "16.0d0"
                 "1d400" "d0" "EST" "America/New_York"))
    (multiple-value-bind (sec name) (asql.pgwire::pg-parse-numeric-tz-hours bad)
      (assert (and (null sec) (null name)) ()
              "bad input ~S: expected (NIL NIL), got (~S ~S)" bad sec name)))
  "OK")
"""
        res = _run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')

    def test_set_local_time_zone_float_in_tx(self) -> None:
        lisp = r"""
(let* ((db (asql.exec:open-db ":memory:"))
       (sess (asql.pgwire::make-pg-session db)))
  (flet ((exec-q (q)
           (asql.pgwire::pg-exec-sql-for-session sess q nil)))
    (exec-q "BEGIN")
    (exec-q "SET LOCAL TIME ZONE 10.5")
    (assert (string= (asql.pgwire::pg-session-effective-tz sess) "<+10:30>-10:30"))
    (assert (string= (asql.exec::setting-get db "timezone") "<+10:30>-10:30"))
    (let ((r (exec-q "select to_json(timestamptz '2014-05-28 12:22:35.614298-04')")))
      (assert (= (length (asql.exec:result-rows r)) 1)))
    (exec-q "SET LOCAL TIME ZONE -5.5")
    (assert (string= (asql.pgwire::pg-session-effective-tz sess) "<-05:30>+05:30"))
    (exec-q "SET LOCAL TIME ZONE 0.0")
    (assert (string= (asql.pgwire::pg-session-effective-tz sess) "<+00>-00"))
    (exec-q "SET LOCAL TIME ZONE -8")
    (assert (string= (asql.pgwire::pg-session-effective-tz sess) "<-08>+08"))
    (let ((r (exec-q "select to_json(timestamptz '2014-05-28 12:22:35.614298-04')")))
      (assert (= (length (asql.exec:result-rows r)) 1)))
    (exec-q "COMMIT")
    (assert (string= (asql.pgwire::pg-session-effective-tz sess) "UTC")))
  "OK")
"""
        res = _run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')

    def test_sqlite_dialect_parity(self) -> None:
        lisp = r"""
(let* ((db (asql.exec:open-db ":memory:"))
       (r (asql.exec:execute-sql db "SELECT 1 + 2 AS v" nil)))
  (assert (equal (first (asql.exec:result-rows r)) '(3)))
  "OK")
"""
        res = _run_lisp(lisp, dialect="sqlite")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')


if __name__ == "__main__":
    unittest.main()
