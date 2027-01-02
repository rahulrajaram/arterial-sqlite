#!/usr/bin/env python3
"""Tests for Wave 37 S164: PGWire standard_conforming_strings GUC binding."""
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
class TestPgW37S164PgwireScs(unittest.TestCase):
    def test_pg_split_sql_honors_scs_off(self) -> None:
        lisp = r"""
(progn
  ;; Default (SCS = on): backslash is literal, so \' closes the string
  (let ((asql.sql::*pg-standard-conforming-strings* t))
    (let ((parts (asql.pgwire::pg-split-sql "SELECT 'a\\'b;c'")))
      (assert (= (length parts) 2) () "expected split with SCS=on, got ~S" parts)))
  ;; SCS = off: \' is escaped quote, so ; stays inside the string
  (let ((asql.sql::*pg-standard-conforming-strings* nil))
    (let ((parts (asql.pgwire::pg-split-sql "SELECT 'a\\'b;c'")))
      (assert (= (length parts) 1) () "expected 1 stmt with SCS=off, got ~S" parts))
    (let ((parts (asql.pgwire::pg-split-sql "SELECT 'a\\'b;c'; SELECT 1")))
      (assert (= (length parts) 2) () "expected 2 stmts with SCS=off, got ~S" parts))
    ;; Escaped backslash followed by closing quote ends the string
    (let ((parts (asql.pgwire::pg-split-sql "SELECT 'a\\\\'; SELECT 2")))
      (assert (= (length parts) 2) () "expected 2 stmts after escaped backslash, got ~S" parts)))
  "OK")
"""
        res = _run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')

    def test_session_scs_set_reset_and_strings_787_796(self) -> None:
        lisp = r"""
(let* ((db (asql.exec:open-db ":memory:"))
       (sess (asql.pgwire::make-pg-session db)))
  (flet ((exec-q (q)
           (asql.pgwire::pg-exec-sql-for-session sess q nil)))
    ;; Default matches PG 17.12 (on)
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) t))
    (assert (string= (asql.exec::setting-get db "standard_conforming_strings") "on"))

    ;; strings.sql:783 with SCS = on
    (let* ((r (exec-q "select 'a\\bcd' as f1, 'a\\b''cd' as f2, 'a\\b''''cd' as f3, 'abcd\\' as f4, 'ab\\''cd' as f5, '\\\\' as f6"))
           (row (first (asql.exec:result-rows r))))
      (assert (equal row '("a\\bcd" "a\\b'cd" "a\\b''cd" "abcd\\" "ab\\'cd" "\\\\"))
              () "SCS=on row mismatch: ~S" row))

    ;; SET standard_conforming_strings = off
    (exec-q "set standard_conforming_strings = off")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) nil))
    (assert (string= (asql.exec::setting-get db "standard_conforming_strings") "off"))

    ;; strings.sql:787/796 with SCS = off
    (let* ((r (exec-q "select 'a\\\\bcd' as f1, 'a\\\\b\\'cd' as f2, 'a\\\\b\\'''cd' as f3, 'abcd\\\\' as f4, 'ab\\\\\\'cd' as f5, '\\\\\\\\' as f6"))
           (row (first (asql.exec:result-rows r))))
      (assert (equal row '("a\\bcd" "a\\b'cd" "a\\b''cd" "abcd\\" "ab\\'cd" "\\\\"))
              () "SCS=off row mismatch: ~S" row))

    ;; pg-handle-query splits properly with SCS = off when string contains \' and ;
    (let* ((sql "SELECT 'a\\'b;c' AS v")
           (payload (make-array (1+ (length sql)) :element-type '(unsigned-byte 8) :initial-element 0)))
      (dotimes (i (length sql))
        (setf (aref payload i) (char-code (char sql i))))
      (asql.pgwire::pg-handle-query sess payload))

    ;; Invalid value raises 22023
    (let ((caught nil))
      (handler-case (exec-q "set standard_conforming_strings = maybe")
        (asql.util:asql-error (e)
          (setq caught (asql.util:asql-error-code e))))
      (assert (string= caught "22023") () "expected 22023, got ~S" caught))

    ;; RESET restores default (on)
    (exec-q "reset standard_conforming_strings")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) t))
    (assert (string= (asql.exec::setting-get db "standard_conforming_strings") "on"))

    ;; RESET ALL restores default (on)
    (exec-q "set standard_conforming_strings = false")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) nil))
    (exec-q "reset all")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) t))
    (assert (string= (asql.exec::setting-get db "standard_conforming_strings") "on")))
  "OK")
"""
        res = _run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')

    def test_session_scs_tx_local_savepoint_rollback(self) -> None:
        lisp = r"""
(let* ((db (asql.exec:open-db ":memory:"))
       (sess (asql.pgwire::make-pg-session db)))
  (flet ((exec-q (q)
           (asql.pgwire::pg-exec-sql-for-session sess q nil)))
    ;; SET LOCAL reverts on COMMIT
    (exec-q "BEGIN")
    (exec-q "SET LOCAL standard_conforming_strings = off")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) nil))
    (assert (string= (asql.exec::setting-get db "standard_conforming_strings") "off"))
    (exec-q "COMMIT")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) t))
    (assert (string= (asql.exec::setting-get db "standard_conforming_strings") "on"))

    ;; SET inside TX reverts on ROLLBACK
    (exec-q "BEGIN")
    (exec-q "SET standard_conforming_strings = off")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) nil))
    (exec-q "ROLLBACK")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) t))
    (assert (string= (asql.exec::setting-get db "standard_conforming_strings") "on"))

    ;; SAVEPOINT / ROLLBACK TO restores SCS state
    (exec-q "BEGIN")
    (exec-q "SAVEPOINT s1")
    (exec-q "SET standard_conforming_strings = off")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) nil))
    (exec-q "ROLLBACK TO SAVEPOINT s1")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) t))
    (assert (string= (asql.exec::setting-get db "standard_conforming_strings") "on"))
    (exec-q "SET LOCAL standard_conforming_strings = off")
    (exec-q "RELEASE SAVEPOINT s1")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) nil))
    (exec-q "COMMIT")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) t))

    ;; Failed TX COMMIT rolls back SET
    (exec-q "BEGIN")
    (exec-q "SET standard_conforming_strings = off")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) nil))
    (setf (asql.pgwire::pg-session-failed-tx sess) t)
    (exec-q "COMMIT")
    (assert (eq (asql.pgwire::pg-session-effective-scs sess) t)))
  "OK")
"""
        res = _run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')

    def test_sqlite_dialect_split_unchanged(self) -> None:
        lisp = r"""
(let ((asql.sql::*pg-standard-conforming-strings* nil))
  ;; SQLite ignores *pg-standard-conforming-strings*
  (let ((parts (asql.pgwire::pg-split-sql "SELECT 'a\\'b;c'")))
    (assert (= (length parts) 2) () "expected SQLite split unchanged, got ~S" parts))
  "OK")
"""
        res = _run_lisp(lisp, dialect="sqlite")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')


if __name__ == "__main__":
    unittest.main()
