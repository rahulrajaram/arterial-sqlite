#!/usr/bin/env python3
"""Tests for Wave 36 S157: PG standard_conforming_strings dynamic lexer hook."""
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
class TestPgW36S157LexerScs(unittest.TestCase):
    def test_default_is_true_and_on_behavior(self) -> None:
        lisp = r"""
(progn
  ;; Default matches PostgreSQL 17.12 (standard_conforming_strings = on)
  (assert (eq asql.sql::*pg-standard-conforming-strings* t))
  ;; strings.sql:783,792
  (let* ((sql "select 'a\\bcd' as f1, 'a\\b''cd' as f2, 'a\\b''''cd' as f3, 'abcd\\' as f4, 'ab\\''cd' as f5, '\\\\' as f6")
         (toks (asql.sql:tokenize sql))
         (strs (loop for tok in toks
                     when (eq (asql.sql:token-kind tok) :str)
                       collect (asql.sql:token-val tok))))
    (assert (equal strs
                   '("a\\bcd" "a\\b'cd" "a\\b''cd" "abcd\\" "ab\\'cd" "\\\\"))
            () "got ~S" strs))
  "OK")
"""
        res = _run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')

    def test_pg_scs_off_strings_787_796(self) -> None:
        lisp = r"""
(let ((asql.sql::*pg-standard-conforming-strings* nil))
  ;; strings.sql:787,796
  (let* ((sql "select 'a\\\\bcd' as f1, 'a\\\\b\\'cd' as f2, 'a\\\\b\\'''cd' as f3, 'abcd\\\\' as f4, 'ab\\\\\\'cd' as f5, '\\\\\\\\' as f6")
         (toks (asql.sql:tokenize sql))
         (strs (loop for tok in toks
                     when (eq (asql.sql:token-kind tok) :str)
                       collect (asql.sql:token-val tok))))
    (assert (equal strs
                   '("a\\bcd" "a\\b'cd" "a\\b''cd" "abcd\\" "ab\\'cd" "\\\\"))
            () "got ~S" strs))

  ;; Standard backslash escapes and doubled quotes
  (let ((toks (asql.sql:tokenize "'a\\nb\\tc\\rd\\x41\\101''e'")))
    (assert (= (length toks) 2))
    (assert (eq (asql.sql:token-kind (first toks)) :str))
    (assert (string= (asql.sql:token-val (first toks))
                     (format nil "a~Cb~Cc~CdAA'e" #\Newline #\Tab #\Return))))

  ;; Dollar-quoted strings remain literal even when SCS is off
  (let ((toks (asql.sql:tokenize "$$a\\nb\\'c$$")))
    (assert (= (length toks) 2))
    (assert (eq (asql.sql:token-kind (first toks)) :str))
    (assert (string= (asql.sql:token-val (first toks)) "a\\nb\\'c")))

  ;; Trailing escaped quote leaves string unterminated (42601)
  (let ((caught nil))
    (handler-case (asql.sql:tokenize "'abc\\'")
      (asql.util:sql-syntax-error (e)
        (setq caught (asql.util:asql-error-code e))))
    (assert (string= caught "42601") () "expected 42601, got ~S" caught))

  ;; Verify parser accepts strings.sql:787/796 end-to-end when SCS is off
  (let ((stmt (asql.sql:parse-sql
               "select 'a\\\\bcd' as f1, 'a\\\\b\\'cd' as f2, 'a\\\\b\\'''cd' as f3, 'abcd\\\\' as f4, 'ab\\\\\\'cd' as f5, '\\\\\\\\' as f6")))
    (assert (not (null stmt))))
  "OK")
"""
        res = _run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')

    def test_sqlite_dialect_unchanged(self) -> None:
        lisp = r'''
(let ((asql.sql::*pg-standard-conforming-strings* nil))
  ;; SQLite ignores *pg-standard-conforming-strings*
  (let ((toks (asql.sql:tokenize "'a\\\\bcd'")))
    (assert (= (length toks) 2))
    (assert (eq (asql.sql:token-kind (first toks)) :str))
    (assert (string= (asql.sql:token-val (first toks)) "a\\\\bcd")))
  ;; Backslash does not escape single quote in SQLite
  (let ((toks (asql.sql:tokenize "'abcd\\'")))
    (assert (= (length toks) 2))
    (assert (eq (asql.sql:token-kind (first toks)) :str))
    (assert (string= (asql.sql:token-val (first toks)) "abcd\\")))
  "OK")
'''
        res = _run_lisp(lisp, dialect="sqlite")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')


if __name__ == "__main__":
    unittest.main()
