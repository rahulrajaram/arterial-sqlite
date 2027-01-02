#!/usr/bin/env python3
"""Tests for Wave 29 S108: PG dollar-quoted strings ($tag$...$tag$) and ^/@ tokens."""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = (
    os.environ.get("ARTERIAL_BIN")
    or shutil.which("arterial")
    or "/fast/tmp/arterial-c56/arterial"
)
DEFAULT_PG_BIN = os.environ.get("PG_BIN") or (
    os.path.dirname(os.path.realpath(shutil.which("initdb")))
    if shutil.which("initdb")
    else "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin"
)
DEFAULT_PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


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


def _stop_server(proc: subprocess.Popen[bytes]) -> None:
    if proc.poll() is None:
        proc.terminate()
        try:
            proc.wait(timeout=5)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=5)
    if proc.stdout is not None:
        proc.stdout.close()
    if proc.stderr is not None:
        proc.stderr.close()


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable",
)
class TestPgW29S108LexerUnit(unittest.TestCase):
    def test_pg_dollar_quoted_strings(self) -> None:
        lisp = r'''
(progn
  (flet ((assert-syntax-err (sql)
           (let ((caught nil))
             (handler-case (asql.sql:tokenize sql)
               (asql.util:sql-syntax-error (e)
                 (setq caught (asql.util:asql-error-code e))))
             (assert (string= caught "42601") ()
                     "expected 42601 for ~S, got ~S" sql caught))))
    ;; Empty and tagged dollar-quoted literals
    (dolist (pair '(("$$$$" . "")
                    ("$$hello world$$" . "hello world")
                    ("$re$(bar)(beque)$re$" . "(bar)(beque)")
                    ("$re$\\s+$re$" . "\\s+")
                    ("$tag_1$body$tag_1$" . "body")
                    ("$_$under$_$" . "under")
                    ("$A0_z$mixed$A0_z$" . "mixed")
                    ("$tag$$tag$" . "")
                    ("$café$utf8$café$" . "utf8")
                    ("$$nested $re$ inner$$" . "nested $re$ inner")
                    ("$re$nested $$ inner$re$" . "nested $$ inner")
                    ("$a$hello $$a$" . "hello $")
                    ("$ab$hello $a$ab$" . "hello $a")))
      (let ((toks (asql.sql:tokenize (car pair))))
        (assert (= (length toks) 2))
        (assert (eq (asql.sql:token-kind (first toks)) :str))
        (assert (string= (asql.sql:token-val (first toks)) (cdr pair)))
        (assert (eq (asql.sql:token-kind (second toks)) :eof))))

    ;; Adjacent tagged dollar-quoted strings
    (let ((toks (asql.sql:tokenize "$a$x$a$$b$y$b$")))
      (assert (= (length toks) 3))
      (assert (eq (asql.sql:token-kind (first toks)) :str))
      (assert (string= (asql.sql:token-val (first toks)) "x"))
      (assert (eq (asql.sql:token-kind (second toks)) :str))
      (assert (string= (asql.sql:token-val (second toks)) "y")))

    ;; Positional params ($1, $12) must remain :param, never dollar-quoted
    (let ((toks (asql.sql:tokenize "SELECT $1, $12, $1abc$")))
      (assert (eq (asql.sql:token-kind (second toks)) :param))
      (assert (= (asql.sql:token-val (second toks)) 1))
      (assert (eq (asql.sql:token-kind (fourth toks)) :param))
      (assert (= (asql.sql:token-val (fourth toks)) 12))
      (assert (eq (asql.sql:token-kind (nth 5 toks)) :param))
      (assert (= (asql.sql:token-val (nth 5 toks)) 1))
      (assert (eq (asql.sql:token-kind (nth 6 toks)) :ident))
      (assert (string= (asql.sql:token-val (nth 6 toks)) "abc$")))

    ;; Case-sensitive tags, unterminated, and unclosed tag openers raise 42601
    (assert-syntax-err "$re$abc$RE$")
    (assert-syntax-err "$re$abc")
    (assert-syntax-err "$re$abc$re")
    (assert-syntax-err "$$abc$")
    (assert-syntax-err "SELECT $foo")
    (assert-syntax-err "SELECT $foo + 1"))
  "OK")
'''
        res = _run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')

    def test_pg_caret_and_at_tokens(self) -> None:
        lisp = r'''
(progn
  ;; Verify tokstream emits ^ with *infix-pow-info* and @ with NIL infix info
  (let ((ts (asql.sql::make-tokstream)))
    (asql.sql::tokenize-into-stream "f.f1 ^ 2 + @f.f1" ts)
    (let ((kinds (asql.sql::tokstream-kinds ts))
          (vals (asql.sql::tokstream-vals ts))
          (kws (asql.sql::tokstream-kws ts))
          (len (asql.sql::tokstream-len ts)))
      ;; f . f1 ^ 2 + @ f . f1 :eof => 11 tokens
      (assert (= len 11))
      (assert (eq (svref kinds 3) :punct))
      (assert (string= (svref vals 3) "^"))
      (assert (equal (svref kws 3) '(:pow . 85)))
      (assert (eq (svref kinds 6) :punct))
      (assert (string= (svref vals 6) "@"))
      (assert (null (svref kws 6)))))

  ;; Two-character @ operators remain intact
  (dolist (pair '(("a @@ b" . "@@")
                  ("a @> b" . "@>")
                  ("a @? b" . "@?")
                  ("a <@ b" . "<@")))
    (let ((toks (asql.sql:tokenize (car pair))))
      (assert (eq (asql.sql:token-kind (second toks)) :punct))
      (assert (string= (asql.sql:token-val (second toks)) (cdr pair)))))
  "OK")
'''
        res = _run_lisp(lisp, dialect="pg")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')

    def test_sqlite_dialect_unchanged(self) -> None:
        lisp = r'''
(progn
  (flet ((assert-syntax-err (sql)
           (let ((caught nil))
             (handler-case (asql.sql:tokenize sql)
               (asql.util:sql-syntax-error (e)
                 (setq caught (asql.util:asql-error-code e))))
             (assert (string= caught "42601") ()
                     "expected 42601 in sqlite for ~S, got ~S" sql caught))))
    (assert-syntax-err "SELECT $$hello$$")
    (assert-syntax-err "SELECT $re$hello$re$")
    (assert-syntax-err "SELECT 2 ^ 3")
    (assert-syntax-err "SELECT @x"))
  (let ((toks (asql.sql:tokenize "SELECT $1")))
    (assert (eq (asql.sql:token-kind (second toks)) :param))
    (assert (= (asql.sql:token-val (second toks)) 1)))
  "OK")
'''
        res = _run_lisp(lisp, dialect="sqlite")
        self.assertEqual(res.returncode, 0, res.stderr + res.stdout)
        self.assertEqual(res.stdout.strip().splitlines()[-1], '"OK"')


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL)
    and pathlib.Path(DEFAULT_ARTERIAL).is_file()
    and os.path.isdir(DEFAULT_PG_BIN),
    "arterial binary or PostgreSQL 17 binaries unavailable",
)
class TestPgW29S108LexerLiveDiff(unittest.TestCase):
    pg_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    pg_env: dict[str, str] = {}
    pg_port: int = 0
    art_proc: subprocess.Popen[bytes] | None = None
    art_port: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s108_pg_", dir="/fast/tmp")
        pgdata = os.path.join(cls.pg_tmpdir.name, "pgdata")
        cls.pg_env = os.environ.copy()
        cls.pg_env["LC_ALL"] = "C"
        if DEFAULT_PG_LIB:
            existing = cls.pg_env.get("LD_LIBRARY_PATH", "")
            cls.pg_env["LD_LIBRARY_PATH"] = (
                f"{DEFAULT_PG_LIB}:{existing}" if existing else DEFAULT_PG_LIB
            )
        subprocess.run(
            [
                os.path.join(DEFAULT_PG_BIN, "initdb"),
                "-D",
                pgdata,
                "-U",
                pg_oracle.PG_DEFAULT_USER,
                "--auth=trust",
                "-E",
                "UTF8",
                "--locale=C",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        cls.pg_port = pg_oracle._pick_free_port()
        subprocess.run(
            [
                os.path.join(DEFAULT_PG_BIN, "pg_ctl"),
                "-D",
                pgdata,
                "-l",
                os.path.join(cls.pg_tmpdir.name, "pg.log"),
                "-o",
                f"-p {cls.pg_port} -k {cls.pg_tmpdir.name} -h {pg_oracle.PG_DEFAULT_HOST}",
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s108_art_", dir="/fast/tmp")
        cls.art_proc, cls.art_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.art_tmpdir.name, "art_pg.db")
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.art_proc is not None:
            _stop_server(cls.art_proc)
        if cls.art_tmpdir is not None:
            cls.art_tmpdir.cleanup()
        if cls.pg_tmpdir is not None:
            pgdata = os.path.join(cls.pg_tmpdir.name, "pgdata")
            if os.path.isdir(pgdata):
                subprocess.run(
                    [os.path.join(DEFAULT_PG_BIN, "pg_ctl"), "-D", pgdata, "stop", "-m", "fast"],
                    env=cls.pg_env,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                )
            cls.pg_tmpdir.cleanup()

    def test_tagged_dollar_strings_match_pg17(self) -> None:
        queries = [
            "SELECT $re$(bar)(beque)$re$ AS pat",
            "SELECT $tag_1$hello $$tag_1$ AS s",
            "SELECT $re$\\s+$re$ AS ws",
            "SELECT regexp_like('foobarbequebaz', $re$(bar)(beque)$re$)",
            "SELECT regexp_like('foObARbEqUEbAz', $re$(bar)(beque)$re$, 'i')",
            "SELECT regexp_replace('foobarbequebaz', $re$(bar)(beque)$re$, $r$X$r$)",
        ]
        pg_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        art_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            for sql in queries:
                pg_res = pg_c.simple_query(sql)
                art_res = art_c.simple_query(sql)
                self.assertIsNone(pg_res["sqlstate"], (sql, pg_res))
                self.assertIsNone(art_res["sqlstate"], (sql, art_res))
                self.assertEqual(art_res["rows"], pg_res["rows"], sql)

            # Verify caret/at and regexp_matches no longer fail in the lexer (not 42601 from lexer)
            rm_res = art_c.simple_query("SELECT regexp_matches('foobarbequebaz', $re$(bar)(beque)$re$)")
            self.assertNotEqual(rm_res["sqlstate"], "42601", rm_res)
        finally:
            pg_c.close()
            art_c.close()


if __name__ == "__main__":
    unittest.main()
