#!/usr/bin/env python3
"""Wave 39 S184: PostgreSQL C/POSIX collation normalization in src/exec/value.lisp.

Covers:
1. *supported-collations* remains '("BINARY" "NOCASE" "RTRIM") in both dialects
   (preserving the SQLite built-in contract used by pragmas/REINDEX).
2. In PostgreSQL dialect mode (ASQL_DIALECT=pg):
   - sql-collation-name accepts C, c, POSIX, posix, DEFAULT, default,
     quoted forms ("C", "POSIX"), and pg_catalog-qualified forms
     ("pg_catalog"."C", "pg_catalog"."POSIX", pg_catalog.C,
     pg_catalog."POSIX", "PG_CATALOG"."default"), mapping all to "BINARY".
   - sql-collation-name preserves BINARY, NOCASE, RTRIM, and NIL -> "BINARY".
   - sql-collation-name rejects unknown collations (en_US.UTF-8, other.C,
     "other"."C", pg_catalog.en_US, NOPE) with SQLSTATE 42704.
   - sql-text-compare and sql-collate-key enforce codepoint/bytewise BINARY
     semantics for "BINARY", "C", and "POSIX".
3. In SQLite dialect mode (ASQL_DIALECT=sqlite):
   - sql-collation-name accepts BINARY, NOCASE, RTRIM, and NIL -> "BINARY".
   - sql-collation-name rejects C, POSIX, DEFAULT, "C", and "pg_catalog"."C"
     with SQLSTATE 42704.
"""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = (
    os.environ.get("ARTERIAL_BIN")
    or os.environ.get("ARTERIAL")
    or "/fast/tmp/arterial-c56/arterial"
)

PROBE_LISP = r"""
(in-package #:cl-user)
(defparameter *root* (let ((e (or #+arterial (arterial:getenv "ASQL_ROOT")
                                  #+sbcl (sb-ext:posix-getenv "ASQL_ROOT"))))
                       (if (char= (char e (1- (length e))) #\/)
                           e
                           (concatenate 'string e "/"))))
(load (concatenate 'string *root* "src/package.lisp"))
(load (concatenate 'string *root* "src/util.lisp"))
(load (concatenate 'string *root* "src/exec/value.lisp"))

(in-package #:asql.exec)

(defun check-ok (label got expected)
  (unless (equal got expected)
    (format t "FAIL ~A: got ~S expected ~S~%" label got expected)
    (error "assertion failed: ~A" label))
  (format t "OK ~A => ~S~%" label got))

(defun check-err-42704 (label name)
  (let ((caught nil)
        (code nil))
    (handler-case
        (sql-collation-name name)
      (sql-runtime-error (c)
        (setq caught t)
        (setq code (asql-error-code c))))
    (unless (and caught (string= code "42704"))
      (format t "FAIL ~A: caught=~S code=~S~%" label caught code)
      (error "expected 42704 for ~A" label))
    (format t "OK ~A => 42704~%" label)))

;; 1. *supported-collations* contract unchanged in both dialects
(check-ok "supported-collations" *supported-collations* '("BINARY" "NOCASE" "RTRIM"))

;; 2. Common built-ins & NIL
(check-ok "nil" (sql-collation-name nil) "BINARY")
(check-ok "binary" (sql-collation-name "BINARY") "BINARY")
(check-ok "binary-lower" (sql-collation-name "binary") "BINARY")
(check-ok "nocase" (sql-collation-name "NOCASE") "NOCASE")
(check-ok "rtrim" (sql-collation-name "RTRIM") "RTRIM")

;; 3. Dialect-specific checks
(if (postgres-dialect-p)
    (progn
      (check-ok "pg-C" (sql-collation-name "C") "BINARY")
      (check-ok "pg-c" (sql-collation-name "c") "BINARY")
      (check-ok "pg-POSIX" (sql-collation-name "POSIX") "BINARY")
      (check-ok "pg-posix" (sql-collation-name "posix") "BINARY")
      (check-ok "pg-DEFAULT" (sql-collation-name "DEFAULT") "BINARY")
      (check-ok "pg-default" (sql-collation-name "default") "BINARY")
      (check-ok "pg-quoted-C" (sql-collation-name "\"C\"") "BINARY")
      (check-ok "pg-quoted-POSIX" (sql-collation-name "\"POSIX\"") "BINARY")
      (check-ok "pg-qual-quoted-C" (sql-collation-name "\"pg_catalog\".\"C\"") "BINARY")
      (check-ok "pg-qual-quoted-POSIX" (sql-collation-name "\"pg_catalog\".\"POSIX\"") "BINARY")
      (check-ok "pg-qual-C" (sql-collation-name "pg_catalog.C") "BINARY")
      (check-ok "pg-qual-mixed-POSIX" (sql-collation-name "pg_catalog.\"POSIX\"") "BINARY")
      (check-ok "pg-qual-upper-default" (sql-collation-name "\"PG_CATALOG\".\"default\"") "BINARY")
      (check-err-42704 "pg-en_US" "en_US.UTF-8")
      (check-err-42704 "pg-other-C" "other.C")
      (check-err-42704 "pg-quoted-other-C" "\"other\".\"C\"")
      (check-err-42704 "pg-qual-en_US" "pg_catalog.en_US")
      (check-err-42704 "pg-nope" "NOPE")
      ;; Codepoint/bytewise BINARY comparison semantics
      (check-ok "cmp-C-case" (sql-text-compare "Z" "a" (sql-collation-name "C")) -1)
      (check-ok "cmp-POSIX-case" (sql-text-compare "Z" "a" (sql-collation-name "POSIX")) -1)
      (check-ok "cmp-C-eq" (sql-text-compare "abc" "abc" (sql-collation-name "C")) 0)
      (check-ok "cmp-POSIX-space" (sql-text-compare "a" "a " (sql-collation-name "POSIX")) -1)
      (check-ok "key-C-case" (equal (sql-collate-key "A" (sql-collation-name "C"))
                                    (sql-collate-key "a" (sql-collation-name "C"))) nil)
      (check-ok "key-POSIX-space" (equal (sql-collate-key "a" (sql-collation-name "POSIX"))
                                         (sql-collate-key "a " (sql-collation-name "POSIX"))) nil))
    (progn
      (check-err-42704 "sqlite-C" "C")
      (check-err-42704 "sqlite-POSIX" "POSIX")
      (check-err-42704 "sqlite-DEFAULT" "DEFAULT")
      (check-err-42704 "sqlite-quoted-C" "\"C\"")
      (check-err-42704 "sqlite-qual-C" "\"pg_catalog\".\"C\"")
      (check-err-42704 "sqlite-nope" "NOPE")))

(format t "ALL_OK~%")
"""


def _run_probe(dialect: str) -> subprocess.CompletedProcess[str]:
    base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
    if not os.path.isdir(base_tmp):
        base_tmp = tempfile.gettempdir()
    with tempfile.NamedTemporaryFile(
        mode="w", suffix=".lisp", prefix="asql_s184_", dir=base_tmp, delete=False
    ) as fh:
        fh.write(PROBE_LISP)
        script_path = fh.name
    try:
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        env["ASQL_DIALECT"] = dialect
        return subprocess.run(
            [ARTERIAL_BIN, "run", script_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
    finally:
        try:
            os.unlink(script_path)
        except OSError:
            pass


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN)),
    "arterial binary unavailable",
)
class TestPgW39S184ValueCollate(unittest.TestCase):
    def test_pg_dialect_accepts_c_posix_and_pg_catalog_forms(self) -> None:
        proc = _run_probe("pg")
        self.assertEqual(
            proc.returncode,
            0,
            msg=f"stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
        )
        self.assertIn("ALL_OK", proc.stdout)

    def test_sqlite_dialect_preserves_supported_collations_contract(self) -> None:
        proc = _run_probe("sqlite")
        self.assertEqual(
            proc.returncode,
            0,
            msg=f"stdout:\n{proc.stdout}\nstderr:\n{proc.stderr}",
        )
        self.assertIn("ALL_OK", proc.stdout)


if __name__ == "__main__":
    unittest.main()
