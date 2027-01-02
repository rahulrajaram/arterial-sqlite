#!/usr/bin/env python3
"""Unit tests for Slice S8: PG parser type-alias preservation and PG scalar builtins."""

import os
import re
import shutil
import subprocess
import unittest


REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))


def find_arterial_bin():
    env_bin = os.environ.get("ARTERIAL_BIN")
    if env_bin:
        return env_bin
    found = shutil.which("arterial")
    if found:
        return found
    raise RuntimeError("arterial binary not found; set ARTERIAL_BIN or add arterial to PATH")


def run_lisp(expr, dialect=None):
    arterial = find_arterial_bin()
    load_path = os.path.join(REPO_ROOT, "load.lisp")
    env = os.environ.copy()
    env["ASQL_ROOT"] = REPO_ROOT
    env.pop("ASQL_MODE", None)
    if dialect is None:
        env.pop("ASQL_DIALECT", None)
    else:
        env["ASQL_DIALECT"] = dialect

    wrapped = (
        f'(load "{load_path}") '
        '(let ((asql.util:*sql-dialect* '
        '(or (asql.util:parse-dialect-name (asql.util:get-env "ASQL_DIALECT")) :sqlite))) '
        f'{expr})'
    )
    proc = subprocess.run(
        [arterial, "eval", "-p", wrapped],
        env=env,
        capture_output=True,
        text=True,
        timeout=60,
    )
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial eval failed (rc={proc.returncode})\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout.strip()


class TestPgFunctions(unittest.TestCase):
    def test_pg_type_alias_preservation(self):
        lisp = r'''
(progn
  (dolist (pair '(("CAST('true' AS BOOLEAN)" . "BOOLEAN")
                  ("CAST('true' AS BOOL)" . "BOOLEAN")
                  ("CAST('3.5' AS NUMERIC)" . "NUMERIC")
                  ("CAST('3.5' AS DECIMAL(10, 2))" . "DECIMAL(10,2)")
                  ("CAST('1.5' AS DOUBLE PRECISION)" . "DOUBLE PRECISION")
                  ("CAST('1.5' AS FLOAT4)" . "FLOAT4")
                  ("CAST('1.5' AS FLOAT8)" . "FLOAT8")
                  ("CAST('1' AS INT2)" . "INT2")
                  ("CAST('1' AS INT4)" . "INT4")
                  ("CAST('1' AS INT8)" . "INT8")
                  ("CAST('hi' AS VARCHAR(20))" . "VARCHAR")
                  ("CAST('hi' AS CHARACTER VARYING(20))" . "CHARACTER VARYING")
                  ("CAST('hi' AS BYTEA)" . "BYTEA")
                  ("CAST('2026-01-01' AS TIMESTAMPTZ)" . "TIMESTAMPTZ")
                  ("CAST('2026-01-01' AS TIMESTAMP WITH TIME ZONE)" . "TIMESTAMPTZ")
                  ("CAST('2026-01-01' AS TIMESTAMP WITHOUT TIME ZONE)" . "TIMESTAMP")
                  ("CAST('2026-01-01' AS TIMESTAMP)" . "TIMESTAMP")
                  ("CAST('2026-01-01' AS DATE)" . "DATE")
                  ("CAST('12:00:00' AS TIME)" . "TIME")
                  ("'true'::BOOLEAN" . "BOOLEAN")
                  ("'true'::BOOL" . "BOOLEAN")
                  ("'3.5'::NUMERIC" . "NUMERIC")
                  ("'3.5'::DECIMAL(10,2)" . "DECIMAL(10,2)")
                  ("'1.5'::DOUBLE PRECISION" . "DOUBLE PRECISION")
                  ("'1.5'::FLOAT4" . "FLOAT4")
                  ("'1.5'::FLOAT8" . "FLOAT8")
                  ("'1'::INT2" . "INT2")
                  ("'1'::INT4" . "INT4")
                  ("'1'::INT8" . "INT8")
                  ("'hi'::VARCHAR(10)" . "VARCHAR")
                  ("'hi'::CHARACTER VARYING(10)" . "CHARACTER VARYING")
                  ("'hi'::BYTEA" . "BYTEA")
                  ("'2026-01-01'::TIMESTAMPTZ" . "TIMESTAMPTZ")
                  ("'2026-01-01'::TIMESTAMP" . "TIMESTAMP")
                  ("'2026-01-01'::DATE" . "DATE")
                  ("'12:00:00'::TIME" . "TIME")))
    (let* ((sql (format nil "SELECT ~A" (car pair)))
           (stmt (asql.sql:parse-sql sql))
           (expr (asql.sql:select-item-expr (first (asql.sql:stmt-select-columns stmt)))))
      (assert (asql.sql:cast-expr-p expr))
      (assert (string= (asql.sql:cast-expr-type expr) (cdr pair)))))

  ;; int/serial still normalize to INTEGER in PG mode
  (let ((e (asql.sql:parse-expr-string "'42'::int")))
    (assert (asql.sql:cast-expr-p e))
    (assert (string= (asql.sql:cast-expr-type e) "INTEGER")))

  (princ "PG_TYPES_OK")
  (terpri))
'''
        out = run_lisp(lisp, dialect="pg")
        self.assertIn("PG_TYPES_OK", out)

    def test_pg_scalar_builtins(self):
        lisp = r'''
(progn
  (flet ((call (name &rest args)
           (asql.exec::scalar-func name args))
         (nullp (v)
           (asql.exec::sql-null-p v)))
    ;; now() returns ISO-8601 UTC string
    (let ((ts (call "now")))
      (assert (stringp ts))
      (assert (= (length ts) 20))
      (assert (char= (char ts 4) #\-))
      (assert (char= (char ts 7) #\-))
      (assert (char= (char ts 10) #\T))
      (assert (char= (char ts 13) #\:))
      (assert (char= (char ts 16) #\:))
      (assert (char= (char ts 19) #\Z)))

    ;; btrim
    (assert (string= (call "btrim" "  hi  ") "hi"))
    (assert (string= (call "btrim" "xyxtrimyyx" "xyz") "trim"))
    (assert (nullp (call "btrim" asql.exec::+sql-null+)))
    (assert (nullp (call "btrim" "hi" asql.exec::+sql-null+)))

    ;; lpad
    (assert (string= (call "lpad" "hi" 5 "xy") "xyxhi"))
    (assert (string= (call "lpad" "hi" 5) "   hi"))
    (assert (string= (call "lpad" "hello" 3 "x") "hel"))
    (assert (string= (call "lpad" "hello" 0 "x") ""))
    (assert (string= (call "lpad" "hi" 5 "") "hi"))
    (assert (nullp (call "lpad" asql.exec::+sql-null+ 5 "x")))
    (assert (nullp (call "lpad" "hi" asql.exec::+sql-null+ "x")))
    (assert (nullp (call "lpad" "hi" 5 asql.exec::+sql-null+)))

    ;; rpad
    (assert (string= (call "rpad" "hi" 5 "xy") "hixyx"))
    (assert (string= (call "rpad" "hi" 5) "hi   "))
    (assert (string= (call "rpad" "hello" 3 "x") "hel"))
    (assert (string= (call "rpad" "hello" -1 "x") ""))
    (assert (string= (call "rpad" "hi" 5 "") "hi"))
    (assert (nullp (call "rpad" asql.exec::+sql-null+ 5 "x")))
    (assert (nullp (call "rpad" "hi" asql.exec::+sql-null+ "x")))
    (assert (nullp (call "rpad" "hi" 5 asql.exec::+sql-null+)))

    ;; left
    (assert (string= (call "left" "abcde" 2) "ab"))
    (assert (string= (call "left" "abcde" -2) "abc"))
    (assert (string= (call "left" "abcde" 0) ""))
    (assert (string= (call "left" "abcde" -10) ""))
    (assert (string= (call "left" "abcde" 10) "abcde"))
    (assert (nullp (call "left" asql.exec::+sql-null+ 2)))
    (assert (nullp (call "left" "abcde" asql.exec::+sql-null+)))

    ;; right
    (assert (string= (call "right" "abcde" 2) "de"))
    (assert (string= (call "right" "abcde" -2) "cde"))
    (assert (string= (call "right" "abcde" 0) ""))
    (assert (string= (call "right" "abcde" -10) ""))
    (assert (string= (call "right" "abcde" 10) "abcde"))
    (assert (nullp (call "right" asql.exec::+sql-null+ 2)))
    (assert (nullp (call "right" "abcde" asql.exec::+sql-null+)))

    ;; split_part
    (assert (string= (call "split_part" "abc~@~def~@~ghi" "~@~" 2) "def"))
    (assert (string= (call "split_part" "abc,def,ghi" "," -1) "ghi"))
    (assert (string= (call "split_part" "abc,def,ghi" "," 5) ""))
    (assert (string= (call "split_part" "abc,def,ghi" "," -5) ""))
    (assert (string= (call "split_part" "abc" "" 1) "abc"))
    (assert (string= (call "split_part" "abc" "" 2) ""))
    (assert (string= (call "split_part" "a,b," "," 3) ""))
    (assert (nullp (call "split_part" asql.exec::+sql-null+ "," 1)))
    (assert (nullp (call "split_part" "a,b" asql.exec::+sql-null+ 1)))
    (assert (nullp (call "split_part" "a,b" "," asql.exec::+sql-null+)))
    (let ((ok nil))
      (handler-case (call "split_part" "a,b" "," 0)
        (asql.util:sql-runtime-error () (setq ok t)))
      (assert ok))

    ;; repeat
    (assert (string= (call "repeat" "Pg" 4) "PgPgPgPg"))
    (assert (string= (call "repeat" "Pg" 0) ""))
    (assert (string= (call "repeat" "Pg" -3) ""))
    (assert (string= (call "repeat" "" 5) ""))
    (assert (nullp (call "repeat" asql.exec::+sql-null+ 3)))
    (assert (nullp (call "repeat" "Pg" asql.exec::+sql-null+)))

    ;; reverse
    (assert (string= (call "reverse" "abcde") "edcba"))
    (assert (string= (call "reverse" "") ""))
    (assert (nullp (call "reverse" asql.exec::+sql-null+)))

    ;; concat & concat_ws (existing builtins verified with PG NULL rules)
    (assert (string= (call "concat" "abcde" 2 asql.exec::+sql-null+ 22) "abcde222"))
    (assert (string= (call "concat" asql.exec::+sql-null+) ""))
    (assert (string= (call "concat_ws" "," "abcde" 2 asql.exec::+sql-null+ 22) "abcde,2,22"))
    (assert (nullp (call "concat_ws" asql.exec::+sql-null+ "a" "b"))))

  (princ "PG_BUILTINS_OK")
  (terpri))
'''
        out = run_lisp(lisp, dialect="pg")
        self.assertIn("PG_BUILTINS_OK", out)

    def test_sqlite_type_aliases_untouched(self):
        lisp = r'''
(progn
  (dolist (pair '(("CAST('1' AS BOOLEAN)" . "INTEGER")
                  ("CAST('1' AS BOOL)" . "INTEGER")
                  ("CAST('1' AS INT2)" . "INTEGER")
                  ("CAST('1' AS INT4)" . "INTEGER")
                  ("CAST('1' AS INT8)" . "INTEGER")
                  ("CAST('hi' AS VARCHAR(10))" . "TEXT")
                  ("CAST('hi' AS BYTEA)" . "BLOB")))
    (let ((e (asql.sql:parse-expr-string (car pair))))
      (assert (asql.sql:cast-expr-p e))
      (assert (string= (asql.sql:cast-expr-type e) (cdr pair)))))

  ;; CAST(x AS NUMERIC) still lowers to binary-expr :add x 0 in sqlite mode
  (let ((e (asql.sql:parse-expr-string "CAST('3' AS NUMERIC)")))
    (assert (asql.sql:binary-expr-p e))
    (assert (eq (asql.sql:binary-expr-op e) :add)))

  (princ "SQLITE_TYPES_OK")
  (terpri))
'''
        out = run_lisp(lisp, dialect="sqlite")
        self.assertIn("SQLITE_TYPES_OK", out)


if __name__ == "__main__":
    unittest.main()
