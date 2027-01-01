#!/usr/bin/env python3
"""Unit tests for Slice S1: PostgreSQL lexer & parser syntax behind ASQL_DIALECT=pg."""

import os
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


class TestPgSyntax(unittest.TestCase):
    def test_pg_lexer_and_parser_all(self):
        lisp = r'''
(progn
  ;; 1. :: cast token
  (let ((toks (asql.sql:tokenize "x::int")))
    (assert (eq (asql.sql:token-kind (second toks)) :punct))
    (assert (string= (asql.sql:token-val (second toks)) "::")))

  ;; 2. E'...' escape string literals
  (let ((toks (asql.sql:tokenize "E'a\\nb\\tc\\rd\\\\e\\'f''g'")))
    (assert (eq (asql.sql:token-kind (first toks)) :str))
    (assert (string= (asql.sql:token-val (first toks))
                     (format nil "a~Cb~Cc~Cd\\e'f'g" #\Newline #\Tab #\Return))))
  (let ((ok nil))
    (handler-case (asql.sql:tokenize "E'unterminated")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; 3. $$...$$ dollar-quoted string literals
  (let ((toks (asql.sql:tokenize "$$it's a \"test\"$$")))
    (assert (eq (asql.sql:token-kind (first toks)) :str))
    (assert (string= (asql.sql:token-val (first toks)) "it's a \"test\"")))
  (let ((toks (asql.sql:tokenize "$$$$")))
    (assert (eq (asql.sql:token-kind (first toks)) :str))
    (assert (string= (asql.sql:token-val (first toks)) "")))
  (let ((ok nil))
    (handler-case (asql.sql:tokenize "$$unterminated")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; 4. ILIKE token and parsing
  (let ((toks (asql.sql:tokenize "a ILIKE 'foo%'")))
    (assert (eq (asql.sql:token-kind (second toks)) :ident))
    (assert (string= (asql.sql:token-val (second toks)) "ilike")))
  (let ((e (asql.sql:parse-expr-string "a ILIKE 'foo%'")))
    (assert (asql.sql:like-expr-p e))
    (assert (asql.sql:like-expr-ilike-p e))
    (assert (not (asql.sql:like-expr-not-p e)))
    (assert (not (asql.sql:like-expr-glob-p e))))
  (let ((e (asql.sql:parse-expr-string "a NOT ILIKE 'bar%' ESCAPE '!'")))
    (assert (asql.sql:like-expr-p e))
    (assert (asql.sql:like-expr-ilike-p e))
    (assert (asql.sql:like-expr-not-p e))
    (assert (asql.sql:lit-expr-p (asql.sql:like-expr-escape e))))

  ;; 5. Postfix ::type cast and precedence
  (let ((e (asql.sql:parse-expr-string "'42'::int")))
    (assert (asql.sql:cast-expr-p e))
    (assert (string= (asql.sql:cast-expr-type e) "INTEGER"))
    (assert (string= (asql.sql:lit-expr-value (asql.sql:cast-expr-arg e)) "42")))
  (let ((e (asql.sql:parse-expr-string "'42'::int::text")))
    (assert (asql.sql:cast-expr-p e))
    (assert (string= (asql.sql:cast-expr-type e) "TEXT"))
    (assert (asql.sql:cast-expr-p (asql.sql:cast-expr-arg e)))
    (assert (string= (asql.sql:cast-expr-type (asql.sql:cast-expr-arg e)) "INTEGER")))
  (let ((e (asql.sql:parse-expr-string "-1::text")))
    (assert (asql.sql:unary-expr-p e))
    (assert (eq (asql.sql:unary-expr-op e) :neg))
    (assert (asql.sql:cast-expr-p (asql.sql:unary-expr-arg e))))
  (let ((e (asql.sql:parse-expr-string "1 + '2'::int")))
    (assert (asql.sql:binary-expr-p e))
    (assert (eq (asql.sql:binary-expr-op e) :add))
    (assert (asql.sql:cast-expr-p (asql.sql:binary-expr-right e))))

  ;; 6. Multi-word PG type names
  (dolist (pair '(("x::double precision" . "DOUBLE PRECISION")
                  ("x::character varying(20)" . "CHARACTER VARYING")
                  ("x::timestamp with time zone" . "TIMESTAMPTZ")
                  ("x::timestamp without time zone" . "TIMESTAMP")
                  ("x::timestamp(6) with time zone" . "TIMESTAMPTZ")
                  ("x::timestamptz" . "TIMESTAMPTZ")
                  ("x::serial" . "INTEGER")
                  ("x::bigserial" . "INTEGER")
                  ("x::smallserial" . "INTEGER")))
    (let ((e (asql.sql:parse-expr-string (car pair))))
      (assert (asql.sql:cast-expr-p e))
      (assert (string= (asql.sql:cast-expr-type e) (cdr pair)))))

  ;; 7. CAST(x AS NUMERIC|DECIMAL) stays cast-expr in PG mode
  (dolist (sql '("CAST('3.5' AS NUMERIC)" "CAST('3.5' AS DECIMAL(10,2))"))
    (let ((e (asql.sql:parse-expr-string sql)))
      (assert (asql.sql:cast-expr-p e))))

  ;; 8. DISTINCT ON (expr, ...)
  (let ((s (asql.sql:parse-sql "SELECT DISTINCT ON (a, b) a, b, c FROM t")))
    (assert (asql.sql:stmt-select-p s))
    (assert (asql.sql:stmt-select-distinct s))
    (assert (= (length (asql.sql:stmt-select-distinct-on s)) 2)))

  ;; 9. try-parse-fast-insert bypassed in PG mode
  (assert (null (asql.sql::try-parse-fast-insert "INSERT INTO t VALUES (1)")))

  (princ "PG_SYNTAX_OK")
  (terpri))
'''
        out = run_lisp(lisp, dialect="pg")
        self.assertIn("PG_SYNTAX_OK", out)

    def test_sqlite_dialect_untouched(self):
        lisp = r'''
(progn
  ;; :: rejected in sqlite mode
  (let ((ok nil))
    (handler-case (asql.sql:tokenize "x::int")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; $$ rejected in sqlite mode
  (let ((ok nil))
    (handler-case (asql.sql:tokenize "$$abc$$")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; E'...' not treated as escape string in sqlite mode
  (let ((ok nil))
    (handler-case (asql.sql:parse-expr-string "E'a\\nb'")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; ILIKE not treated as infix op in sqlite mode
  (let ((ok nil))
    (handler-case (asql.sql:parse-sql "SELECT 'a' ILIKE 'A'")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; DISTINCT ON not accepted in sqlite mode
  (let ((ok nil))
    (handler-case (asql.sql:parse-sql "SELECT DISTINCT ON (a) a FROM t")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; CAST(x AS NUMERIC) still lowers to binary-expr :add x 0 in sqlite mode
  (let ((e (asql.sql:parse-expr-string "CAST('3' AS NUMERIC)")))
    (assert (asql.sql:binary-expr-p e))
    (assert (eq (asql.sql:binary-expr-op e) :add)))

  ;; try-parse-fast-insert still active in sqlite mode
  (assert (asql.sql:stmt-insert-p (asql.sql::try-parse-fast-insert "INSERT INTO t VALUES (1)")))

  ;; regular LIKE still works with ilike-p = NIL
  (let ((e (asql.sql:parse-expr-string "a LIKE 'foo%'")))
    (assert (asql.sql:like-expr-p e))
    (assert (not (asql.sql:like-expr-ilike-p e))))

  (princ "SQLITE_UNTOUCHED_OK")
  (terpri))
'''
        out = run_lisp(lisp, dialect="sqlite")
        self.assertIn("SQLITE_UNTOUCHED_OK", out)


if __name__ == "__main__":
    unittest.main()
