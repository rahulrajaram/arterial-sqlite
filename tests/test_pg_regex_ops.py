#!/usr/bin/env python3
"""Unit tests for Slice S20: PG regex operators, OPERATOR(...), schema-qualified
COLLATE, and pg_catalog.* function calls behind ASQL_DIALECT=pg."""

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


class TestPgRegexOps(unittest.TestCase):
    def test_pg_regex_and_psql_constructs(self):
        lisp = r'''
(progn
  ;; 1. Lexer tokens for ~, ~*, !~, !~*
  (dolist (pair '(("a ~ 'x'" . "~")
                  ("a ~* 'x'" . "~*")
                  ("a !~ 'x'" . "!~")
                  ("a !~* 'x'" . "!~*")))
    (let ((toks (asql.sql:tokenize (car pair))))
      (assert (eq (asql.sql:token-kind (second toks)) :punct))
      (assert (string= (asql.sql:token-val (second toks)) (cdr pair)))))

  ;; 2. Direct regex infix expressions
  (dolist (pair '(("n.nspname ~ '^pg_'" . :pg-regex)
                  ("n.nspname ~* '^pg_'" . :pg-regex-ci)
                  ("n.nspname !~ '^pg_toast'" . :pg-not-regex)
                  ("n.nspname !~* '^pg_'" . :pg-not-regex-ci)))
    (let ((e (asql.sql:parse-expr-string (car pair))))
      (assert (asql.sql:binary-expr-p e))
      (assert (eq (asql.sql:binary-expr-op e) (cdr pair)))))

  ;; Precedence check: AND binds looser than ~ / !~
  (let ((e (asql.sql:parse-expr-string "n.nspname !~ '^pg_toast' AND n.nspname !~ '^pg_'")))
    (assert (asql.sql:binary-expr-p e))
    (assert (eq (asql.sql:binary-expr-op e) :and))
    (assert (eq (asql.sql:binary-expr-op (asql.sql:binary-expr-left e)) :pg-not-regex))
    (assert (eq (asql.sql:binary-expr-op (asql.sql:binary-expr-right e)) :pg-not-regex)))

  ;; 3. OPERATOR([schema.]op) lowering
  (dolist (pair '(("c.relname OPERATOR(pg_catalog.~) '^(items)$'" . :pg-regex)
                  ("c.relname OPERATOR(pg_catalog.~*) '^(items)$'" . :pg-regex-ci)
                  ("c.relname OPERATOR(pg_catalog.!~) '^(items)$'" . :pg-not-regex)
                  ("c.relname OPERATOR(pg_catalog.!~*) '^(items)$'" . :pg-not-regex-ci)
                  ("a OPERATOR(pg_catalog.=) b" . :eq)
                  ("a OPERATOR(pg_catalog.<>) b" . :ne)
                  ("a OPERATOR(pg_catalog.!=) b" . :ne)
                  ("a OPERATOR(pg_catalog.<) b" . :lt)
                  ("a OPERATOR(pg_catalog.<=) b" . :le)
                  ("a OPERATOR(pg_catalog.>) b" . :gt)
                  ("a OPERATOR(pg_catalog.>=) b" . :ge)
                  ("c.relname OPERATOR(~) '^(items)$'" . :pg-regex)))
    (let ((e (asql.sql:parse-expr-string (car pair))))
      (assert (asql.sql:binary-expr-p e))
      (assert (eq (asql.sql:binary-expr-op e) (cdr pair)))))

  ;; OPERATOR still usable as column alias when not followed by '('
  (let ((s (asql.sql:parse-sql "SELECT a operator FROM t")))
    (assert (asql.sql:stmt-select-p s))
    (assert (string= (asql.sql:select-item-alias (first (asql.sql:stmt-select-columns s)))
                     "operator")))

  ;; 4. Schema-qualified COLLATE pg_catalog.default and bare COLLATE default
  (let ((e (asql.sql:parse-expr-string
            "c.relname OPERATOR(pg_catalog.~) '^(items)$' COLLATE pg_catalog.default")))
    (assert (asql.sql:binary-expr-p e))
    (assert (eq (asql.sql:binary-expr-op e) :pg-regex))
    (assert (asql.sql:collate-expr-p (asql.sql:binary-expr-right e)))
    (assert (string= (asql.sql:collate-expr-collation (asql.sql:binary-expr-right e))
                     "BINARY")))
  (let ((e (asql.sql:parse-expr-string "'x' COLLATE default")))
    (assert (asql.sql:collate-expr-p e))
    (assert (string= (asql.sql:collate-expr-collation e) "BINARY")))

  ;; Unknown PG collation still rejected with 42704
  (let ((ok nil))
    (handler-case (asql.sql:parse-expr-string "'x' COLLATE pg_catalog.no_such_collation")
      (asql.util:sql-runtime-error (err)
        (when (string= (asql.util:asql-error-code err) "42704")
          (setq ok t))))
    (assert ok))

  ;; 5. pg_catalog.* function calls strip pg_catalog. prefix
  (dolist (pair '(("pg_catalog.pg_get_userbyid(c.relowner)" . "pg_get_userbyid")
                  ("pg_catalog.pg_table_is_visible(c.oid)" . "pg_table_is_visible")))
    (let ((e (asql.sql:parse-expr-string (car pair))))
      (assert (asql.sql:func-expr-p e))
      (assert (string= (asql.sql:func-expr-name e) (cdr pair)))))

  ;; 6. Full psql \dn, \dt, \d items style queries parse cleanly
  (assert (asql.sql:stmt-select-p
           (asql.sql:parse-sql
            "SELECT n.nspname AS \"Name\", pg_catalog.pg_get_userbyid(n.nspowner) AS \"Owner\" FROM pg_catalog.pg_namespace n WHERE n.nspname !~ '^pg_' AND n.nspname <> 'information_schema' ORDER BY 1;")))
  (assert (asql.sql:stmt-select-p
           (asql.sql:parse-sql
            "SELECT n.nspname AS \"Schema\", c.relname AS \"Name\", c.relkind AS \"Type\", pg_catalog.pg_get_userbyid(c.relowner) AS \"Owner\" FROM pg_catalog.pg_class c LEFT JOIN pg_catalog.pg_namespace n ON n.oid = c.relnamespace WHERE c.relkind IN ('r','') AND n.nspname <> 'pg_catalog' AND n.nspname !~ '^pg_toast' AND n.nspname <> 'information_schema' AND pg_catalog.pg_table_is_visible(c.oid) ORDER BY 1,2;")))
  (assert (asql.sql:stmt-select-p
           (asql.sql:parse-sql
            "SELECT c.oid, n.nspname, c.relname FROM pg_catalog.pg_class c LEFT JOIN pg_catalog.pg_namespace n ON n.oid = c.relnamespace WHERE c.relname OPERATOR(pg_catalog.~) '^(items)$' COLLATE pg_catalog.default AND pg_catalog.pg_table_is_visible(c.oid) ORDER BY 2, 3;")))

  (princ "PG_REGEX_OPS_OK")
  (terpri))
'''
        out = run_lisp(lisp, dialect="pg")
        self.assertIn("PG_REGEX_OPS_OK", out)

    def test_sqlite_tilde_and_guards_untouched(self):
        lisp = r'''
(progn
  ;; Single-char ~ still tokenizes as :punct "~" with no infix info in sqlite mode
  (let ((toks (asql.sql:tokenize "~0")))
    (assert (eq (asql.sql:token-kind (first toks)) :punct))
    (assert (string= (asql.sql:token-val (first toks)) "~"))
    (assert (eq (asql.sql:token-kind (second toks)) :int))
    (assert (= (asql.sql:token-val (second toks)) 0)))

  ;; ~* still tokenizes as "~" followed by "*" in sqlite mode
  (let ((toks (asql.sql:tokenize "a ~* b")))
    (assert (string= (asql.sql:token-val (second toks)) "~"))
    (assert (string= (asql.sql:token-val (third toks)) "*")))

  ;; SELECT ~0; keeps its exact pre-existing sqlite behavior (not rewritten to regex)
  (let ((ok nil))
    (handler-case (asql.sql:parse-sql "SELECT ~0;")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; !~ fails lexing in sqlite mode
  (let ((ok nil))
    (handler-case (asql.sql:tokenize "a !~ b")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; a ~ b is not an infix regex op in sqlite mode
  (let ((ok nil))
    (handler-case (asql.sql:parse-expr-string "a ~ b")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; OPERATOR(...) is not an infix op in sqlite mode
  (let ((ok nil))
    (handler-case (asql.sql:parse-expr-string "c.relname OPERATOR(pg_catalog.~) '^(items)$'")
      (asql.util:sql-syntax-error () (setq ok t)))
    (assert ok))

  ;; Schema-qualified COLLATE rejected in sqlite mode (42704 no such collation)
  (let ((ok nil))
    (handler-case (asql.sql:parse-expr-string "'x' COLLATE pg_catalog.default")
      (asql.util:sql-runtime-error () (setq ok t)))
    (assert ok))

  (princ "SQLITE_REGEX_UNTOUCHED_OK")
  (terpri))
'''
        out = run_lisp(lisp, dialect="sqlite")
        self.assertIn("SQLITE_REGEX_UNTOUCHED_OK", out)


if __name__ == "__main__":
    unittest.main()
