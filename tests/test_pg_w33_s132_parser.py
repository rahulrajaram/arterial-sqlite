#!/usr/bin/env python3
"""Wave 33 Slice S132: Parser Precedence & UPDATE SET Qualifier.

Verifies directly via `arterial eval` (loading only package/util/lexer/ast/parser):
  - In PostgreSQL mode, `||` has lower precedence than `%`, `*`, `/`, `+`, `-`
    so `'AAA' || 5 % 10` parses as `(:concat "AAA" (:mod 5 10))`, while SQLite
    mode preserves `(:mod (:concat "AAA" 5) 10)`.
  - In PostgreSQL mode, `||` still binds tighter than comparison operators
    (`'a' || 'b' = 'ab'`) and remains left-associative.
  - In PostgreSQL mode, qualified target columns in `UPDATE ... SET t.b = ...`
    and `ON CONFLICT ... DO UPDATE SET t.b = ...` raise SQLSTATE 42703
    (`column "t" of relation "update_test" does not exist`) instead of
    silently discarding the qualifier.
  - Unqualified `UPDATE update_test t SET b = t.b + 10 WHERE t.a = 10` still
    parses cleanly in PostgreSQL mode, and SQLite mode preserves its existing
    acceptance of `SET t.b = ...`.
  - `INSERT INTO foo AS bar DEFAULT VALUES RETURNING *` remains cleanly gated
    with 0A000 in PostgreSQL mode.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW33S132Parser(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.arterial = _arterial_bin()
        cls.load_forms = "\n".join(
            f'(load "{os.path.join(cls.repo, rel)}")'
            for rel in (
                "src/package.lisp",
                "src/util.lisp",
                "src/sql/lexer.lisp",
                "src/sql/ast.lisp",
                "src/sql/parser.lisp",
            )
        )

    def _eval_lisp(self, expr):
        script = f"{self.load_forms}\n{expr}\n"
        proc = subprocess.run(
            [self.arterial, "eval", script],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=30,
        )
        self.assertEqual(
            proc.returncode,
            0,
            f"arterial eval failed (rc={proc.returncode}):\nstdout={proc.stdout}\nstderr={proc.stderr}",
        )
        lines = [ln.strip() for ln in proc.stdout.splitlines() if ln.strip()]
        return lines[-1] if lines else ""

    def _parse_expr_shape(self, sql, dialect=":postgres"):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(labels ((shape (e)
           (cond
             ((asql.sql:binary-expr-p e)
              (format nil "(~A ~A ~A)"
                      (string-downcase (symbol-name (asql.sql:binary-expr-op e)))
                      (shape (asql.sql:binary-expr-left e))
                      (shape (asql.sql:binary-expr-right e))))
             ((asql.sql:lit-expr-p e)
              (let ((v (asql.sql:lit-expr-value e)))
                (if (stringp v) (format nil "'~A'" v) (format nil "~A" v))))
             (t (format nil "~A" (type-of e))))))
  (let ((asql.util::*sql-dialect* {dialect}))
    (let* ((s (asql.sql:parse-sql "{escaped}"))
           (col (first (asql.sql:stmt-select-columns s))))
      (format t "EXPR ~A~%" (shape (asql.sql:select-item-expr col))))))
'''
        return self._eval_lisp(lisp)

    def _parse_stmt_probe(self, sql, dialect=":postgres"):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let ((s (asql.sql:parse-sql "{escaped}")))
        (format t "OK ~A~%" (string-downcase (symbol-name (type-of s)))))
    (asql.util::sql-runtime-error (e)
      (format t "ERR ~A ~A~%" (asql.util::asql-error-code e) e))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def test_pg_concat_lower_precedence_than_mod_and_add(self):
        self.assertEqual(
            self._parse_expr_shape("SELECT 'AAA' || 5 % 10", ":postgres"),
            "EXPR (concat 'AAA' (mod 5 10))",
        )
        self.assertEqual(
            self._parse_expr_shape("SELECT 'AAA' || 1 + 2", ":postgres"),
            "EXPR (concat 'AAA' (add 1 2))",
        )
        self.assertEqual(
            self._parse_expr_shape("SELECT 'AAA' || 2 * 3", ":postgres"),
            "EXPR (concat 'AAA' (mul 2 3))",
        )
        self.assertEqual(
            self._parse_expr_shape("SELECT 'a' || 'b' = 'ab'", ":postgres"),
            "EXPR (eq (concat 'a' 'b') 'ab')",
        )
        self.assertEqual(
            self._parse_expr_shape("SELECT 'a' || 'b' || 'c'", ":postgres"),
            "EXPR (concat (concat 'a' 'b') 'c')",
        )

    def test_sqlite_concat_precedence_preserved(self):
        self.assertEqual(
            self._parse_expr_shape("SELECT 'AAA' || 5 % 10", ":sqlite"),
            "EXPR (mod (concat 'AAA' 5) 10)",
        )
        self.assertEqual(
            self._parse_expr_shape("SELECT 'AAA' || 1 + 2", ":sqlite"),
            "EXPR (add (concat 'AAA' 1) 2)",
        )

    def test_pg_update_set_rejects_qualified_target_column(self):
        out = self._parse_stmt_probe(
            "UPDATE update_test t SET t.b = t.b + 10 WHERE t.a = 10",
            ":postgres",
        )
        self.assertTrue(
            out.startswith("ERR 42703") and 'column "t" of relation "update_test" does not exist' in out,
            f"unexpected output: {out!r}",
        )

        out_self = self._parse_stmt_probe(
            "UPDATE update_test SET update_test.b = 1",
            ":postgres",
        )
        self.assertTrue(
            out_self.startswith("ERR 42703")
            and 'column "update_test" of relation "update_test" does not exist' in out_self,
            f"unexpected output: {out_self!r}",
        )

        out_upsert = self._parse_stmt_probe(
            "INSERT INTO update_test (a) VALUES (1) ON CONFLICT (a) DO UPDATE SET t.b = 2",
            ":postgres",
        )
        self.assertTrue(
            out_upsert.startswith("ERR 42703")
            and 'column "t" of relation "update_test" does not exist' in out_upsert,
            f"unexpected output: {out_upsert!r}",
        )

        self.assertEqual(
            self._parse_stmt_probe(
                "UPDATE update_test t SET b = t.b + 10 WHERE t.a = 10",
                ":postgres",
            ),
            "OK stmt-update",
        )

        self.assertEqual(
            self._parse_stmt_probe(
                "UPDATE update_test t SET t.b = t.b + 10 WHERE t.a = 10",
                ":sqlite",
            ),
            "OK stmt-update",
        )

    def test_insert_into_as_alias_remains_gated(self):
        out = self._parse_stmt_probe(
            "INSERT INTO foo AS bar DEFAULT VALUES RETURNING *",
            ":postgres",
        )
        self.assertTrue(
            out.startswith("ERR 0A000") and "INSERT INTO ... AS" in out,
            f"unexpected output: {out!r}",
        )


if __name__ == "__main__":
    unittest.main()
