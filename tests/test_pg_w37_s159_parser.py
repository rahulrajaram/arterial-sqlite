#!/usr/bin/env python3
"""Wave 37 Slice S159: AST + Parser EXPLAIN options and jsonb subscript helper.

Verifies directly via `arterial eval` (loading package/util/lexer/ast/parser):
  - PG dialect parses `EXPLAIN (opt [val], ...) <stmt>` into `stmt-explain`
    with `stmt-explain-options` holding `(name . val)` pairs (VAL is NIL for
    bare options).
  - Plain `EXPLAIN <stmt>` and `EXPLAIN QUERY PLAN <stmt>` keep OPTIONS=NIL.
  - PG `EXPLAIN` syntax checks (missing inner stmt, nested EXPLAIN, trailing
    statement) remain enforced.
  - SQLite dialect rejects `EXPLAIN (costs off) SELECT 1` with 42601.
  - PG `UPDATE t SET j['k'] = rhs` rewrites to 3-arg
    `__asql_pg_jsonb_sub_set(target, __asql_pg_array_lit(key), rhs)` instead
    of 5-arg `jsonb_set_lax`.
  - Nested JSONB subscript assignments produce nested 3-arg
    `__asql_pg_jsonb_sub_set` calls.
  - Integer-only / column-expr subscripts without a text key stay at 0A000 so
    array subscripts are not misrouted.
  - JSONB slices still raise 42804.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW37S159Parser(unittest.TestCase):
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

    def _explain_summary(self, sql, dialect=":postgres"):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let ((s (asql.sql:parse-sql "{escaped}")))
        (format t "OK qp=~A inner=~A opts=~S~%"
                (asql.sql::stmt-explain-query-plan s)
                (string-downcase (symbol-name (type-of (asql.sql::stmt-explain-inner s))))
                (asql.sql::stmt-explain-options s)))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-runtime-error (e)
      (format t "ERR ~A ~A~%" (asql.util:asql-error-code e) e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def _update_set_summary(self, sql, dialect=":postgres"):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let* ((s (asql.sql:parse-sql "{escaped}"))
             (pair (first (asql.sql::stmt-update-sets s)))
             (expr (cdr pair)))
        (labels ((describe-fn (e)
                   (if (asql.sql:func-expr-p e)
                       (format nil "(~A/~D~{{ ~A~}})"
                               (asql.sql:func-expr-name e)
                               (length (asql.sql:func-expr-args e))
                               (mapcar #'describe-fn (asql.sql:func-expr-args e)))
                       (string-downcase (symbol-name (type-of e))))))
          (format t "OK col=~A expr=~A~%" (car pair) (describe-fn expr))))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-runtime-error (e)
      (format t "ERR ~A ~A~%" (asql.util:asql-error-code e) e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def test_pg_explain_options_ast(self):
        self.assertEqual(
            self._explain_summary("EXPLAIN (analyze, costs off, format json) SELECT 1"),
            'OK qp=NIL inner=stmt-select opts=(("analyze") ("costs" . "off") ("format" . "json"))',
        )
        self.assertEqual(
            self._explain_summary("EXPLAIN (COSTS FALSE, VERBOSE ON) SELECT 1"),
            'OK qp=NIL inner=stmt-select opts=(("costs" . "false") ("verbose" . "on"))',
        )
        self.assertEqual(
            self._explain_summary("EXPLAIN () SELECT 1"),
            "OK qp=NIL inner=stmt-select opts=NIL",
        )
        self.assertEqual(
            self._explain_summary("EXPLAIN SELECT 1"),
            "OK qp=NIL inner=stmt-select opts=NIL",
        )

    def test_pg_explain_options_syntax_errors(self):
        for sql in (
            "EXPLAIN (analyze)",
            "EXPLAIN (analyze) ;",
            "EXPLAIN (analyze) EXPLAIN SELECT 1",
            "EXPLAIN (analyze) SELECT 1 SELECT 2",
        ):
            res = self._explain_summary(sql)
            self.assertTrue(res.startswith("ERR 42601"), f"sql={sql} got={res}")

    def test_sqlite_explain_unchanged(self):
        self.assertEqual(
            self._explain_summary("EXPLAIN QUERY PLAN SELECT 1", dialect=":sqlite"),
            "OK qp=T inner=stmt-select opts=NIL",
        )
        res = self._explain_summary("EXPLAIN (costs off) SELECT 1", dialect=":sqlite")
        self.assertTrue(res.startswith("ERR 42601"), f"got={res}")

    def test_pg_jsonb_subscript_routes_to_3arg_helper(self):
        self.assertEqual(
            self._update_set_summary("UPDATE t SET j['k'] = '1'"),
            "OK col=j expr=(__asql_pg_jsonb_sub_set/3 (coalesce/2 col-expr cast-expr) (__asql_pg_array_lit/1 lit-expr) lit-expr)",
        )
        nested = self._update_set_summary("UPDATE t SET j['a'][0] = '1'")
        self.assertIn("__asql_pg_jsonb_sub_set/3", nested)
        self.assertNotIn("jsonb_set_lax", nested)
        self.assertEqual(nested.count("__asql_pg_jsonb_sub_set/3"), 2)

    def test_pg_jsonb_subscript_guards_preserved(self):
        for sql in (
            "UPDATE t SET arr[0] = '1'",
            "UPDATE t SET arr[5] = '1'",
            "UPDATE t SET arr[-4] = '1'",
            "UPDATE t SET arr[id] = '1'",
        ):
            res = self._update_set_summary(sql)
            self.assertTrue(res.startswith("ERR 0A000"), f"sql={sql} got={res}")

        res_slice = self._update_set_summary("UPDATE t SET j['a':'b'] = '1'")
        self.assertTrue(res_slice.startswith("ERR 42804"), f"got={res_slice}")


if __name__ == "__main__":
    unittest.main()
