#!/usr/bin/env python3
"""Wave 36 Slice S152: Parser `(json(b)_each[_text](x)).key` lowering & guards.

Verifies directly via `arterial eval` (loading package/util/lexer/ast/parser):
  - PG dialect lowers `(jsonb_each(j)).key` and `(jsonb_each_text(j)).key` in
    SELECT lists to `jsonb_object_keys(j)` with default column alias `key`.
  - PG dialect lowers `(json_each(j)).key` and `(json_each_text(j)).key` in
    SELECT lists to `json_object_keys(j)` with default column alias `key`.
  - Explicit aliases (`AS k`) win, and larger expressions (`|| '_x'`) do not
    inherit the `key` default alias.
  - Non-`key` fields (`.value`, `.*`), non-`each` composite calls, and
    non-SELECT-list contexts (`WHERE ...`) still raise 0A000.
  - SQLite dialect rejects `(jsonb_each(j)).key` with 42601.
  - CTE SEARCH/CYCLE continues to raise 0A000 pending Wave 37 AST/executor wiring.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW36S152Parser(unittest.TestCase):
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

    def _select_item_summary(self, sql, dialect=":postgres"):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let* ((s (asql.sql:parse-sql "{escaped}"))
             (it (first (asql.sql:stmt-select-columns s)))
             (e (asql.sql:select-item-expr it))
             (al (asql.sql:select-item-alias it)))
        (format t "ITEM kind=~A name=~A alias=~A~%"
                (string-downcase (symbol-name (type-of e)))
                (if (asql.sql:func-expr-p e) (asql.sql:func-expr-name e) "-")
                (or al "NIL")))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def _parse_stmt_probe(self, sql, dialect=":postgres"):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let ((s (asql.sql:parse-sql "{escaped}")))
        (format t "OK ~A~%" (string-downcase (symbol-name (type-of s)))))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def test_pg_jsonb_each_key_lowering(self):
        self.assertEqual(
            self._select_item_summary("SELECT (jsonb_each(j)).key FROM testjsonb"),
            "ITEM kind=func-expr name=jsonb_object_keys alias=key",
        )
        self.assertEqual(
            self._select_item_summary("SELECT (jsonb_each_text(j)).key FROM testjsonb"),
            "ITEM kind=func-expr name=jsonb_object_keys alias=key",
        )
        self.assertEqual(
            self._select_item_summary("SELECT (json_each(j)).key FROM testjson"),
            "ITEM kind=func-expr name=json_object_keys alias=key",
        )
        self.assertEqual(
            self._select_item_summary("SELECT (json_each_text(j)).key FROM testjson"),
            "ITEM kind=func-expr name=json_object_keys alias=key",
        )
        self.assertEqual(
            self._select_item_summary("SELECT (pg_catalog.jsonb_each(j)).key FROM testjsonb"),
            "ITEM kind=func-expr name=jsonb_object_keys alias=key",
        )

    def test_pg_jsonb_each_key_aliases_and_nesting(self):
        self.assertEqual(
            self._select_item_summary("SELECT (jsonb_each(j)).key AS k FROM testjsonb"),
            "ITEM kind=func-expr name=jsonb_object_keys alias=k",
        )
        self.assertEqual(
            self._select_item_summary("SELECT (jsonb_each(j)).key || '_x' FROM testjsonb"),
            "ITEM kind=binary-expr name=- alias=NIL",
        )
        self.assertEqual(
            self._parse_stmt_probe(
                "SELECT count(*) FROM (SELECT (jsonb_each(j)).key FROM testjsonb) AS wow"
            ),
            "OK stmt-select",
        )
        self.assertEqual(
            self._parse_stmt_probe(
                "SELECT key, count(*) FROM (SELECT (jsonb_each(j)).key FROM testjsonb) AS wow GROUP BY key ORDER BY count DESC, key"
            ),
            "OK stmt-select",
        )

    def test_pg_other_composite_field_access_still_unsupported(self):
        for sql in (
            "SELECT (jsonb_each(j)).value FROM testjsonb",
            "SELECT (jsonb_each(j)).* FROM testjsonb",
            "SELECT (jsonb_populate_record(NULL::jsbrec, js)).* FROM jsbpoptest",
            "SELECT j FROM testjsonb WHERE (jsonb_each(j)).key = 'a'",
        ):
            res = self._parse_stmt_probe(sql)
            self.assertTrue(res.startswith("ERR 0A000"), f"sql={sql} got={res}")

    def test_sqlite_dialect_unchanged(self):
        res = self._parse_stmt_probe(
            "SELECT (jsonb_each(j)).key FROM testjsonb", dialect=":sqlite"
        )
        self.assertTrue(res.startswith("ERR 42601"), f"got={res}")

    def test_pg_cte_search_cycle_still_0a000(self):
        for sql in (
            "WITH RECURSIVE t AS (SELECT 1 AS x UNION ALL SELECT x+1 FROM t) SEARCH DEPTH FIRST BY x SET y SELECT * FROM t LIMIT 5",
            "WITH RECURSIVE t AS (SELECT 0 AS x UNION ALL SELECT (x+1)%10 FROM t) CYCLE x SET is_cycle USING path SELECT * FROM t",
        ):
            res = self._parse_stmt_probe(sql)
            self.assertTrue(res.startswith("ERR 0A000"), f"sql={sql} got={res}")


if __name__ == "__main__":
    unittest.main()
