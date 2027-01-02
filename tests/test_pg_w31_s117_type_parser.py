#!/usr/bin/env python3
"""Wave 31 Slice S117: AST + Parser for PostgreSQL composite types.

Verifies `stmt-create-type` and `stmt-drop-type` parsing directly via
`arterial eval` (loading only package/util/lexer/ast/parser), including:
  - CREATE [TEMP|TEMPORARY] TYPE [IF NOT EXISTS] [schema.]name AS (col type [, ...])
  - Empty composite types and attribute COLLATE / array types
  - Non-composite CREATE TYPE variants (ENUM, RANGE, shell, base, OR REPLACE) -> 0A000
  - DROP TYPE [IF EXISTS] [schema.]name [, ...] [CASCADE | RESTRICT]
  - SQLite dialect parity (CREATE TYPE / DROP TYPE rejected with syntax error)
  - Compound VALUES ... ORDER BY in PG mode vs SQLite mode
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW31S117TypeParser(unittest.TestCase):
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

    def _parse_probe(self, sql, dialect=":postgres"):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let ((s (asql.sql:parse-sql "{escaped}")))
        (cond
          ((asql.sql:stmt-create-type-p s)
           (format t "OK create-type name=~A temp=~A ine=~A kind=~A nodep=~A fields=~{{~A~^|~}}~%"
                   (asql.sql:stmt-create-type-name s)
                   (if (asql.sql:stmt-create-type-temp s) "t" "f")
                   (if (asql.sql:stmt-create-type-if-not-exists s) "t" "f")
                   (string-downcase (symbol-name (asql.sql:stmt-create-type-kind s)))
                   (if (asql.sql:stmt-node-p s) "t" "f")
                   (mapcar (lambda (p) (format nil "~A:~A" (car p) (cdr p)))
                           (asql.sql:stmt-create-type-fields s))))
          ((asql.sql:stmt-drop-type-p s)
           (format t "OK drop-type ie=~A cascade=~A nodep=~A names=~{{~A~^,~}}~%"
                   (if (asql.sql:stmt-drop-type-if-exists s) "t" "f")
                   (if (asql.sql:stmt-drop-type-cascade s) "t" "f")
                   (if (asql.sql:stmt-node-p s) "t" "f")
                   (asql.sql:stmt-drop-type-names s)))
          ((asql.sql:stmt-setop-p s)
           (format t "OK setop op=~A ob=~A~%"
                   (string-downcase (symbol-name (asql.sql:stmt-setop-op s)))
                   (if (asql.sql:stmt-setop-order-by s) "t" "f")))
          (t
           (format t "OK other=~A~%" (type-of s)))))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def test_create_type_basic(self):
        out = self._parse_probe("CREATE TYPE mytype AS (a int, b text, c numeric(10,2))")
        self.assertEqual(
            out,
            "OK create-type name=mytype temp=f ine=f kind=composite nodep=t fields=a:int|b:text|c:numeric(10,2)",
        )

    def test_create_temp_type_if_not_exists_schema_qualified(self):
        out = self._parse_probe(
            "CREATE TEMP TYPE IF NOT EXISTS myschema.addr AS (street text, zip integer)"
        )
        self.assertEqual(
            out,
            "OK create-type name=myschema.addr temp=t ine=t kind=composite nodep=t fields=street:text|zip:integer",
        )

    def test_create_temporary_empty_type(self):
        out = self._parse_probe("CREATE TEMPORARY TYPE empty_t AS ()")
        self.assertEqual(
            out,
            "OK create-type name=empty_t temp=t ine=f kind=composite nodep=t fields=",
        )

    def test_create_type_collate_and_array(self):
        out = self._parse_probe('CREATE TYPE col_t AS (name text COLLATE "default", vals integer[])')
        self.assertEqual(
            out,
            "OK create-type name=col_t temp=f ine=f kind=composite nodep=t fields=name:text|vals:integer[]",
        )

    def test_create_type_unsupported_variants(self):
        for sql in (
            "CREATE TYPE mood AS ENUM ('sad', 'ok', 'happy')",
            "CREATE TYPE floatrange AS RANGE (subtype = float8)",
            "CREATE TYPE shell_t",
            "CREATE TYPE base_t (input = f_in, output = f_out)",
            "CREATE OR REPLACE TYPE rep_t AS (a int)",
        ):
            with self.subTest(sql=sql):
                out = self._parse_probe(sql)
                self.assertTrue(out.startswith("ERR 0A000 "), f"expected 0A000 for {sql!r}, got {out!r}")

    def test_drop_type_variants(self):
        self.assertEqual(
            self._parse_probe("DROP TYPE mytype"),
            "OK drop-type ie=f cascade=f nodep=t names=mytype",
        )
        self.assertEqual(
            self._parse_probe("DROP TYPE IF EXISTS s1.t1, t2 CASCADE"),
            "OK drop-type ie=t cascade=t nodep=t names=s1.t1,t2",
        )
        self.assertEqual(
            self._parse_probe("DROP TYPE t1, t2 RESTRICT"),
            "OK drop-type ie=f cascade=f nodep=t names=t1,t2",
        )

    def test_sqlite_dialect_rejects_create_and_drop_type(self):
        for sql in (
            "CREATE TYPE mytype AS (a int)",
            "DROP TYPE mytype",
        ):
            with self.subTest(sql=sql):
                out = self._parse_probe(sql, dialect=":sqlite")
                self.assertTrue(out.startswith("ERR 42601 "), f"expected 42601 in sqlite mode for {sql!r}, got {out!r}")

    def test_compound_values_order_by(self):
        out_pg = self._parse_probe("SELECT 1 UNION VALUES (2) ORDER BY 1", dialect=":postgres")
        self.assertEqual(out_pg, "OK setop op=union ob=t")

        out_sq = self._parse_probe("SELECT 1 UNION VALUES (2) ORDER BY 1", dialect=":sqlite")
        self.assertTrue(out_sq.startswith("ERR 42601 "), f"expected 42601 in sqlite mode, got {out_sq!r}")

        for d in (":postgres", ":sqlite"):
            out_standalone = self._parse_probe("VALUES (1), (2) ORDER BY 1", dialect=d)
            self.assertTrue(
                out_standalone.startswith("ERR 42601 "),
                f"expected 42601 for standalone VALUES ORDER BY in {d}, got {out_standalone!r}",
            )


if __name__ == "__main__":
    unittest.main()
