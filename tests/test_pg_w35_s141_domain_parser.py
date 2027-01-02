#!/usr/bin/env python3
"""Wave 35 Slice S141: AST + Parser CREATE/DROP DOMAIN & PR #38 SET Qualifier.

Verifies directly via `arterial eval` (loading only package/util/lexer/ast/parser):
  - `stmt-create-domain` and `stmt-drop-domain` AST nodes, `stmt-node-p`
    predicates, and `asql.sql` exports.
  - PG dialect parses `CREATE [TEMP|TEMPORARY] DOMAIN [schema.]name [AS]
    base_type [DEFAULT expr] [NOT NULL | NULL | [CONSTRAINT cname] CHECK (expr)]*`
    including `int[]`, `int[][]`, `int NOT NULL`, and composite field access
    `j_unordered_pair CHECK((value).x <= (value).y)`.
  - PG dialect parses `DROP DOMAIN [IF EXISTS] [schema.]name [, ...] [CASCADE | RESTRICT]`.
  - SQLite dialect rejects CREATE DOMAIN and DROP DOMAIN with SQLSTATE 42601.
  - PR #38 fix: PG dialect rejects qualified JSONB subscript targets like
    `UPDATE update_test t SET t.doc['k'] = '1'` with SQLSTATE 42703, while
    unqualified `UPDATE update_test t SET doc['k'] = '1'` still parses.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW35S141DomainParser(unittest.TestCase):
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

    def _parse_stmt_probe(self, sql, dialect=":postgres"):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let ((s (asql.sql:parse-sql "{escaped}")))
        (format t "OK ~A ~A~%"
                (string-downcase (symbol-name (type-of s)))
                (if (asql.sql:stmt-node-p s) "STMT" "NO")))
    (asql.util::sql-runtime-error (e)
      (format t "ERR ~A ~A~%" (asql.util::asql-error-code e) e))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def _create_domain_summary(self, sql):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* :postgres))
  (let ((s (asql.sql:parse-sql "{escaped}")))
    (format t "DOM name=~A base=~A temp=~A nn=~A def=~A dtxt=~A nchk=~D stmt=~A~%"
            (asql.sql:stmt-create-domain-name s)
            (asql.sql:stmt-create-domain-base-type s)
            (if (asql.sql:stmt-create-domain-temp s) "T" "NIL")
            (if (asql.sql:stmt-create-domain-not-null s) "T" "NIL")
            (if (asql.sql:stmt-create-domain-default s) "YES" "NO")
            (or (asql.sql:stmt-create-domain-default-text s) "NIL")
            (length (asql.sql:stmt-create-domain-checks s))
            (if (and (asql.sql:stmt-create-domain-p s) (asql.sql:stmt-node-p s)) "T" "NIL"))))
'''
        return self._eval_lisp(lisp)

    def _drop_domain_summary(self, sql):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* :postgres))
  (let ((s (asql.sql:parse-sql "{escaped}")))
    (format t "DROP names=~{{~A~^,~}} ie=~A casc=~A stmt=~A~%"
            (asql.sql:stmt-drop-domain-names s)
            (if (asql.sql:stmt-drop-domain-if-exists s) "T" "NIL")
            (if (asql.sql:stmt-drop-domain-cascade s) "T" "NIL")
            (if (and (asql.sql:stmt-drop-domain-p s) (asql.sql:stmt-node-p s)) "T" "NIL"))))
'''
        return self._eval_lisp(lisp)

    def test_pg_create_domain_json_variants(self):
        self.assertEqual(
            self._create_domain_summary("CREATE DOMAIN js_int_not_null AS int NOT NULL"),
            "DOM name=js_int_not_null base=int temp=NIL nn=T def=NO dtxt=NIL nchk=0 stmt=T",
        )
        self.assertEqual(
            self._create_domain_summary(
                "CREATE DOMAIN js_int_array_1d AS int[] CHECK(array_length(VALUE, 1) = 3)"
            ),
            "DOM name=js_int_array_1d base=int[] temp=NIL nn=NIL def=NO dtxt=NIL nchk=1 stmt=T",
        )
        self.assertEqual(
            self._create_domain_summary(
                "CREATE DOMAIN js_int_array_2d AS int[][] CHECK(array_length(VALUE, 2) = 3)"
            ),
            "DOM name=js_int_array_2d base=int[][] temp=NIL nn=NIL def=NO dtxt=NIL nchk=1 stmt=T",
        )
        self.assertEqual(
            self._create_domain_summary(
                "create domain j_ordered_pair as j_unordered_pair check((value).x <= (value).y)"
            ),
            "DOM name=j_ordered_pair base=j_unordered_pair temp=NIL nn=NIL def=NO dtxt=NIL nchk=1 stmt=T",
        )

    def test_pg_create_domain_full_clauses(self):
        self.assertEqual(
            self._create_domain_summary(
                "CREATE TEMP DOMAIN s.d int DEFAULT 42 NOT NULL CONSTRAINT c1 CHECK (VALUE > 0) CHECK (VALUE < 100)"
            ),
            "DOM name=s.d base=int temp=T nn=T def=YES dtxt=42 nchk=2 stmt=T",
        )
        self.assertEqual(
            self._create_domain_summary("CREATE TEMPORARY DOMAIN d_null AS text NULL"),
            "DOM name=d_null base=text temp=T nn=NIL def=NO dtxt=NIL nchk=0 stmt=T",
        )
        self.assertEqual(
            self._create_domain_summary(
                "CREATE DOMAIN d_cname AS int CONSTRAINT nn_c NOT NULL"
            ),
            "DOM name=d_cname base=int temp=NIL nn=T def=NO dtxt=NIL nchk=0 stmt=T",
        )

    def test_pg_drop_domain_variants(self):
        self.assertEqual(
            self._drop_domain_summary("DROP DOMAIN d1"),
            "DROP names=d1 ie=NIL casc=NIL stmt=T",
        )
        self.assertEqual(
            self._drop_domain_summary("DROP DOMAIN IF EXISTS s.d1, d2 CASCADE"),
            "DROP names=s.d1,d2 ie=T casc=T stmt=T",
        )
        self.assertEqual(
            self._drop_domain_summary("DROP DOMAIN d1 RESTRICT"),
            "DROP names=d1 ie=NIL casc=NIL stmt=T",
        )

    def test_sqlite_rejects_domain_ddl(self):
        out_c = self._parse_stmt_probe("CREATE DOMAIN d AS int", ":sqlite")
        self.assertTrue(out_c.startswith("ERR 42601"), f"unexpected: {out_c!r}")
        out_d = self._parse_stmt_probe("DROP DOMAIN d", ":sqlite")
        self.assertTrue(out_d.startswith("ERR 42601"), f"unexpected: {out_d!r}")

    def test_pg_update_set_rejects_qualified_jsonb_subscript(self):
        out = self._parse_stmt_probe(
            "UPDATE update_test t SET t.doc['k'] = '1'",
            ":postgres",
        )
        self.assertTrue(
            out.startswith("ERR 42703")
            and 'column "t" of relation "update_test" does not exist' in out,
            f"unexpected: {out!r}",
        )
        out_ok = self._parse_stmt_probe(
            "UPDATE update_test t SET doc['k'] = '1'",
            ":postgres",
        )
        self.assertEqual(out_ok, "OK stmt-update STMT")


if __name__ == "__main__":
    unittest.main()
