#!/usr/bin/env python3
"""Wave 46 Slice S221: Parser support for CREATE SCHEMA, OVERLAY(), and NAME casts.

Verifies directly via `arterial eval` (loading package/util/lexer/ast/parser):
  - `CREATE SCHEMA [IF NOT EXISTS] schema_name [AUTHORIZATION role_spec] [schema_element ...]`
    and `CREATE SCHEMA [IF NOT EXISTS] AUTHORIZATION role_spec [schema_element ...]`
    emit `stmt-create-schema` in PostgreSQL mode with inline schema elements
    (CREATE TABLE, PARTITION BY/OF, CREATE INDEX, CREATE VIEW),
    stop cleanly at `;` for subsequent statements, reject GRANT inside CREATE
    SCHEMA with 0A000, reject nested CREATE SCHEMA and invalid modifiers with
    42601, and handle PG17 `foreign_key.sql`-style partition hierarchies.
  - `ASQL_DIALECT=sqlite` (`:sqlite`) rejects `CREATE SCHEMA` with 42601.
  - `OVERLAY(s PLACING rep FROM start [FOR len])` emits
    `(make-func-expr :name "__asql_pg_overlay" :args (s rep start [len]))`
    (3 or 4 args) in PG mode, including all 7 real `strings.sql` statements.
  - `CAST(... AS NAME)`, `...::name`, and `name 'literal'` emit `cast-expr`
    with `:type "NAME"` (matching `normalize-type-name` / `sql-cast-pg`
    convention) in PG mode, including all 9 real `strings.sql` / `subselect.sql`
    NAME-typed expressions.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW46S221Parser(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.arterial = _arterial_bin()
        cls.load_forms = "\n".join(
            f'(load "{p}")'
            for p in (
                os.path.join(cls.repo, "src/package.lisp"),
                os.path.join(cls.repo, "src/util.lisp"),
                os.path.join(cls.repo, "src/sql/lexer.lisp"),
                os.path.join(cls.repo, "src/sql/ast.lisp"),
                os.path.join(cls.repo, "src/sql/parser.lisp"),
            )
        )

    def _eval_lisp(self, expr):
        script = f"{self.load_forms}\n{expr}\n"
        proc = subprocess.run(
            [self.arterial, "eval", script],
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
            text=True,
            timeout=60,
        )
        self.assertEqual(
            proc.returncode,
            0,
            f"arterial eval failed (rc={proc.returncode}):\nstdout={proc.stdout}\nstderr={proc.stderr}",
        )
        return [ln.strip() for ln in proc.stdout.splitlines() if ln.strip()]

    def _run_cases(self, body):
        return self._eval_lisp(body)

    @staticmethod
    def _esc(sql):
        return sql.replace("\\", "\\\\").replace('"', '\\"')

    def _parse_schema(self, sql, dialect=":postgres"):
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let ((s (asql.sql:parse-sql "{self._esc(sql)}")))
        (format t "OK name=~S ine=~S auth=~S elems=~D types=~S~%"
                (asql.sql:stmt-create-schema-name s)
                (asql.sql:stmt-create-schema-if-not-exists s)
                (asql.sql:stmt-create-schema-authorization s)
                (length (asql.sql:stmt-create-schema-elements s))
                (mapcar (lambda (e) (string-downcase (symbol-name (type-of e))))
                        (asql.sql:stmt-create-schema-elements s))))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-runtime-error (e)
      (format t "ERR ~A ~A~%" (asql.util:asql-error-code e) e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)[-1]

    def test_create_schema_forms(self):
        cases = [
            (
                "CREATE SCHEMA s1",
                'OK name="s1" ine=NIL auth=NIL elems=0 types=NIL',
            ),
            (
                "CREATE SCHEMA IF NOT EXISTS s1",
                'OK name="s1" ine=T auth=NIL elems=0 types=NIL',
            ),
            (
                "CREATE SCHEMA s1 AUTHORIZATION alice",
                'OK name="s1" ine=NIL auth="alice" elems=0 types=NIL',
            ),
            (
                "CREATE SCHEMA IF NOT EXISTS s1 AUTHORIZATION alice",
                'OK name="s1" ine=T auth="alice" elems=0 types=NIL',
            ),
            (
                "CREATE SCHEMA AUTHORIZATION alice",
                'OK name=NIL ine=NIL auth="alice" elems=0 types=NIL',
            ),
            (
                "CREATE SCHEMA IF NOT EXISTS AUTHORIZATION current_user",
                'OK name=NIL ine=T auth="current_user" elems=0 types=NIL',
            ),
            (
                'CREATE SCHEMA "authorization"',
                'OK name="authorization" ine=NIL auth=NIL elems=0 types=NIL',
            ),
            (
                "CREATE SCHEMA s_elem "
                "CREATE TABLE t1 (a int PRIMARY KEY) "
                "CREATE INDEX idx1 ON t1 (a) "
                "CREATE VIEW v1 AS SELECT a FROM t1",
                'OK name="s_elem" ine=NIL auth=NIL elems=3 '
                'types=("stmt-create-table" "stmt-create-index" "stmt-create-view")',
            ),
            (
                "CREATE SCHEMA s_part "
                "CREATE TABLE pkey (a int PRIMARY KEY) "
                "CREATE TABLE fk_part (a int) PARTITION BY LIST (a) "
                "CREATE TABLE fk_part_1 PARTITION OF fk_part "
                "(FOREIGN KEY (a) REFERENCES s_part.pkey) FOR VALUES IN (1) "
                "CREATE TABLE fk_part_23 PARTITION OF fk_part "
                "(FOREIGN KEY (a) REFERENCES s_part.pkey) FOR VALUES IN (2, 3) "
                "PARTITION BY LIST (a) "
                "CREATE TABLE fk_part_23_2 PARTITION OF fk_part_23 FOR VALUES IN (2)",
                'OK name="s_part" ine=NIL auth=NIL elems=5 '
                'types=("stmt-create-table" "stmt-create-table" "stmt-create-table" '
                '"stmt-create-table" "stmt-create-table")',
            ),
            (
                "CREATE SCHEMA s_grant GRANT ALL ON t1 TO alice",
                "ERR 0A000",
            ),
            (
                "CREATE SCHEMA s_seq CREATE SEQUENCE seq1",
                'OK name="s_seq" ine=NIL auth=NIL elems=1 types=("stmt-create-sequence")',
            ),
            (
                "CREATE SCHEMA s_nest CREATE SCHEMA s_inner",
                "ERR 42601",
            ),
            (
                "CREATE SCHEMA",
                "ERR 42601",
            ),
            (
                "CREATE SCHEMA IF NOT EXISTS",
                "ERR 42601",
            ),
            (
                "CREATE SCHEMA s_bad DROP TABLE t1",
                "ERR 42601",
            ),
            (
                "CREATE OR REPLACE SCHEMA s1",
                "ERR 42601",
            ),
            (
                "CREATE TEMP SCHEMA s1",
                "ERR 42601",
            ),
            (
                "CREATE UNIQUE SCHEMA s1",
                "ERR 42601",
            ),
        ]
        for sql, expected in cases:
            with self.subTest(sql=sql):
                got = self._parse_schema(sql)
                if expected.startswith("ERR "):
                    self.assertTrue(got.startswith(expected), f"{sql!r}: got {got!r}")
                else:
                    self.assertEqual(got, expected, f"{sql!r}: got {got!r}")

    def test_create_schema_element_details_and_multi_stmt(self):
        lisp = r'''
(let ((asql.util::*sql-dialect* :postgres))
  (asql.sql::with-tokens
      ("CREATE SCHEMA fkpart0
          CREATE TABLE pkey (a int PRIMARY KEY)
          CREATE TABLE fk_part (a int) PARTITION BY LIST (a)
          CREATE TABLE fk_part_1 PARTITION OF fk_part
            (FOREIGN KEY (a) REFERENCES fkpart0.pkey) FOR VALUES IN (1)
          CREATE VIEW v1 AS SELECT a FROM fkpart0.pkey;
        SELECT 1;")
    (let* ((sc (asql.sql::parse-statement))
           (next-tok (asql.sql::token-val (asql.sql::peek)))
           (s2 (progn (asql.sql::skip-semicolons) (asql.sql::parse-statement)))
           (elems (asql.sql:stmt-create-schema-elements sc))
           (t0 (first elems))
           (t1 (second elems))
           (t2 (third elems))
           (v1 (fourth elems)))
      (format t "NEXT=~S SECOND=~S~%" next-tok (string-downcase (symbol-name (type-of s2))))
      (format t "T0 name=~S~%" (asql.sql:stmt-create-table-name t0))
      (format t "T1 name=~S partby=~S~%" (asql.sql:stmt-create-table-name t1)
              (asql.sql:stmt-create-table-partition-by t1))
      (format t "T2 name=~S partof=~S bound=~S~%" (asql.sql:stmt-create-table-name t2)
              (asql.sql:stmt-create-table-partition-of t2)
              (asql.sql:stmt-create-table-partition-bound t2))
      (format t "V1 name=~S q=~S~%" (asql.sql:stmt-create-view-name v1)
              (asql.sql:stmt-create-view-query-text v1)))))
'''
        lines = self._eval_lisp(lisp)
        self.assertEqual(lines[0], 'NEXT=";" SECOND="stmt-select"')
        self.assertEqual(lines[1], 'T0 name="pkey"')
        self.assertIn('T1 name="fk_part" partby=(:STRATEGY :LIST', lines[2])
        self.assertIn('T2 name="fk_part_1" partof="fk_part" bound=(:KIND :IN :VALUES (1))', lines[3])
        self.assertEqual(lines[4], 'V1 name="v1" q="SELECT a FROM fkpart0.pkey"')

    def test_create_schema_rejected_in_sqlite_dialect(self):
        got = self._parse_schema("CREATE SCHEMA s1", dialect=":sqlite")
        self.assertTrue(got.startswith("ERR 42601"), f"expected 42601 in sqlite, got {got!r}")

    def test_overlay_and_name_cast_shapes(self):
        lisp = r'''
(let ((asql.util::*sql-dialect* :postgres))
  (flet ((first-expr (sql)
           (asql.sql:select-item-expr
            (first (asql.sql:stmt-select-columns (asql.sql:parse-sql sql))))))
    (dolist (sql (list
                  "SELECT OVERLAY('abcdef' PLACING '45' FROM 4) AS \"abc45f\""
                  "SELECT OVERLAY('yabadoo' PLACING 'daba' FROM 5) AS \"yabadaba\""
                  "SELECT OVERLAY('yabadoo' PLACING 'daba' FROM 5 FOR 0) AS \"yabadabadoo\""
                  "SELECT OVERLAY('babosa' PLACING 'ubb' FROM 2 FOR 4) AS \"bubba\""
                  "SELECT encode(overlay(E'Th\\000omas'::bytea placing E'Th\\001omas'::bytea from 2),'escape')"
                  "SELECT encode(overlay(E'Th\\000omas'::bytea placing E'\\002\\003'::bytea from 8),'escape')"
                  "SELECT encode(overlay(E'Th\\000omas'::bytea placing E'\\002\\003'::bytea from 5 for 3),'escape')"))
      (let* ((e (first-expr sql))
             (ov (if (string= (asql.sql:func-expr-name e) "encode")
                     (first (asql.sql:func-expr-args e))
                     e)))
        (format t "OV name=~S argc=~D~%"
                (asql.sql:func-expr-name ov)
                (length (asql.sql:func-expr-args ov)))))
    (dolist (sql (list
                  "SELECT CAST(name 'namefield' AS text) AS \"text(name)\""
                  "SELECT CAST(name 'namefield' AS char(10)) AS \"char(name)\""
                  "SELECT CAST(name 'namefield' AS varchar) AS \"varchar(name)\""
                  "SELECT CAST('abc' AS name)"
                  "SELECT 'abc'::name"
                  "SELECT 'abc'::name LIKE '_b_' AS \"true\""
                  "SELECT 'abc'::name NOT LIKE '_b_' AS \"false\""
                  "SELECT 'ABC'::name ILIKE '_b_' AS \"true\""
                  "SELECT 'ABC'::name NOT ILIKE '_b_' AS \"false\""))
      (let ((e (first-expr sql)))
        (cond
          ((asql.sql:cast-expr-p e)
           (if (asql.sql:cast-expr-p (asql.sql:cast-expr-arg e))
               (format t "CAST outer=~S inner=~S val=~S~%"
                       (asql.sql:cast-expr-type e)
                       (asql.sql:cast-expr-type (asql.sql:cast-expr-arg e))
                       (asql.sql:lit-expr-value (asql.sql:cast-expr-arg (asql.sql:cast-expr-arg e))))
               (format t "CAST type=~S val=~S~%"
                       (asql.sql:cast-expr-type e)
                       (asql.sql:lit-expr-value (asql.sql:cast-expr-arg e)))))
          ((asql.sql:like-expr-p e)
           (let ((a (asql.sql:like-expr-arg e)))
             (format t "LIKE type=~S not=~S ilike=~S~%"
                     (asql.sql:cast-expr-type a)
                     (asql.sql:like-expr-not-p e)
                     (asql.sql:like-expr-ilike-p e)))))))))
'''
        lines = self._eval_lisp(lisp)
        self.assertEqual(
            lines,
            [
                'OV name="__asql_pg_overlay" argc=3',
                'OV name="__asql_pg_overlay" argc=3',
                'OV name="__asql_pg_overlay" argc=4',
                'OV name="__asql_pg_overlay" argc=4',
                'OV name="__asql_pg_overlay" argc=3',
                'OV name="__asql_pg_overlay" argc=3',
                'OV name="__asql_pg_overlay" argc=4',
                'CAST outer="TEXT" inner="NAME" val="namefield"',
                'CAST outer="CHAR(10)" inner="NAME" val="namefield"',
                'CAST outer="VARCHAR" inner="NAME" val="namefield"',
                'CAST type="NAME" val="abc"',
                'CAST type="NAME" val="abc"',
                'LIKE type="NAME" not=NIL ilike=NIL',
                'LIKE type="NAME" not=T ilike=NIL',
                'LIKE type="NAME" not=NIL ilike=T',
                'LIKE type="NAME" not=T ilike=T',
            ],
        )

    def test_overlay_sqlite_parity_not_rewritten(self):
        lisp = r'''
(let ((asql.util::*sql-dialect* :sqlite))
  (handler-case
      (let* ((s (asql.sql:parse-sql "SELECT OVERLAY('abcdef' PLACING '45' FROM 4)"))
             (e (asql.sql:select-item-expr (first (asql.sql:stmt-select-columns s)))))
        (format t "OK ~S~%" (asql.sql:func-expr-name e)))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        got = self._eval_lisp(lisp)[-1]
        self.assertTrue(got.startswith("ERR 42601"), f"expected 42601 in sqlite, got {got!r}")


if __name__ == "__main__":
    unittest.main()
