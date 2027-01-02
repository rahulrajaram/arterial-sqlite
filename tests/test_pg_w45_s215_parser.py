#!/usr/bin/env python3
"""Wave 45 Slice S215: Parser support for INHERITS, ONLY in FROM, and && overlap.

Verifies directly via `arterial eval` (loading package/util/lexer/ast/parser):
  - `CREATE TABLE ... INHERITS (p1 [, p2 ...])` in PostgreSQL mode populates
    `stmt-create-table-inherits` (including schema-qualified names and empty
    column lists), rejects empty/duplicate INHERITS clauses (42601), and defers
    table-level PK/UNIQUE/FK column-existence checks to exec time when
    `INHERITS` is present:
      * inherited PK -> `(:inherited-pk (col1 col2 ...))` in `uniques`
      * inherited UNIQUE (single or multi-col) -> column-name list in `uniques`
      * inherited FK -> `(fcols fk-def)` in `foreign-keys`
      * non-INHERITS tables retain exact existing 0A000/42703 errors
  - `ASQL_DIALECT=sqlite` still rejects `INHERITS`.
  - `FROM ONLY [schema.]tbl [[AS] alias]` and `TABLE ONLY [schema.]tbl` set
    `table-ref-only-p` to T in PG mode without breaking tables named `only`,
    quoted `"only"`, `only.t`, or SQLite mode.
  - PostgreSQL `&&` emits `(= (__asql_pg_array_overlap lhs rhs) 1)` when
    `*pg-enable-next-ast*` is T, keeping boolean OID inference via `:eq` and
    preserving 0A000 when `*pg-enable-next-ast*` is NIL.
"""
import os
import subprocess
import tempfile
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW45S215Parser(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.arterial = _arterial_bin()
        cls._tmpdir = None
        ast_path = os.path.join(cls.repo, "src/sql/ast.lisp")
        with open(ast_path, "r", encoding="utf-8") as f:
            ast_src = f.read()
        if "stmt-create-table-inherits" not in ast_src:
            # Pre-merge worktree based on 3b5f692: load S214 ast.lisp for verification.
            cls._tmpdir = tempfile.TemporaryDirectory()
            ast_path = os.path.join(cls._tmpdir.name, "ast.lisp")
            ast_blob = subprocess.check_output(
                ["git", "-C", cls.repo, "show", "139828b:src/sql/ast.lisp"],
                text=True,
            )
            with open(ast_path, "w", encoding="utf-8") as f:
                f.write(ast_blob)
        cls.load_forms = "\n".join(
            f'(load "{p}")'
            for p in (
                os.path.join(cls.repo, "src/package.lisp"),
                os.path.join(cls.repo, "src/util.lisp"),
                os.path.join(cls.repo, "src/sql/lexer.lisp"),
                ast_path,
                os.path.join(cls.repo, "src/sql/parser.lisp"),
            )
        )

    @classmethod
    def tearDownClass(cls):
        if cls._tmpdir is not None:
            cls._tmpdir.cleanup()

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

    def _create_table_summary(self, sql, dialect=":postgres"):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let* ((s (asql.sql:parse-sql "{escaped}"))
             (cols (mapcar (lambda (c)
                             (list (asql.sql:col-def-name c)
                                   :pk (asql.sql:col-def-primary-key c)
                                   :ord (asql.sql::col-def-pk-ordinal c)
                                   :uniq (asql.sql:col-def-unique c)))
                           (asql.sql:stmt-create-table-columns s)))
             (fks (mapcar (lambda (fk)
                            (list (first fk)
                                  (asql.sql:fk-def-parent (second fk))
                                  (asql.sql:fk-def-cols (second fk))))
                          (asql.sql::stmt-create-table-foreign-keys s))))
        (format t "OK inh=~S cols=~S uniq=~S fks=~S checks=~D temp=~S~%"
                (asql.sql:stmt-create-table-inherits s)
                cols
                (asql.sql:stmt-create-table-uniques s)
                fks
                (length (asql.sql:stmt-create-table-checks s))
                (asql.sql:stmt-create-table-temp s)))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-runtime-error (e)
      (format t "ERR ~A ~A~%" (asql.util:asql-error-code e) e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def _from_summary(self, sql, dialect=":postgres"):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let* ((s (asql.sql:parse-sql "{escaped}"))
             (f (asql.sql:stmt-select-from s)))
        (labels ((desc-from (ref)
                   (cond
                     ((asql.sql:table-ref-p ref)
                      (format nil "tbl(name=~S schema=~S alias=~S only=~S)"
                              (asql.sql:table-ref-name ref)
                              (asql.sql::table-ref-schema ref)
                              (asql.sql:table-ref-alias ref)
                              (asql.sql:table-ref-only-p ref)))
                     ((asql.sql:subquery-ref-p ref)
                      (let* ((q (asql.sql:subquery-ref-query ref))
                             (sel (if (asql.sql:stmt-with-p q)
                                      (asql.sql:stmt-with-query q)
                                      q)))
                        (format nil "subq(alias=~S from=~A)"
                                (asql.sql:subquery-ref-alias ref)
                                (desc-from (asql.sql:stmt-select-from sel)))))
                     (t (format nil "~S" ref)))))
          (format t "OK ~A~%" (desc-from f))))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-runtime-error (e)
      (format t "ERR ~A ~A~%" (asql.util:asql-error-code e) e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def _expr_summary(self, sql, dialect=":postgres", next_ast="T", where_mode=False):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        target = "(asql.sql:stmt-select-where s)" if where_mode else "(asql.sql:select-item-expr (first (asql.sql:stmt-select-columns s)))"
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect})
      (asql.sql:*pg-enable-next-ast* {next_ast}))
  (handler-case
      (let* ((s (asql.sql:parse-sql "{escaped}"))
             (e {target}))
        (labels ((desc-expr (x)
                   (cond
                     ((asql.sql:binary-expr-p x)
                      (format nil "(bin:~A ~A ~A)"
                              (asql.sql:binary-expr-op x)
                              (desc-expr (asql.sql:binary-expr-left x))
                              (desc-expr (asql.sql:binary-expr-right x))))
                     ((asql.sql:func-expr-p x)
                      (format nil "(~A/~D~{{ ~A~}})"
                              (asql.sql:func-expr-name x)
                              (length (asql.sql:func-expr-args x))
                              (mapcar #'desc-expr (asql.sql:func-expr-args x))))
                     ((asql.sql:col-expr-p x)
                      (format nil "col:~A" (asql.sql:col-expr-name x)))
                     ((asql.sql:lit-expr-p x)
                      (format nil "lit:~S" (asql.sql:lit-expr-value x)))
                     (t (string-downcase (symbol-name (type-of x)))))))
          (format t "OK ~A~%" (desc-expr e))))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-runtime-error (e)
      (format t "ERR ~A ~A~%" (asql.util:asql-error-code e) e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def test_inherits_basic_multiple_and_schema_qualified(self):
        self.assertEqual(
            self._create_table_summary("create table capitals ( state char(2) ) inherits (cities)"),
            'OK inh=("cities") cols=(("state" :PK NIL :ORD NIL :UNIQ NIL)) uniq=NIL fks=NIL checks=0 temp=NIL',
        )
        self.assertEqual(
            self._create_table_summary("CREATE TABLE child () INHERITS (public.p1, other.p2)"),
            'OK inh=("public.p1" "other.p2") cols=NIL uniq=NIL fks=NIL checks=0 temp=NIL',
        )
        self.assertEqual(
            self._create_table_summary(
                "CREATE TABLE INSERT_CHILD (cx INT default 42, cy INT CHECK (cy > x)) INHERITS (INSERT_TBL)"
            ),
            'OK inh=("insert_tbl") cols=(("cx" :PK NIL :ORD NIL :UNIQ NIL) ("cy" :PK NIL :ORD NIL :UNIQ NIL)) uniq=NIL fks=NIL checks=0 temp=NIL',
        )
        self.assertEqual(
            self._create_table_summary("CREATE TABLE c (a int) WITH (oids=false) INHERITS (p)"),
            'OK inh=("p") cols=(("a" :PK NIL :ORD NIL :UNIQ NIL)) uniq=NIL fks=NIL checks=0 temp=NIL',
        )

    def test_inherits_defers_pk_unique_fk_column_checks(self):
        self.assertEqual(
            self._create_table_summary(
                "create table pktable (ptest1 int, primary key(base1), unique(base1, ptest1)) inherits (pktable_base)"
            ),
            'OK inh=("pktable_base") cols=(("ptest1" :PK NIL :ORD NIL :UNIQ NIL)) '
            'uniq=((:INHERITED-PK ("base1")) ("base1" "ptest1")) fks=NIL checks=0 temp=NIL',
        )
        self.assertEqual(
            self._create_table_summary(
                "create table pktable(ptest1 int, ptest2 int, primary key(base1, ptest1), "
                "foreign key(base2, ptest2) references pktable(base1, ptest1)) inherits (pktable_base)"
            ),
            'OK inh=("pktable_base") '
            'cols=(("ptest1" :PK NIL :ORD NIL :UNIQ NIL) ("ptest2" :PK NIL :ORD NIL :UNIQ NIL)) '
            'uniq=((:INHERITED-PK ("base1" "ptest1"))) '
            'fks=((("base2" "ptest2") "pktable" ("base1" "ptest1"))) checks=0 temp=NIL',
        )
        self.assertEqual(
            self._create_table_summary("CREATE TEMP TABLE t2c (primary key (ab)) INHERITS (t2)"),
            'OK inh=("t2") cols=NIL uniq=((:INHERITED-PK ("ab"))) fks=NIL checks=0 temp=T',
        )
        # Single-col inherited UNIQUE stays in uniques; single-col local UNIQUE attaches to column.
        self.assertEqual(
            self._create_table_summary("CREATE TABLE c (a int, UNIQUE (base1), UNIQUE (a)) INHERITS (p)"),
            'OK inh=("p") cols=(("a" :PK NIL :ORD NIL :UNIQ T)) uniq=(("base1")) fks=NIL checks=0 temp=NIL',
        )
        # Local errors still enforced when INHERITS is present.
        self.assertTrue(
            self._create_table_summary("CREATE TABLE c (a int PRIMARY KEY, PRIMARY KEY (base1)) INHERITS (p)").startswith(
                "ERR 0A000"
            )
        )
        self.assertTrue(
            self._create_table_summary("CREATE TABLE c (a int, PRIMARY KEY (base1, base1)) INHERITS (p)").startswith(
                "ERR 42701"
            )
        )
        self.assertTrue(
            self._create_table_summary("CREATE TABLE c () INHERITS ()").startswith("ERR 42601")
        )
        self.assertTrue(
            self._create_table_summary("CREATE TABLE c () INHERITS (p1) INHERITS (p2)").startswith("ERR 42601")
        )

    def test_non_inherits_errors_and_sqlite_parity(self):
        self.assertTrue(
            self._create_table_summary("CREATE TABLE c (a int, PRIMARY KEY (base1))").startswith("ERR 0A000")
        )
        self.assertTrue(
            self._create_table_summary("CREATE TABLE c (a int, UNIQUE (base1))").startswith("ERR 0A000")
        )
        self.assertTrue(
            self._create_table_summary("CREATE TABLE c (a int, FOREIGN KEY (base1) REFERENCES p(x))").startswith(
                "ERR 42703"
            )
        )
        self.assertTrue(
            self._create_table_summary("CREATE TABLE c (a int) INHERITS (p)", dialect=":sqlite").startswith(
                "ERR 42601"
            )
        )

    def test_only_in_from_and_table_query(self):
        self.assertEqual(
            self._from_summary("SELECT * FROM ONLY cities"),
            'OK tbl(name="cities" schema=NIL alias=NIL only=T)',
        )
        self.assertEqual(
            self._from_summary("SELECT * FROM ONLY cities c"),
            'OK tbl(name="cities" schema=NIL alias="c" only=T)',
        )
        self.assertEqual(
            self._from_summary("SELECT * FROM ONLY public.cities AS c"),
            'OK tbl(name="cities" schema="public" alias="c" only=T)',
        )
        self.assertEqual(
            self._from_summary('SELECT * FROM ONLY "Cities"'),
            'OK tbl(name="cities" schema=NIL alias=NIL only=T)',
        )
        self.assertEqual(
            self._from_summary("SELECT * FROM ONLY cities c(a, b)"),
            'OK subq(alias="c" from=tbl(name="cities" schema=NIL alias=NIL only=T))',
        )
        self.assertEqual(
            self._from_summary("SELECT * FROM cities"),
            'OK tbl(name="cities" schema=NIL alias=NIL only=NIL)',
        )
        self.assertEqual(
            self._from_summary("TABLE ONLY cities"),
            'OK tbl(name="cities" schema=NIL alias=NIL only=T)',
        )
        self.assertEqual(
            self._from_summary("TABLE cities"),
            'OK tbl(name="cities" schema=NIL alias=NIL only=NIL)',
        )
        # Disambiguation: table named `only` and SQLite mode.
        self.assertEqual(
            self._from_summary("SELECT * FROM only"),
            'OK tbl(name="only" schema=NIL alias=NIL only=NIL)',
        )
        self.assertEqual(
            self._from_summary("SELECT * FROM only AS o"),
            'OK tbl(name="only" schema=NIL alias="o" only=NIL)',
        )
        self.assertEqual(
            self._from_summary("SELECT * FROM only WHERE x = 1"),
            'OK tbl(name="only" schema=NIL alias=NIL only=NIL)',
        )
        self.assertEqual(
            self._from_summary("SELECT * FROM only.t"),
            'OK tbl(name="t" schema="only" alias=NIL only=NIL)',
        )
        self.assertEqual(
            self._from_summary('SELECT * FROM "only" t'),
            'OK tbl(name="only" schema=NIL alias="t" only=NIL)',
        )
        self.assertEqual(
            self._from_summary("SELECT * FROM only t", dialect=":sqlite"),
            'OK tbl(name="only" schema=NIL alias="t" only=NIL)',
        )
        self.assertTrue(
            self._from_summary("SELECT * FROM only for update").startswith("ERR 0A000")
        )
        self.assertTrue(
            self._from_summary("SELECT * FROM ONLY generate_series(1, 3)").startswith("ERR 42601")
        )

    def test_array_overlap_operator(self):
        self.assertEqual(
            self._expr_summary("SELECT * FROM array_op_test WHERE i && '{32}' ORDER BY seqno", where_mode=True),
            'OK (bin:EQ (__asql_pg_array_overlap/2 col:i lit:"{32}") lit:1)',
        )
        self.assertEqual(
            self._expr_summary("SELECT ARRAY[1,2] && ARRAY[2,3]"),
            'OK (bin:EQ (__asql_pg_array_overlap/2 (__asql_pg_array_lit/2 lit:1 lit:2) (__asql_pg_array_lit/2 lit:2 lit:3)) lit:1)',
        )
        for rhs in ("'{32}'", "'{17}'", "'{32,17}'", "'{}'", "'{NULL}'"):
            res = self._expr_summary(f"SELECT * FROM array_op_test WHERE i && {rhs} ORDER BY seqno", where_mode=True)
            self.assertEqual(res, f'OK (bin:EQ (__asql_pg_array_overlap/2 col:i lit:{rhs.replace(chr(39), chr(34))}) lit:1)')
        self.assertTrue(
            self._expr_summary("SELECT * FROM array_op_test WHERE i && '{32}'", next_ast="NIL", where_mode=True).startswith(
                "ERR 0A000"
            )
        )


if __name__ == "__main__":
    unittest.main()
