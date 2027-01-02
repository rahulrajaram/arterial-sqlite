#!/usr/bin/env python3
"""Wave 32 Slice S125: Parser Zero-Col SELECT, CREATE TYPE, and 42601 Audit.

Verifies directly via `arterial eval` (loading only package/util/lexer/ast/parser):
  - CREATE TYPE jsrec / jsbrec / jpop parse cleanly into stmt-create-type
    (runtime failures are 42704 type lookup / CREATE DOMAIN gaps, not parser bugs)
  - Zero-column SELECT queries parse cleanly in PG mode (Wave 34 S135 unlocked
    the parser gate after Wave 33 S133 verified RowDescription(0)/DataRow(0))
    and remain rejected with 42601 in SQLite mode
  - GROUP BY GROUPING SETS (...) and EXPLAIN (COSTS OFF) ... GROUP BY GROUPING SETS (...)
    raise 0A000 instead of 42601 in PG mode, including after a leading grouping expression
  - Plain column named `grouping` in GROUP BY still parses cleanly in PG and SQLite modes
  - TABLE <name> inside a compound query (e.g. UNION ALL TABLE int8_tbl) parses cleanly
    in PG mode and is rejected with 42601 in SQLite mode
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW32S125Parser(unittest.TestCase):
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
           (format t "OK create-type name=~A nfields=~D~%"
                   (asql.sql:stmt-create-type-name s)
                   (length (asql.sql:stmt-create-type-fields s))))
          ((asql.sql:stmt-setop-p s)
           (format t "OK setop op=~A~%"
                   (string-downcase (symbol-name (asql.sql:stmt-setop-op s)))))
          ((asql.sql:stmt-select-p s)
           (format t "OK select ncols=~D ngroup=~D~%"
                   (length (asql.sql:stmt-select-columns s))
                   (length (asql.sql:stmt-select-group-by s))))
          (t
           (format t "OK other=~A~%" (type-of s)))))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def test_create_type_jpop_jsrec_jsbrec_parse_cleanly(self):
        out_jpop = self._parse_probe("create type jpop as (a text, b int, c timestamp)")
        self.assertEqual(out_jpop, "OK create-type name=jpop nfields=3")

        out_jsrec = self._parse_probe(
            "CREATE TYPE jsrec AS ( i int, ia _int4, ia1 int[], ia2 int[][], "
            "ia3 int[][][], ia1d js_int_array_1d, ia2d js_int_array_2d, t text, "
            "ta text[], c char(10), ca char(10)[], ts timestamp, js json, "
            "jsb jsonb, jsa json[], rec jpop, reca jpop[] )"
        )
        self.assertEqual(out_jsrec, "OK create-type name=jsrec nfields=17")

        out_jsbrec = self._parse_probe(
            "CREATE TYPE jsbrec AS ( i int, ia _int4, ia1 int[], ia2 int[][], "
            "ia3 int[][][], ia1d jsb_int_array_1d, ia2d jsb_int_array_2d, t text, "
            "ta text[], c char(10), ca char(10)[], ts timestamp, js json, "
            "jsb jsonb, jsa json[], rec jbpop, reca jbpop[] )"
        )
        self.assertEqual(out_jsbrec, "OK create-type name=jsbrec nfields=17")

    def test_zero_col_select_unlocked_pg_and_syntax_err_sqlite(self):
        for sql, expected in (
            ("select union select", "OK setop op=union"),
            ("select intersect select", "OK setop op=intersect"),
            ("select except select", "OK setop op=except"),
            (
                "select from generate_series(1,5) union all select from generate_series(1,3)",
                "OK setop op=union-all",
            ),
            (
                "with cte as materialized (select s from generate_series(1,5) s) "
                "select from cte union select from cte",
                "OK other=",
            ),
        ):
            out_pg = self._parse_probe(sql, dialect=":postgres")
            if expected.endswith("="):
                self.assertTrue(
                    out_pg.startswith(expected),
                    f"expected prefix {expected!r} for {sql!r}, got {out_pg!r}",
                )
            else:
                self.assertEqual(out_pg, expected, f"unexpected parse result for {sql!r}")

        out_sq = self._parse_probe("select from t", dialect=":sqlite")
        self.assertTrue(out_sq.startswith("ERR 42601"), out_sq)

    def test_grouping_sets_raises_0a000_in_pg_mode(self):
        for sql in (
            "select s1.x from (values (1)) as v(x), "
            "lateral (select v.x + 1, 2) as s1(x, y) "
            "cross join generate_series(s1.y, s1.y) as g "
            "group by grouping sets (1, 1)",
            "explain (costs off) select s1.x from (values (1)) as v(x), "
            "lateral (select v.x + 1, 2) as s1(x, y) "
            "cross join generate_series(s1.y, s1.y) as g "
            "group by grouping sets (1, 1)",
            "select a from t group by a, grouping sets ((a), ())",
        ):
            out = self._parse_probe(sql, dialect=":postgres")
            self.assertTrue(
                out.startswith("ERR 0A000") and "GROUPING SETS" in out,
                f"expected 0A000 GROUPING SETS for {sql!r}, got {out!r}",
            )

    def test_plain_column_named_grouping_parses_in_pg_and_sqlite(self):
        for dialect in (":postgres", ":sqlite"):
            out = self._parse_probe(
                "select grouping from t group by grouping",
                dialect=dialect,
            )
            self.assertEqual(out, "OK select ncols=1 ngroup=1")

    def test_union_table_arm_pg_only(self):
        sql = "VALUES (1,2), (3,4+4), (7,77.7) UNION ALL SELECT 2+2, 57 UNION ALL TABLE int8_tbl"
        out_pg = self._parse_probe(sql, dialect=":postgres")
        self.assertEqual(out_pg, "OK setop op=union-all")

        out_sq = self._parse_probe(sql, dialect=":sqlite")
        self.assertTrue(out_sq.startswith("ERR 42601"), out_sq)


if __name__ == "__main__":
    unittest.main()
