#!/usr/bin/env python3
"""Wave 45 S218 tests: PG 17.12 array overlap operator (`&&`) and quick wins.

Covers src/exec/operators.lisp:
1. `__asql_pg_array_overlap(a, b)`:
   - STRICT NULL semantics (NULL if either arg is NULL, without parsing the other)
   - Empty arrays (`{}` / `[1:0]={}`) never overlap
   - NULL elements NEVER overlap with NULL elements
   - Element equality respecting int / numeric / float / bool / text types
   - Multi-dimensional and custom-bounds arrays
   - Large arrays (>16 elements on both sides) exercising the hash-table fast path
   - Boolean AST integration (`%pg-bool-ast-p`, `%pg-infer-scalar-type`, `%pg-json-ast-kind`)
   - `arrays.sql` L347..L371 `array_op_test` query patterns
   - SQLSTATEs: 42883 (arity), 22P02 (invalid array literal syntax)
2. Binary-expr dispatch for `:pg-overlap` and `:array-overlap` (ready for parser wiring)
3. `arrays.sql` L827 quick win: 2-arg `width_bucket` with 2D thresholds raises SQLSTATE 2202E
4. SQLite dialect parity (`ASQL_DIALECT=sqlite`): `__asql_pg_array_overlap` is rejected
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def _run_lisp(body: str, dialect: str = "pg") -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    driver = (
        f'(load {_lisp_str(LOAD_LISP)} :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'      (db (open-db ":memory:")))\n'
        f'  (unwind-protect\n'
        f'      (progn {body})\n'
        f'    (close-db db)))\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
    finally:
        try:
            os.unlink(path)
        except OSError:
            pass
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout.strip()


def _run_sql(statements: list[str], dialect: str = "pg") -> list[str]:
    exec_forms = "\n".join(
        f"""
        (handler-case
            (let ((res (exec-statement db (asql.sql:parse-sql {_lisp_str(stmt)}) nil)))
              (let ((rows (and (typep res 'asql.exec::exec-result)
                               (asql.exec::exec-result-rows res))))
                (if rows
                    (dolist (r rows)
                      (format t "ROW|~{{~A~^|~}}~%"
                              (map 'list (lambda (v)
                                           (if (sql-null-p v) "<NULL>" v))
                                   r)))
                    (format t "OK~%"))))
          (sql-runtime-error (e)
            (format t "ERR|~A|~A~%"
                    (asql-error-code e)
                    (asql-error-message e)))
          (asql-error (e)
            (format t "ERR|~A|~A~%"
                    (asql-error-code e)
                    (asql-error-message e)))
          (error (e)
            (format t "ERR|CL|~A~%" e)))"""
        for stmt in statements
    )
    out = _run_lisp(exec_forms, dialect=dialect)
    return out.splitlines() if out else []


class TestPgWave45S218ArrayOverlap(unittest.TestCase):
    def test_overlap_core_and_types(self) -> None:
        stmts = [
            # STRICT NULL semantics (must not parse bad other arg)
            "SELECT __asql_pg_array_overlap(NULL, '{1}')",
            "SELECT __asql_pg_array_overlap('{1}', NULL)",
            "SELECT __asql_pg_array_overlap(NULL, NULL)",
            "SELECT __asql_pg_array_overlap(NULL, 'not-an-array')",
            "SELECT __asql_pg_array_overlap('not-an-array', NULL)",
            # Empty arrays
            "SELECT __asql_pg_array_overlap('{}', '{}')",
            "SELECT __asql_pg_array_overlap('{1,2}', '{}')",
            "SELECT __asql_pg_array_overlap('{}', '{1,2}')",
            # NULL elements NEVER overlap with NULL elements
            "SELECT __asql_pg_array_overlap('{NULL}', '{NULL}')",
            "SELECT __asql_pg_array_overlap('{1,NULL}', '{NULL,2}')",
            "SELECT __asql_pg_array_overlap('{1,NULL,3}', '{NULL,3}')",
            # Typed int[] equality (leading zero equals)
            "SELECT __asql_pg_array_overlap('{1,2,3}'::int[], '{3,4,5}'::int[])",
            "SELECT __asql_pg_array_overlap('{1,2}'::int[], '{3,4}'::int[])",
            "SELECT __asql_pg_array_overlap('{01,2}'::int[], '{1,3}'::int[])",
            "SELECT __asql_pg_array_overlap(ARRAY[1,2], ARRAY[2,3])",
            # Typed numeric[] equality (decimal normalization, -0.0, NaN, Inf)
            "SELECT __asql_pg_array_overlap('{1.0,2.5}'::numeric[], '{1,3.0}'::numeric[])",
            "SELECT __asql_pg_array_overlap('{1.00}'::numeric[], '{1.0}'::numeric[])",
            "SELECT __asql_pg_array_overlap('{-0.0}'::numeric[], '{0}'::numeric[])",
            "SELECT __asql_pg_array_overlap('{NaN}'::numeric[], '{NaN}'::numeric[])",
            "SELECT __asql_pg_array_overlap('{Infinity}'::numeric[], '{Infinity}'::numeric[])",
            "SELECT __asql_pg_array_overlap('{-Infinity}'::numeric[], '{Infinity}'::numeric[])",
            # Typed float8[] equality (-0.0 = 0.0, NaN = NaN, Inf = Inf)
            "SELECT __asql_pg_array_overlap('{-0.0}'::float8[], '{0.0}'::float8[])",
            "SELECT __asql_pg_array_overlap('{NaN}'::float8[], '{NaN}'::float8[])",
            "SELECT __asql_pg_array_overlap('{Infinity}'::float8[], '{+Infinity}'::float8[])",
            "SELECT __asql_pg_array_overlap('{-Infinity}'::float8[], '{Infinity}'::float8[])",
            # Typed bool[] equality
            "SELECT __asql_pg_array_overlap('{true}'::bool[], '{t}'::bool[])",
            "SELECT __asql_pg_array_overlap('{false}'::bool[], '{f}'::bool[])",
            "SELECT __asql_pg_array_overlap('{true}'::bool[], '{f}'::bool[])",
            # Typed text[] equality (no numeric coercion)
            "SELECT __asql_pg_array_overlap('{01}'::text[], '{1}'::text[])",
            "SELECT __asql_pg_array_overlap('{1.0}'::text[], '{1}'::text[])",
            "SELECT __asql_pg_array_overlap('{\"a,b\",c}'::text[], '{x,\"a,b\"}'::text[])",
            # Untyped literals (exact element text equality)
            "SELECT __asql_pg_array_overlap('{1,2}', '{2,3}')",
            "SELECT __asql_pg_array_overlap('{1,2}', '{3,4}')",
            "SELECT __asql_pg_array_overlap('{01}', '{1}')",
            # Multi-dimensional and explicit lower bounds
            "SELECT __asql_pg_array_overlap('{{1,2},{3,4}}'::int[], '{3}'::int[])",
            "SELECT __asql_pg_array_overlap('{{1,2},{3,4}}'::int[], '{{5,6},{4,7}}'::int[])",
            "SELECT __asql_pg_array_overlap('[0:1]={10,20}'::int[], '[5:6]={20,30}'::int[])",
            # Mixed ARRAY[int] and ARRAY[numeric] promotion
            "SELECT __asql_pg_array_overlap(ARRAY[1,2], ARRAY[2.0,3.0])",
        ]
        expected = [
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|0",
            "ROW|0",
            "ROW|0",
            "ROW|0",
            "ROW|0",
            "ROW|1",
            "ROW|1",
            "ROW|0",
            "ROW|1",
            "ROW|1",
            "ROW|1",
            "ROW|1",
            "ROW|1",
            "ROW|1",
            "ROW|1",
            "ROW|0",
            "ROW|1",
            "ROW|1",
            "ROW|1",
            "ROW|0",
            "ROW|1",
            "ROW|1",
            "ROW|0",
            "ROW|0",
            "ROW|0",
            "ROW|1",
            "ROW|1",
            "ROW|0",
            "ROW|0",
            "ROW|1",
            "ROW|1",
            "ROW|1",
            "ROW|1",
        ]
        self.assertEqual(_run_sql(stmts), expected)

    def test_overlap_large_hash_path_and_table_patterns(self) -> None:
        arr20_a = "{" + ",".join(str(i) for i in range(1, 21)) + "}"
        arr20_hit = "{" + ",".join(str(i) for i in range(20, 40)) + "}"
        arr20_miss = "{" + ",".join(str(i) for i in range(21, 41)) + "}"
        arr20_nulls = "{" + ",".join(["NULL"] * 20) + "}"
        arr20_num_a = "{" + ",".join(f"{i}.0" for i in range(1, 21)) + "}"
        arr20_num_hit = "{" + ",".join(f"{i}.00" for i in range(20, 40)) + "}"
        arr20_flt_a = "{" + ",".join(f"{i}.5" for i in range(1, 20)) + ",-0.0}"
        arr20_flt_hit = "{" + ",".join(f"{i}.5" for i in range(50, 69)) + ",0.0}"
        arr20_txt_a = "{" + ",".join(f"k{i:02d}" for i in range(1, 21)) + "}"
        arr20_txt_miss = "{" + ",".join(f"k{i}" for i in range(1, 10)) + "," + ",".join(f"z{i}" for i in range(10, 21)) + "}"

        stmts = [
            f"SELECT __asql_pg_array_overlap('{arr20_a}'::int[], '{arr20_hit}'::int[])",
            f"SELECT __asql_pg_array_overlap('{arr20_a}'::int[], '{arr20_miss}'::int[])",
            f"SELECT __asql_pg_array_overlap('{arr20_nulls}'::int[], '{arr20_nulls}'::int[])",
            f"SELECT __asql_pg_array_overlap('{arr20_num_a}'::numeric[], '{arr20_num_hit}'::numeric[])",
            f"SELECT __asql_pg_array_overlap('{arr20_flt_a}'::float8[], '{arr20_flt_hit}'::float8[])",
            f"SELECT __asql_pg_array_overlap('{arr20_txt_a}'::text[], '{arr20_txt_miss}'::text[])",
            # Boolean contexts
            "SELECT CASE WHEN __asql_pg_array_overlap('{1,2}'::int[], '{2,3}'::int[]) THEN 'yes' ELSE 'no' END",
            "SELECT NOT __asql_pg_array_overlap('{1,2}'::int[], '{3,4}'::int[])",
            "SELECT COALESCE(__asql_pg_array_overlap(NULL::int[], '{1}'::int[]), false)",
            # arrays.sql L347..L371 table patterns
            "CREATE TABLE array_op_test (seqno int, i int[], t text[])",
            "INSERT INTO array_op_test VALUES (1, '{32,10}', '{AAAAAAAA72908,foo}')",
            "INSERT INTO array_op_test VALUES (2, '{17,NULL}', '{AAAAAAAAAA646,bar}')",
            "INSERT INTO array_op_test VALUES (3, '{NULL}', '{}')",
            "SELECT seqno FROM array_op_test WHERE __asql_pg_array_overlap(i, '{32}') ORDER BY seqno",
            "SELECT seqno FROM array_op_test WHERE __asql_pg_array_overlap(i, '{17}') ORDER BY seqno",
            "SELECT seqno FROM array_op_test WHERE __asql_pg_array_overlap(i, '{32,17}') ORDER BY seqno",
            "SELECT seqno FROM array_op_test WHERE __asql_pg_array_overlap(i, '{}') ORDER BY seqno",
            "SELECT seqno FROM array_op_test WHERE __asql_pg_array_overlap(i, '{NULL}') ORDER BY seqno",
            "SELECT seqno FROM array_op_test WHERE __asql_pg_array_overlap(t, '{AAAAAAAA72908}') ORDER BY seqno",
            "SELECT seqno FROM array_op_test WHERE __asql_pg_array_overlap(t, '{AAAAAAAAAA646}') ORDER BY seqno",
            "SELECT seqno FROM array_op_test WHERE __asql_pg_array_overlap(t, '{AAAAAAAA72908,AAAAAAAAAA646}') ORDER BY seqno",
            "SELECT seqno FROM array_op_test WHERE __asql_pg_array_overlap(t, '{}') ORDER BY seqno",
        ]
        expected = [
            "ROW|1",
            "ROW|0",
            "ROW|0",
            "ROW|1",
            "ROW|1",
            "ROW|0",
            "ROW|yes",
            "ROW|1",
            "ROW|0",
            "OK",
            "OK",
            "OK",
            "OK",
            "ROW|1",
            "ROW|2",
            "ROW|1",
            "ROW|2",
            "OK",
            "OK",
            "ROW|1",
            "ROW|2",
            "ROW|1",
            "ROW|2",
            "OK",
        ]
        self.assertEqual(_run_sql(stmts), expected)

    def test_overlap_errors_and_width_bucket_sqlstate(self) -> None:
        stmts = [
            "SELECT __asql_pg_array_overlap('{1}')",
            "SELECT __asql_pg_array_overlap('{1}', '{2}', '{3}')",
            "SELECT __asql_pg_array_overlap('{1,2}'::int[], 'not_an_array'::int[])",
            "SELECT __asql_pg_array_overlap('{1,2}'::int[], '{1.0,3}')",
            # arrays.sql L827 quick win: 2202E not 22023
            "SELECT width_bucket(5, ARRAY[ARRAY[1, 2], ARRAY[3, 4]])",
        ]
        lines = _run_sql(stmts)
        self.assertTrue(lines[0].startswith("ERR|42883|"), lines[0])
        self.assertTrue(lines[1].startswith("ERR|42883|"), lines[1])
        self.assertTrue(lines[2].startswith("ERR|22P02|"), lines[2])
        self.assertTrue(lines[3].startswith("ERR|22P02|"), lines[3])
        self.assertEqual(lines[4], "ERR|2202E|thresholds must be one-dimensional array")

    def test_binary_expr_dispatch_and_ast_helpers(self) -> None:
        body = """
        (let ((ec (make-ectx :frame nil :outers nil :db db :params nil :agg nil :excluded nil :win nil)))
          (dolist (op '(:pg-overlap :array-overlap))
            (let* ((hit (asql.sql:make-binary-expr
                         :op op
                         :left (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "{1,2}") :type "int[]")
                         :right (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "{2,3}") :type "int[]")))
                   (miss (asql.sql:make-binary-expr
                          :op op
                          :left (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "{1,NULL}") :type "int[]")
                          :right (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "{NULL,3}") :type "int[]")))
                   (nl (asql.sql:make-binary-expr
                        :op op
                        :left (asql.sql:make-lit-expr :value :null)
                        :right (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "{1}") :type "int[]")))
                   (num-hit (asql.sql:make-binary-expr
                             :op op
                             :left (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "{1.0,2.5}") :type "numeric[]")
                             :right (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "{1,9}") :type "numeric[]"))))
              (format t "OP|~A|~A|~A|~A|~A|~A|~A|~A~%"
                      op
                      (eval-expr hit ec)
                      (eval-expr miss ec)
                      (if (sql-null-p (eval-expr nl ec)) "<NULL>" "BAD")
                      (eval-expr num-hit ec)
                      (if (%pg-bool-ast-p hit ec) "T" "F")
                      (%pg-infer-scalar-type hit ec)
                      (%pg-json-ast-kind hit ec))))
          (let ((fn (asql.sql:make-func-expr
                     :name "__asql_pg_array_overlap"
                     :args (list (asql.sql:make-lit-expr :value "{1}")
                                 (asql.sql:make-lit-expr :value "{1}")))))
            (format t "FN|~A|~A|~A~%"
                    (if (%pg-bool-ast-p fn ec) "T" "F")
                    (%pg-infer-scalar-type fn ec)
                    (%pg-json-ast-kind fn ec))))
        """
        lines = _run_lisp(body, dialect="pg").splitlines()
        self.assertEqual(
            lines,
            [
                "OP|PG-OVERLAP|1|0|<NULL>|1|T|bool|(DISALLOWED boolean)",
                "OP|ARRAY-OVERLAP|1|0|<NULL>|1|T|bool|(DISALLOWED boolean)",
                "FN|T|bool|(DISALLOWED boolean)",
            ],
        )

    def test_sqlite_dialect_parity(self) -> None:
        lines = _run_sql(
            ["SELECT __asql_pg_array_overlap('{1,2}', '{2,3}')"],
            dialect="sqlite",
        )
        self.assertEqual(len(lines), 1)
        self.assertTrue(lines[0].startswith("ERR|"), lines[0])
        self.assertIn("no such function", lines[0].lower())


if __name__ == "__main__":
    unittest.main()
