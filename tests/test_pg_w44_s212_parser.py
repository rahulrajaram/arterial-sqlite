#!/usr/bin/env python3
"""Wave 44 Slice S212: Parser support for array subscript & slice UPDATE assignments.

Verifies directly via `arterial eval` (loading package/util/lexer/ast/parser):
  - Single-index `UPDATE t SET a[i] = val` -> `__asql_pg_array_sub_set(a, val, i)`.
  - Multi-index `UPDATE t SET a[i][j] = val` -> `__asql_pg_array_sub_set(a, val, i, j)`.
  - Negative, NULL, and column-expr subscripts (covering arrays.sql & jsonb.sql patterns).
  - Slices `a[i:j]`, `a[:3]`, `a[3:]`, `a[:]`, `a[NULL:1]`, `a[1:NULL]` ->
    `__asql_pg_array_slice_set(a, val, lo, hi)` with NULL for omitted bounds.
  - Multi-dimensional slices `b[1:1][1:1][1:2]`, `b[:2][:2]`, `b[2:][2:]` and
    mixed index+slice `b[1][1:2]` flatten `(lo, hi)` pairs after `(target, val)`.
  - Multiple assignments to the same column chain cleanly (including
    `INSERT ... ON CONFLICT DO UPDATE SET f1[1] = ..., f1[3] = ...`).
  - JSONB string-keyed subscripts still route to `__asql_pg_jsonb_sub_set` and
    JSONB slices / float literal keys still raise SQLSTATE 42804.
  - DEFAULT RHS still raises 0A000; mixing plain + subscripted assignment to
    the same column still raises 42601.
  - SQLite dialect still rejects subscripted UPDATE assignment.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW44S212Parser(unittest.TestCase):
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

    def _sets_summary(self, sql, dialect=":postgres", upsert=False):
        escaped = sql.replace("\\", "\\\\").replace('"', '\\"')
        sets_accessor = (
            "(asql.sql::stmt-insert-upsert-sets s)"
            if upsert
            else "(asql.sql::stmt-update-sets s)"
        )
        lisp = f'''
(let ((asql.util::*sql-dialect* {dialect}))
  (handler-case
      (let* ((s (asql.sql:parse-sql "{escaped}"))
             (sets {sets_accessor}))
        (labels ((describe-expr (e)
                   (cond
                     ((asql.sql:func-expr-p e)
                      (format nil "(~A/~D~{{ ~A~}})"
                              (asql.sql:func-expr-name e)
                              (length (asql.sql:func-expr-args e))
                              (mapcar #'describe-expr (asql.sql:func-expr-args e))))
                     ((asql.sql:col-expr-p e)
                      (if (asql.sql:col-expr-table e)
                          (format nil "col:~A.~A" (asql.sql:col-expr-table e) (asql.sql:col-expr-name e))
                          (format nil "col:~A" (asql.sql:col-expr-name e))))
                     ((asql.sql:lit-expr-p e)
                      (if (eq (asql.sql:lit-expr-value e) :null)
                          "NULL"
                          (format nil "lit:~S" (asql.sql:lit-expr-value e))))
                     ((asql.sql:unary-expr-p e)
                      (format nil "(unary:~A ~A)"
                              (asql.sql::unary-expr-op e)
                              (describe-expr (asql.sql::unary-expr-arg e))))
                     (t (string-downcase (symbol-name (type-of e)))))))
          (format t "OK ~{{~A=~A~^; ~}}~%"
                  (loop for (c . e) in sets collect c collect (describe-expr e)))))
    (asql.util::sql-unsupported-error (e)
      (format t "ERR 0A000 ~A~%" e))
    (asql.util::sql-runtime-error (e)
      (format t "ERR ~A ~A~%" (asql.util:asql-error-code e) e))
    (asql.util::sql-syntax-error (e)
      (format t "ERR 42601 ~A~%" e))))
'''
        return self._eval_lisp(lisp)

    def test_array_single_and_multi_index_sub_set(self):
        self.assertEqual(
            self._sets_summary("UPDATE arrtest SET e[0] = '1.1'"),
            'OK e=(__asql_pg_array_sub_set/3 col:e lit:"1.1" lit:0)',
        )
        self.assertEqual(
            self._sets_summary("UPDATE arrtest SET a[4] = NULL WHERE a[2] IS NULL"),
            "OK a=(__asql_pg_array_sub_set/3 col:a NULL lit:4)",
        )
        self.assertEqual(
            self._sets_summary("UPDATE arrtest SET c[NULL] = '{\"x\"}'"),
            'OK c=(__asql_pg_array_sub_set/3 col:c lit:"{\\"x\\"}" NULL)',
        )
        self.assertEqual(
            self._sets_summary("UPDATE arrtest1 SET i[-3] = -3, t[-3] = 'minus-three'"),
            'OK i=(__asql_pg_array_sub_set/3 col:i (unary:NEG lit:3) (unary:NEG lit:3)); '
            't=(__asql_pg_array_sub_set/3 col:t lit:"minus-three" (unary:NEG lit:3))',
        )
        self.assertEqual(
            self._sets_summary("UPDATE test_jsonb_subscript SET test_json[0][0][1] = '1'"),
            'OK test_json=(__asql_pg_array_sub_set/5 col:test_json lit:"1" lit:0 lit:0 lit:1)',
        )
        self.assertEqual(
            self._sets_summary("UPDATE test_jsonb_subscript SET test_json[id] = '\"baz\"'"),
            'OK test_json=(__asql_pg_array_sub_set/3 col:test_json lit:"\\"baz\\"" col:id)',
        )

    def test_array_slice_set_and_omitted_bounds(self):
        self.assertEqual(
            self._sets_summary("UPDATE arrtest SET a[1:2] = '{16,25}'"),
            'OK a=(__asql_pg_array_slice_set/4 col:a lit:"{16,25}" lit:1 lit:2)',
        )
        self.assertEqual(
            self._sets_summary("UPDATE arrtest_s SET a[:3] = '{11, 12, 13}'"),
            'OK a=(__asql_pg_array_slice_set/4 col:a lit:"{11, 12, 13}" NULL lit:3)',
        )
        self.assertEqual(
            self._sets_summary("UPDATE arrtest_s SET a[3:] = '{23, 24, 25}'"),
            'OK a=(__asql_pg_array_slice_set/4 col:a lit:"{23, 24, 25}" lit:3 NULL)',
        )
        self.assertEqual(
            self._sets_summary("UPDATE arrtest_s SET a[:] = '{11, 12, 13, 14, 15}'"),
            'OK a=(__asql_pg_array_slice_set/4 col:a lit:"{11, 12, 13, 14, 15}" NULL NULL)',
        )
        self.assertEqual(
            self._sets_summary("UPDATE arrtest SET c[NULL:1] = '{\"x\"}'"),
            'OK c=(__asql_pg_array_slice_set/4 col:c lit:"{\\"x\\"}" NULL lit:1)',
        )
        self.assertEqual(
            self._sets_summary("UPDATE arrtest SET c[1:NULL] = '{\"x\"}'"),
            'OK c=(__asql_pg_array_slice_set/4 col:c lit:"{\\"x\\"}" lit:1 NULL)',
        )

    def test_array_multidim_and_mixed_slices(self):
        self.assertEqual(
            self._sets_summary("UPDATE arrtest_s SET b[:2][:2] = '{{11,12},{14,15}}'"),
            'OK b=(__asql_pg_array_slice_set/6 col:b lit:"{{11,12},{14,15}}" NULL lit:2 NULL lit:2)',
        )
        self.assertEqual(
            self._sets_summary("UPDATE arrtest_s SET b[2:][2:] = '{{25,26},{28,29}}'"),
            'OK b=(__asql_pg_array_slice_set/6 col:b lit:"{{25,26},{28,29}}" lit:2 NULL lit:2 NULL)',
        )
        self.assertEqual(
            self._sets_summary("UPDATE arrtest SET b[1][1:2] = '{113, 117}'"),
            'OK b=(__asql_pg_array_slice_set/6 col:b lit:"{113, 117}" lit:1 lit:1 lit:1 lit:2)',
        )
        chained = self._sets_summary(
            "UPDATE arrtest SET b[1:1][1:1][1:2] = '{113, 117}', b[1:1][1:2][2:2] = '{142, 147}'"
        )
        self.assertTrue(
            chained.startswith(
                "OK b=(__asql_pg_array_slice_set/8 (__asql_pg_array_slice_set/8 col:b "
            ),
            f"unexpected chained slice: {chained}",
        )

    def test_chained_subscripts_and_on_conflict_do_update(self):
        chained_point = self._sets_summary(
            "UPDATE point_tbl SET f1[0] = -10, f1[1] = -10"
        )
        self.assertEqual(
            chained_point,
            "OK f1=(__asql_pg_array_sub_set/3 "
            "(__asql_pg_array_sub_set/3 col:f1 (unary:NEG lit:10) lit:0) "
            "(unary:NEG lit:10) lit:1)",
        )
        upsert = self._sets_summary(
            "INSERT INTO arr_pk_tbl VALUES (1, '{3,4,5}') "
            "ON CONFLICT (pk) DO UPDATE SET f1[1] = excluded.f1[1], f1[3] = excluded.f1[3]",
            upsert=True,
        )
        self.assertIn("__asql_pg_array_sub_set/3", upsert)
        self.assertEqual(upsert.count("__asql_pg_array_sub_set/3"), 2)

    def test_jsonb_routing_and_error_guards_preserved(self):
        jb = self._sets_summary("UPDATE t SET j['k'] = '1'")
        self.assertIn("__asql_pg_jsonb_sub_set/3", jb)
        jb_nested = self._sets_summary("UPDATE t SET j['a'][0] = '1'")
        self.assertEqual(jb_nested.count("__asql_pg_jsonb_sub_set/3"), 2)

        for sql in (
            "UPDATE t SET j['a':'b'] = '1'",
            "UPDATE t SET j['a'][1:2] = '1'",
            "UPDATE t SET j['a'][1.5] = '1'",
        ):
            res = self._sets_summary(sql)
            self.assertTrue(res.startswith("ERR 42804"), f"sql={sql} got={res}")

        res_def = self._sets_summary("UPDATE t SET a[1] = DEFAULT")
        self.assertTrue(res_def.startswith("ERR 0A000"), f"got={res_def}")

        res_dup = self._sets_summary("UPDATE t SET a = '{}', a[1] = 2")
        self.assertTrue(res_dup.startswith("ERR 42601"), f"got={res_dup}")

    def test_sqlite_dialect_rejects_subscripted_update(self):
        for sql in (
            "UPDATE t SET a[0] = 1",
            "UPDATE t SET a[1:2] = '{1,2}'",
            "UPDATE t SET j['k'] = '1'",
        ):
            res = self._sets_summary(sql, dialect=":sqlite")
            self.assertTrue(res.startswith("ERR 42601"), f"sql={sql} got={res}")


if __name__ == "__main__":
    unittest.main()
