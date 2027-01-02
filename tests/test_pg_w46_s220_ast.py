#!/usr/bin/env python3
"""Wave 46 Slice S220: AST support for DROP SCHEMA and func-expr WITHIN GROUP.

Verifies directly via `arterial eval` (loading package/util/ast):
  - `stmt-drop-schema` struct has slots `(names if-exists cascade)`, is
    recognized by `stmt-node-p` (the repo's statement predicate; there is no
    `statement-p` symbol), and exports its type, constructor, predicate, and
    accessors from `ASQL.SQL`.
  - `func-expr` has optional `(within-group nil)` slot defaulting to `nil`,
    preserving backwards compatibility for existing callers, and exports
    `func-expr-within-group` from `ASQL.SQL`.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW46S220Ast(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.arterial = _arterial_bin()
        cls.load_forms = "\n".join(
            f'(load "{os.path.join(cls.repo, rel)}")'
            for rel in (
                "src/package.lisp",
                "src/util.lisp",
                "src/sql/ast.lisp",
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

    def test_exports_are_external_in_asql_sql(self):
        lisp = '''
(let* ((pkg (find-package "ASQL.SQL"))
       (names '("STMT-DROP-SCHEMA"
                "MAKE-STMT-DROP-SCHEMA"
                "STMT-DROP-SCHEMA-P"
                "STMT-DROP-SCHEMA-NAMES"
                "STMT-DROP-SCHEMA-IF-EXISTS"
                "STMT-DROP-SCHEMA-CASCADE"
                "FUNC-EXPR-WITHIN-GROUP"))
       (bad (loop for n in names
                  for status = (nth-value 1 (find-symbol n pkg))
                  unless (eq status :external)
                    collect (list n status))))
  (if bad
      (format t "BAD ~S~%" bad)
      (format t "OK ~D~%" (length names))))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK 7")

    def test_stmt_drop_schema_struct_and_stmt_node_p(self):
        lisp = '''
(let* ((dflt (asql.sql:make-stmt-drop-schema))
       (single (asql.sql:make-stmt-drop-schema :names '("s1") :if-exists nil :cascade nil))
       (full (asql.sql:make-stmt-drop-schema :names '("s1" "s2") :if-exists t :cascade t))
       (create-s (asql.sql:make-stmt-create-schema :name "s1")))
  (assert (asql.sql:stmt-drop-schema-p dflt))
  (assert (asql.sql:stmt-drop-schema-p single))
  (assert (asql.sql:stmt-drop-schema-p full))
  (assert (not (asql.sql:stmt-drop-schema-p create-s)))
  (assert (not (asql.sql:stmt-drop-schema-p (asql.sql:make-table-ref :name "t"))))
  (assert (null (asql.sql:stmt-drop-schema-names dflt)))
  (assert (null (asql.sql:stmt-drop-schema-if-exists dflt)))
  (assert (null (asql.sql:stmt-drop-schema-cascade dflt)))
  (assert (equal (asql.sql:stmt-drop-schema-names single) '("s1")))
  (assert (null (asql.sql:stmt-drop-schema-if-exists single)))
  (assert (null (asql.sql:stmt-drop-schema-cascade single)))
  (assert (equal (asql.sql:stmt-drop-schema-names full) '("s1" "s2")))
  (assert (eq (asql.sql:stmt-drop-schema-if-exists full) t))
  (assert (eq (asql.sql:stmt-drop-schema-cascade full) t))
  (assert (asql.sql:stmt-node-p dflt))
  (assert (asql.sql:stmt-node-p single))
  (assert (asql.sql:stmt-node-p full))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_func_expr_within_group_slot_and_defaults(self):
        lisp = '''
(let* ((ord (asql.sql:make-order-item :expr (asql.sql:make-col-expr :table nil :name "x")
                                      :dir :asc :nulls nil))
       (dflt (asql.sql:make-func-expr :name "count" :args nil :distinct nil
                                      :star t :filter nil :over nil))
       (with-ob (asql.sql:make-func-expr :name "string_agg" :args nil :distinct nil
                                         :star nil :filter nil :over nil
                                         :order-by (list ord)))
       (with-wg (asql.sql:make-func-expr :name "percentile_cont"
                                         :args (list (asql.sql:make-lit-expr :value 0.5d0))
                                         :distinct nil :star nil :filter nil :over nil
                                         :within-group (list ord))))
  (assert (null (asql.sql:func-expr-order-by dflt)))
  (assert (null (asql.sql:func-expr-within-group dflt)))
  (assert (equal (asql.sql:func-expr-name dflt) "count"))
  (assert (eq (asql.sql:func-expr-star dflt) t))
  (assert (equal (asql.sql:func-expr-order-by with-ob) (list ord)))
  (assert (null (asql.sql:func-expr-within-group with-ob)))
  (assert (null (asql.sql:func-expr-order-by with-wg)))
  (assert (equal (asql.sql:func-expr-within-group with-wg) (list ord)))
  (assert (asql.sql:expr-node-p with-wg))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")


if __name__ == "__main__":
    unittest.main()
