#!/usr/bin/env python3
"""Wave 38 Slice S171: Pure AST structs/slots for Wave 39 parser+exec wiring.

Verifies directly via `arterial eval` (loading package/util/lexer/ast/parser):
  - `stmt-create-table` optional partitioning slots (`partition-by`,
    `partition-of`, `partition-bound`) default to NIL and round-trip values.
  - `stmt-attach-partition` and `stmt-detach-partition` structs, defaults,
    `stmt-node-p` predicates, and `asql.sql` exports.
  - `stmt-create-function` and `stmt-drop-function` structs, defaults,
    `stmt-node-p` predicates, and `asql.sql` exports.
  - `cte-def` optional `search-clause` and `cycle-clause` slots default to NIL
    and round-trip values.
  - `stmt-insert` optional `alias` slot defaults to NIL and round-trips values.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW38S171Ast(unittest.TestCase):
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
            timeout=60,
        )
        self.assertEqual(
            proc.returncode,
            0,
            f"arterial eval failed (rc={proc.returncode}):\nstdout={proc.stdout}\nstderr={proc.stderr}",
        )
        lines = [ln.strip() for ln in proc.stdout.splitlines() if ln.strip()]
        return lines[-1] if lines else ""

    def test_create_table_partition_slots_and_defaults(self):
        out = self._eval_lisp(
            '''
(let ((plain (asql.sql:make-stmt-create-table :name "t" :columns nil :if-not-exists nil))
      (parted (asql.sql:make-stmt-create-table
               :name "events"
               :columns nil
               :if-not-exists nil
               :partition-by '(:strategy :range :keys ("ts"))))
      (child (asql.sql:make-stmt-create-table
              :name "events_2026"
              :columns nil
              :if-not-exists nil
              :partition-of "events"
              :partition-bound '(:kind :from-to :from (2026) :to (2027)))))
  (format t "OK ~A ~A ~A | ~A ~A | ~A ~A~%"
          (asql.sql:stmt-create-table-partition-by plain)
          (asql.sql:stmt-create-table-partition-of plain)
          (asql.sql:stmt-create-table-partition-bound plain)
          (getf (asql.sql:stmt-create-table-partition-by parted) :strategy)
          (car (getf (asql.sql:stmt-create-table-partition-by parted) :keys))
          (asql.sql:stmt-create-table-partition-of child)
          (getf (asql.sql:stmt-create-table-partition-bound child) :kind)))
'''
        )
        self.assertEqual(out, "OK NIL NIL NIL | RANGE ts | events FROM-TO")

    def test_attach_and_detach_partition_structs(self):
        out = self._eval_lisp(
            '''
(let ((att (asql.sql:make-stmt-attach-partition
            :parent "p"
            :child "p_1"
            :bound '(:kind :in :values (1 2))))
      (att0 (asql.sql:make-stmt-attach-partition :parent "p" :child "p_def"))
      (det0 (asql.sql:make-stmt-detach-partition :parent "p" :child "p_1"))
      (det1 (asql.sql:make-stmt-detach-partition
             :parent "p" :child "p_1" :concurrently t :finalize nil)))
  (format t "OK ~A ~A ~A ~A | ~A ~A ~A | ~A ~A ~A ~A~%"
          (asql.sql:stmt-attach-partition-p att)
          (asql.sql:stmt-node-p att)
          (asql.sql:stmt-attach-partition-parent att)
          (getf (asql.sql:stmt-attach-partition-bound att) :kind)
          (asql.sql:stmt-attach-partition-bound att0)
          (asql.sql:stmt-detach-partition-p det0)
          (asql.sql:stmt-node-p det0)
          (asql.sql:stmt-detach-partition-concurrently det0)
          (asql.sql:stmt-detach-partition-finalize det0)
          (asql.sql:stmt-detach-partition-concurrently det1)
          (asql.sql:stmt-detach-partition-child det1)))
'''
        )
        self.assertEqual(out, "OK T T p IN | NIL T T | NIL NIL T p_1")

    def test_create_and_drop_function_structs(self):
        out = self._eval_lisp(
            '''
(let ((cf0 (asql.sql:make-stmt-create-function
            :name "f" :args nil :return-type "int" :language "sql" :body "SELECT 1"))
      (cf1 (asql.sql:make-stmt-create-function
            :name "g" :args '(("x" "int")) :return-type "int" :language "sql"
            :body "SELECT x" :volatility :immutable :strict-p t :or-replace-p t :temp-p t))
      (df0 (asql.sql:make-stmt-drop-function :name "f"))
      (df1 (asql.sql:make-stmt-drop-function
            :name "g" :arg-types '("int") :arg-types-p t :if-exists t :cascade t)))
  (format t "OK ~A ~A ~A ~A ~A ~A | ~A ~A ~A ~A ~A | ~A ~A ~A ~A ~A ~A | ~A ~A ~A ~A ~A~%"
          (asql.sql:stmt-create-function-p cf0)
          (asql.sql:stmt-node-p cf0)
          (asql.sql:stmt-create-function-volatility cf0)
          (asql.sql:stmt-create-function-strict-p cf0)
          (asql.sql:stmt-create-function-or-replace-p cf0)
          (asql.sql:stmt-create-function-temp-p cf0)
          (asql.sql:stmt-create-function-name cf1)
          (asql.sql:stmt-create-function-volatility cf1)
          (asql.sql:stmt-create-function-strict-p cf1)
          (asql.sql:stmt-create-function-or-replace-p cf1)
          (asql.sql:stmt-create-function-temp-p cf1)
          (asql.sql:stmt-drop-function-p df0)
          (asql.sql:stmt-node-p df0)
          (asql.sql:stmt-drop-function-arg-types df0)
          (asql.sql:stmt-drop-function-arg-types-p df0)
          (asql.sql:stmt-drop-function-if-exists df0)
          (asql.sql:stmt-drop-function-cascade df0)
          (asql.sql:stmt-drop-function-name df1)
          (car (asql.sql:stmt-drop-function-arg-types df1))
          (asql.sql:stmt-drop-function-arg-types-p df1)
          (asql.sql:stmt-drop-function-if-exists df1)
          (asql.sql:stmt-drop-function-cascade df1)))
'''
        )
        self.assertEqual(
            out,
            "OK T T NIL NIL NIL NIL | g IMMUTABLE T T T | T T NIL NIL NIL NIL | g int T T T",
        )

    def test_cte_search_cycle_and_insert_alias_slots(self):
        out = self._eval_lisp(
            '''
(let ((c0 (asql.sql:make-cte-def :name "r" :columns nil :query nil :recursive t))
      (c1 (asql.sql:make-cte-def
           :name "r" :columns '("id") :query nil :recursive t
           :search-clause '(:kind :depth-first :by ("id") :set "ordercol")
           :cycle-clause '(:cols ("id") :set "is_cycle" :using "path")))
      (i0 (asql.sql:make-stmt-insert :table "t" :columns nil :rows nil :query nil))
      (i1 (asql.sql:make-stmt-insert :table "t" :columns nil :rows nil :query nil :alias "x")))
  (format t "OK ~A ~A | ~A ~A | ~A ~A~%"
          (asql.sql:cte-def-search-clause c0)
          (asql.sql:cte-def-cycle-clause c0)
          (getf (asql.sql:cte-def-search-clause c1) :kind)
          (getf (asql.sql:cte-def-cycle-clause c1) :set)
          (asql.sql:stmt-insert-alias i0)
          (asql.sql:stmt-insert-alias i1)))
'''
        )
        self.assertEqual(out, "OK NIL NIL | DEPTH-FIRST is_cycle | NIL x")


if __name__ == "__main__":
    unittest.main()
