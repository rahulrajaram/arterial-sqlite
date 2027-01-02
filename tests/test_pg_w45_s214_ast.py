#!/usr/bin/env python3
"""Wave 45 Slice S214: Optional AST slots/structs for inheritance, ONLY, and CREATE SCHEMA.

Verifies directly via `arterial eval` (loading package/util/ast):
  - `stmt-create-table` has optional `(inherits nil)` slot with exported accessor
    `stmt-create-table-inherits`.
  - `table-ref` has optional `(only-p nil)` slot with exported accessor
    `table-ref-only-p`.
  - New `stmt-create-schema` struct has slots `(name (if-not-exists nil)
    (authorization nil) (elements nil))`, is recognized by `stmt-node-p`, and
    exports its type, constructor, predicate, and accessors from `ASQL.SQL`.
  - All new constructors/accessors remain backwards compatible when omitted.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW45S214Ast(unittest.TestCase):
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
       (names '("STMT-CREATE-TABLE-INHERITS"
                "TABLE-REF-ONLY-P"
                "STMT-CREATE-SCHEMA"
                "MAKE-STMT-CREATE-SCHEMA"
                "STMT-CREATE-SCHEMA-P"
                "STMT-CREATE-SCHEMA-NAME"
                "STMT-CREATE-SCHEMA-IF-NOT-EXISTS"
                "STMT-CREATE-SCHEMA-AUTHORIZATION"
                "STMT-CREATE-SCHEMA-ELEMENTS"))
       (bad (loop for n in names
                  for status = (nth-value 1 (find-symbol n pkg))
                  unless (eq status :external)
                    collect (list n status))))
  (if bad
      (format t "BAD ~S~%" bad)
      (format t "OK ~D~%" (length names))))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK 9")

    def test_stmt_create_table_inherits_slot(self):
        lisp = '''
(let ((dflt (asql.sql:make-stmt-create-table :name "child" :columns nil :if-not-exists nil))
      (with-inh (asql.sql:make-stmt-create-table :name "child" :columns nil :if-not-exists nil
                                                 :inherits '("p1" "p2"))))
  (assert (null (asql.sql:stmt-create-table-inherits dflt)))
  (assert (equal (asql.sql:stmt-create-table-inherits with-inh) '("p1" "p2")))
  (assert (equal (asql.sql:stmt-create-table-name with-inh) "child"))
  (assert (null (asql.sql:stmt-create-table-partition-by dflt)))
  (assert (asql.sql:stmt-node-p dflt))
  (assert (asql.sql:stmt-node-p with-inh))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_table_ref_only_p_slot(self):
        lisp = '''
(let ((dflt (asql.sql:make-table-ref :name "cities" :alias "c" :schema "public"))
      (only (asql.sql:make-table-ref :name "cities" :alias nil :schema nil :only-p t)))
  (assert (null (asql.sql:table-ref-only-p dflt)))
  (assert (equal (asql.sql:table-ref-name dflt) "cities"))
  (assert (equal (asql.sql:table-ref-alias dflt) "c"))
  (assert (eq (asql.sql:table-ref-only-p only) t))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_create_schema_struct_and_stmt_node_p(self):
        lisp = '''
(let* ((dflt (asql.sql:make-stmt-create-schema :name "myschema"))
       (child (asql.sql:make-stmt-create-table :name "t1" :columns nil :if-not-exists nil))
       (full (asql.sql:make-stmt-create-schema :name "s2"
                                               :if-not-exists t
                                               :authorization "alice"
                                               :elements (list child))))
  (assert (asql.sql:stmt-create-schema-p dflt))
  (assert (not (asql.sql:stmt-create-schema-p child)))
  (assert (not (asql.sql:stmt-create-schema-p (asql.sql:make-table-ref :name "t"))))
  (assert (equal (asql.sql:stmt-create-schema-name dflt) "myschema"))
  (assert (null (asql.sql:stmt-create-schema-if-not-exists dflt)))
  (assert (null (asql.sql:stmt-create-schema-authorization dflt)))
  (assert (null (asql.sql:stmt-create-schema-elements dflt)))
  (assert (equal (asql.sql:stmt-create-schema-name full) "s2"))
  (assert (eq (asql.sql:stmt-create-schema-if-not-exists full) t))
  (assert (equal (asql.sql:stmt-create-schema-authorization full) "alice"))
  (assert (equal (length (asql.sql:stmt-create-schema-elements full)) 1))
  (assert (eq (first (asql.sql:stmt-create-schema-elements full)) child))
  (assert (asql.sql:stmt-node-p dflt))
  (assert (asql.sql:stmt-node-p full))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")


if __name__ == "__main__":
    unittest.main()
