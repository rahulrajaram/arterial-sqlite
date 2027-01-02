#!/usr/bin/env python3
"""Wave 48 Slice S234: AST support for join-ref USING alias and SET CONSTRAINTS.

Verifies directly via `arterial eval` (loading package/util/ast):
  - `join-ref` has optional `(using-alias nil)` slot defaulting to `nil`,
    preserving backwards compatibility for existing callers, and exports
    `join-ref-using-alias` from `ASQL.SQL`.
  - `stmt-set-constraints` struct has slots `(names all-p deferred-p)` all
    defaulting to `nil`, is recognized by `stmt-node-p`, and exports all 6
    symbols (type, constructor, predicate, and 3 accessors) from `ASQL.SQL`.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW48S234Ast(unittest.TestCase):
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
       (names '("JOIN-REF-USING-ALIAS"
                "STMT-SET-CONSTRAINTS"
                "MAKE-STMT-SET-CONSTRAINTS"
                "STMT-SET-CONSTRAINTS-P"
                "STMT-SET-CONSTRAINTS-NAMES"
                "STMT-SET-CONSTRAINTS-ALL-P"
                "STMT-SET-CONSTRAINTS-DEFERRED-P"))
       (bad (loop for n in names
                  for status = (nth-value 1 (find-symbol n pkg))
                  unless (eq status :external)
                    collect (list n status))))
  (if bad
      (format t "BAD ~S~%" bad)
      (format t "OK ~D~%" (length names))))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK 7")

    def test_join_ref_using_alias_slot_and_defaults(self):
        lisp = '''
(let* ((l (asql.sql:make-table-ref :name "t1"))
       (r (asql.sql:make-table-ref :name "t2"))
       (dflt (asql.sql:make-join-ref :type :inner :left l :right r
                                     :on nil :using '("id") :natural nil))
       (aliased (asql.sql:make-join-ref :type :left :left l :right r
                                        :on nil :using '("a" "b") :natural nil
                                        :using-alias "j"))
       (copied (asql.sql::copy-join-ref aliased)))
  (assert (asql.sql:join-ref-p dflt))
  (assert (asql.sql:join-ref-p aliased))
  (assert (eq (asql.sql:join-ref-type dflt) :inner))
  (assert (equal (asql.sql:join-ref-using dflt) '("id")))
  (assert (null (asql.sql:join-ref-natural dflt)))
  (assert (null (asql.sql:join-ref-using-alias dflt)))
  (assert (equal (asql.sql:join-ref-using-alias aliased) "j"))
  (assert (equal (asql.sql:join-ref-using aliased) '("a" "b")))
  (assert (equal (asql.sql:join-ref-using-alias copied) "j"))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_set_constraints_struct_and_stmt_node_p(self):
        lisp = '''
(let* ((dflt (asql.sql:make-stmt-set-constraints))
       (all-def (asql.sql:make-stmt-set-constraints :names nil :all-p t :deferred-p t))
       (named-imm (asql.sql:make-stmt-set-constraints :names '("c1" "c2")
                                                      :all-p nil :deferred-p nil))
       (plain-set (asql.sql::make-stmt-set :name "x" :value "1")))
  (assert (asql.sql:stmt-set-constraints-p dflt))
  (assert (asql.sql:stmt-set-constraints-p all-def))
  (assert (asql.sql:stmt-set-constraints-p named-imm))
  (assert (not (asql.sql:stmt-set-constraints-p plain-set)))
  (assert (not (asql.sql:stmt-set-constraints-p (asql.sql:make-table-ref :name "t"))))
  (assert (null (asql.sql:stmt-set-constraints-names dflt)))
  (assert (null (asql.sql:stmt-set-constraints-all-p dflt)))
  (assert (null (asql.sql:stmt-set-constraints-deferred-p dflt)))
  (assert (null (asql.sql:stmt-set-constraints-names all-def)))
  (assert (eq (asql.sql:stmt-set-constraints-all-p all-def) t))
  (assert (eq (asql.sql:stmt-set-constraints-deferred-p all-def) t))
  (assert (equal (asql.sql:stmt-set-constraints-names named-imm) '("c1" "c2")))
  (assert (null (asql.sql:stmt-set-constraints-all-p named-imm)))
  (assert (null (asql.sql:stmt-set-constraints-deferred-p named-imm)))
  (assert (asql.sql:stmt-node-p dflt))
  (assert (asql.sql:stmt-node-p all-def))
  (assert (asql.sql:stmt-node-p named-imm))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")


if __name__ == "__main__":
    unittest.main()
