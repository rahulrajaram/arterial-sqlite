#!/usr/bin/env python3
"""Wave 53 Slice S259: AST support for PG GRANT/REVOKE, AGGREGATE, RULE, CAST.

Verifies directly via `arterial eval` (loading package/util/ast):
  - All 49 symbols for `stmt-grant`, `stmt-revoke`, `stmt-create-aggregate`,
    `stmt-create-rule`, `stmt-drop-rule`, and `stmt-create-cast` are exported
    as `:external` from `ASQL.SQL`.
  - Default slots are `nil`, keyword constructors populate slots accurately,
    copy constructors preserve slots, predicates distinguish types cleanly, and
    `stmt-node-p` recognizes every new statement struct.
  - `stmt-create-trigger` remains backward compatible with its existing 10 slots
    and constructor call shape.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW53S259Ast(unittest.TestCase):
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
       (names '("STMT-GRANT"
                "MAKE-STMT-GRANT"
                "STMT-GRANT-P"
                "STMT-GRANT-PRIVILEGES"
                "STMT-GRANT-OBJ-KIND"
                "STMT-GRANT-OBJECTS"
                "STMT-GRANT-GRANTEES"
                "STMT-GRANT-WITH-GRANT-OPTION"
                "STMT-REVOKE"
                "MAKE-STMT-REVOKE"
                "STMT-REVOKE-P"
                "STMT-REVOKE-PRIVILEGES"
                "STMT-REVOKE-OBJ-KIND"
                "STMT-REVOKE-OBJECTS"
                "STMT-REVOKE-GRANTEES"
                "STMT-REVOKE-GRANT-OPTION-FOR"
                "STMT-REVOKE-CASCADE-P"
                "STMT-CREATE-AGGREGATE"
                "MAKE-STMT-CREATE-AGGREGATE"
                "STMT-CREATE-AGGREGATE-P"
                "STMT-CREATE-AGGREGATE-NAME"
                "STMT-CREATE-AGGREGATE-ARGS"
                "STMT-CREATE-AGGREGATE-OPTIONS"
                "STMT-CREATE-AGGREGATE-OR-REPLACE"
                "STMT-CREATE-RULE"
                "MAKE-STMT-CREATE-RULE"
                "STMT-CREATE-RULE-P"
                "STMT-CREATE-RULE-NAME"
                "STMT-CREATE-RULE-TABLE"
                "STMT-CREATE-RULE-EVENT"
                "STMT-CREATE-RULE-WHERE-EXPR"
                "STMT-CREATE-RULE-INSTEAD-P"
                "STMT-CREATE-RULE-ACTIONS"
                "STMT-CREATE-RULE-OR-REPLACE"
                "STMT-DROP-RULE"
                "MAKE-STMT-DROP-RULE"
                "STMT-DROP-RULE-P"
                "STMT-DROP-RULE-NAME"
                "STMT-DROP-RULE-TABLE"
                "STMT-DROP-RULE-IF-EXISTS"
                "STMT-DROP-RULE-CASCADE-P"
                "STMT-CREATE-CAST"
                "MAKE-STMT-CREATE-CAST"
                "STMT-CREATE-CAST-P"
                "STMT-CREATE-CAST-SRC-TYPE"
                "STMT-CREATE-CAST-DST-TYPE"
                "STMT-CREATE-CAST-FUNC"
                "STMT-CREATE-CAST-CONTEXT"
                "STMT-CREATE-CAST-INOUT-P"))
       (bad (loop for n in names
                  for status = (nth-value 1 (find-symbol n pkg))
                  unless (eq status :external)
                    collect (list n status))))
  (if bad
      (format t "BAD ~S~%" bad)
      (format t "OK ~D~%" (length names))))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK 49")

    def test_stmt_grant_and_revoke(self):
        lisp = '''
(let* ((gd (asql.sql:make-stmt-grant))
       (g (asql.sql:make-stmt-grant
            :privileges '(:select :insert)
            :obj-kind :table
            :objects '("t1")
            :grantees '("reader")
            :with-grant-option t))
       (gc (asql.sql::copy-stmt-grant g))
       (rd (asql.sql:make-stmt-revoke))
       (r (asql.sql:make-stmt-revoke
            :privileges '(:all)
            :obj-kind :table
            :objects '("t1" "t2")
            :grantees '("reader")
            :grant-option-for t
            :cascade-p t))
       (rc (asql.sql::copy-stmt-revoke r)))
  (assert (asql.sql:stmt-grant-p gd))
  (assert (asql.sql:stmt-grant-p g))
  (assert (not (asql.sql:stmt-grant-p r)))
  (assert (asql.sql:stmt-revoke-p rd))
  (assert (asql.sql:stmt-revoke-p r))
  (assert (not (asql.sql:stmt-revoke-p g)))
  (assert (null (asql.sql:stmt-grant-privileges gd)))
  (assert (null (asql.sql:stmt-grant-obj-kind gd)))
  (assert (null (asql.sql:stmt-grant-objects gd)))
  (assert (null (asql.sql:stmt-grant-grantees gd)))
  (assert (null (asql.sql:stmt-grant-with-grant-option gd)))
  (assert (equal (asql.sql:stmt-grant-privileges g) '(:select :insert)))
  (assert (eq (asql.sql:stmt-grant-obj-kind g) :table))
  (assert (equal (asql.sql:stmt-grant-objects g) '("t1")))
  (assert (equal (asql.sql:stmt-grant-grantees g) '("reader")))
  (assert (eq (asql.sql:stmt-grant-with-grant-option g) t))
  (assert (equal (asql.sql:stmt-grant-objects gc) '("t1")))
  (assert (null (asql.sql:stmt-revoke-privileges rd)))
  (assert (null (asql.sql:stmt-revoke-obj-kind rd)))
  (assert (null (asql.sql:stmt-revoke-objects rd)))
  (assert (null (asql.sql:stmt-revoke-grantees rd)))
  (assert (null (asql.sql:stmt-revoke-grant-option-for rd)))
  (assert (null (asql.sql:stmt-revoke-cascade-p rd)))
  (assert (equal (asql.sql:stmt-revoke-privileges r) '(:all)))
  (assert (eq (asql.sql:stmt-revoke-obj-kind r) :table))
  (assert (equal (asql.sql:stmt-revoke-objects r) '("t1" "t2")))
  (assert (equal (asql.sql:stmt-revoke-grantees r) '("reader")))
  (assert (eq (asql.sql:stmt-revoke-grant-option-for r) t))
  (assert (eq (asql.sql:stmt-revoke-cascade-p r) t))
  (assert (eq (asql.sql:stmt-revoke-cascade-p rc) t))
  (assert (asql.sql:stmt-node-p gd))
  (assert (asql.sql:stmt-node-p g))
  (assert (asql.sql:stmt-node-p rd))
  (assert (asql.sql:stmt-node-p r))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_create_aggregate(self):
        lisp = '''
(let* ((d (asql.sql:make-stmt-create-aggregate))
       (a (asql.sql:make-stmt-create-aggregate
            :name "my_sum"
            :args '("int4")
            :options '((:sfunc . "int4pl") (:stype . "int4") (:initcond . "0"))
            :or-replace t))
       (ac (asql.sql::copy-stmt-create-aggregate a)))
  (assert (asql.sql:stmt-create-aggregate-p d))
  (assert (asql.sql:stmt-create-aggregate-p a))
  (assert (not (asql.sql:stmt-create-aggregate-p (asql.sql:make-stmt-create-role))))
  (assert (null (asql.sql:stmt-create-aggregate-name d)))
  (assert (null (asql.sql:stmt-create-aggregate-args d)))
  (assert (null (asql.sql:stmt-create-aggregate-options d)))
  (assert (null (asql.sql:stmt-create-aggregate-or-replace d)))
  (assert (equal (asql.sql:stmt-create-aggregate-name a) "my_sum"))
  (assert (equal (asql.sql:stmt-create-aggregate-args a) '("int4")))
  (assert (equal (asql.sql:stmt-create-aggregate-options a)
                 '((:sfunc . "int4pl") (:stype . "int4") (:initcond . "0"))))
  (assert (eq (asql.sql:stmt-create-aggregate-or-replace a) t))
  (assert (equal (asql.sql:stmt-create-aggregate-name ac) "my_sum"))
  (assert (asql.sql:stmt-node-p d))
  (assert (asql.sql:stmt-node-p a))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_create_and_drop_rule(self):
        lisp = '''
(let* ((cd (asql.sql:make-stmt-create-rule))
       (where-node (asql.sql:make-lit-expr :value 1))
       (act-node (asql.sql:make-stmt-delete :table "audit"))
       (c (asql.sql:make-stmt-create-rule
            :name "r_ins"
            :table "t1"
            :event :insert
            :where-expr where-node
            :instead-p t
            :actions (list act-node)
            :or-replace t))
       (cc (asql.sql::copy-stmt-create-rule c))
       (dd (asql.sql:make-stmt-drop-rule))
       (dr (asql.sql:make-stmt-drop-rule
             :name "r_ins"
             :table "t1"
             :if-exists t
             :cascade-p t))
       (drc (asql.sql::copy-stmt-drop-rule dr)))
  (assert (asql.sql:stmt-create-rule-p cd))
  (assert (asql.sql:stmt-create-rule-p c))
  (assert (not (asql.sql:stmt-create-rule-p dr)))
  (assert (asql.sql:stmt-drop-rule-p dd))
  (assert (asql.sql:stmt-drop-rule-p dr))
  (assert (not (asql.sql:stmt-drop-rule-p c)))
  (assert (null (asql.sql:stmt-create-rule-name cd)))
  (assert (null (asql.sql:stmt-create-rule-table cd)))
  (assert (null (asql.sql:stmt-create-rule-event cd)))
  (assert (null (asql.sql:stmt-create-rule-where-expr cd)))
  (assert (null (asql.sql:stmt-create-rule-instead-p cd)))
  (assert (null (asql.sql:stmt-create-rule-actions cd)))
  (assert (null (asql.sql:stmt-create-rule-or-replace cd)))
  (assert (equal (asql.sql:stmt-create-rule-name c) "r_ins"))
  (assert (equal (asql.sql:stmt-create-rule-table c) "t1"))
  (assert (eq (asql.sql:stmt-create-rule-event c) :insert))
  (assert (eq (asql.sql:stmt-create-rule-where-expr c) where-node))
  (assert (eq (asql.sql:stmt-create-rule-instead-p c) t))
  (assert (equal (asql.sql:stmt-create-rule-actions c) (list act-node)))
  (assert (eq (asql.sql:stmt-create-rule-or-replace c) t))
  (assert (equal (asql.sql:stmt-create-rule-name cc) "r_ins"))
  (assert (null (asql.sql:stmt-drop-rule-name dd)))
  (assert (null (asql.sql:stmt-drop-rule-table dd)))
  (assert (null (asql.sql:stmt-drop-rule-if-exists dd)))
  (assert (null (asql.sql:stmt-drop-rule-cascade-p dd)))
  (assert (equal (asql.sql:stmt-drop-rule-name dr) "r_ins"))
  (assert (equal (asql.sql:stmt-drop-rule-table dr) "t1"))
  (assert (eq (asql.sql:stmt-drop-rule-if-exists dr) t))
  (assert (eq (asql.sql:stmt-drop-rule-cascade-p dr) t))
  (assert (eq (asql.sql:stmt-drop-rule-cascade-p drc) t))
  (assert (asql.sql:stmt-node-p cd))
  (assert (asql.sql:stmt-node-p c))
  (assert (asql.sql:stmt-node-p dd))
  (assert (asql.sql:stmt-node-p dr))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_create_cast(self):
        lisp = '''
(let* ((d (asql.sql:make-stmt-create-cast))
       (c (asql.sql:make-stmt-create-cast
            :src-type "text"
            :dst-type "int4"
            :func "text_to_int4"
            :context :implicit
            :inout-p nil))
       (io (asql.sql:make-stmt-create-cast
             :src-type "my_a"
             :dst-type "my_b"
             :context :assignment
             :inout-p t))
       (cc (asql.sql::copy-stmt-create-cast c)))
  (assert (asql.sql:stmt-create-cast-p d))
  (assert (asql.sql:stmt-create-cast-p c))
  (assert (asql.sql:stmt-create-cast-p io))
  (assert (not (asql.sql:stmt-create-cast-p (asql.sql:make-stmt-create-rule))))
  (assert (null (asql.sql:stmt-create-cast-src-type d)))
  (assert (null (asql.sql:stmt-create-cast-dst-type d)))
  (assert (null (asql.sql:stmt-create-cast-func d)))
  (assert (null (asql.sql:stmt-create-cast-context d)))
  (assert (null (asql.sql:stmt-create-cast-inout-p d)))
  (assert (equal (asql.sql:stmt-create-cast-src-type c) "text"))
  (assert (equal (asql.sql:stmt-create-cast-dst-type c) "int4"))
  (assert (equal (asql.sql:stmt-create-cast-func c) "text_to_int4"))
  (assert (eq (asql.sql:stmt-create-cast-context c) :implicit))
  (assert (null (asql.sql:stmt-create-cast-inout-p c)))
  (assert (eq (asql.sql:stmt-create-cast-context io) :assignment))
  (assert (eq (asql.sql:stmt-create-cast-inout-p io) t))
  (assert (equal (asql.sql:stmt-create-cast-src-type cc) "text"))
  (assert (asql.sql:stmt-node-p d))
  (assert (asql.sql:stmt-node-p c))
  (assert (asql.sql:stmt-node-p io))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_create_trigger_backward_compat(self):
        lisp = '''
(let ((tr (asql.sql:make-stmt-create-trigger
            :name "tr1"
            :table "t1"
            :timing :after
            :event :insert
            :of-columns nil
            :when nil
            :body-stmts nil
            :body-text "CREATE TRIGGER tr1 ..."
            :temp t
            :if-not-exists t)))
  (assert (asql.sql:stmt-create-trigger-p tr))
  (assert (asql.sql:stmt-node-p tr))
  (assert (equal (asql.sql:stmt-create-trigger-name tr) "tr1"))
  (assert (equal (asql.sql:stmt-create-trigger-table tr) "t1"))
  (assert (eq (asql.sql:stmt-create-trigger-timing tr) :after))
  (assert (eq (asql.sql:stmt-create-trigger-event tr) :insert))
  (assert (null (asql.sql:stmt-create-trigger-of-columns tr)))
  (assert (null (asql.sql:stmt-create-trigger-when tr)))
  (assert (null (asql.sql:stmt-create-trigger-body-stmts tr)))
  (assert (equal (asql.sql:stmt-create-trigger-body-text tr) "CREATE TRIGGER tr1 ..."))
  (assert (eq (asql.sql:stmt-create-trigger-temp tr) t))
  (assert (eq (asql.sql:stmt-create-trigger-if-not-exists tr) t))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")


if __name__ == "__main__":
    unittest.main()
