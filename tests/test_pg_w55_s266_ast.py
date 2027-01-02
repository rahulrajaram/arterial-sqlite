#!/usr/bin/env python3
"""Wave 55 Slice S266: AST support for Wave 56 PG clusters.

Verifies directly via `arterial eval` (loading package/util/ast):
  - All 31 symbols for `stmt-create-enum`, `stmt-create-operator`,
    `stmt-declare-cursor`, `stmt-merge`, and `stmt-alter-index` are exported
    as `:external` from `ASQL.SQL`.
  - Default slots are `nil`, keyword constructors populate slots accurately,
    copy constructors preserve slots, predicates distinguish types cleanly, and
    `stmt-node-p` recognizes every new statement struct.
  - Existing structs (`stmt-create-cast`, `stmt-create-type`,
    `stmt-create-index`) remain backward compatible.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW55S266Ast(unittest.TestCase):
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
       (names '("STMT-CREATE-ENUM"
                "MAKE-STMT-CREATE-ENUM"
                "STMT-CREATE-ENUM-P"
                "STMT-CREATE-ENUM-NAME"
                "STMT-CREATE-ENUM-LABELS"
                "STMT-CREATE-OPERATOR"
                "MAKE-STMT-CREATE-OPERATOR"
                "STMT-CREATE-OPERATOR-P"
                "STMT-CREATE-OPERATOR-NAME"
                "STMT-CREATE-OPERATOR-OPTIONS"
                "STMT-DECLARE-CURSOR"
                "MAKE-STMT-DECLARE-CURSOR"
                "STMT-DECLARE-CURSOR-P"
                "STMT-DECLARE-CURSOR-NAME"
                "STMT-DECLARE-CURSOR-OPTIONS"
                "STMT-DECLARE-CURSOR-QUERY"
                "STMT-MERGE"
                "MAKE-STMT-MERGE"
                "STMT-MERGE-P"
                "STMT-MERGE-TARGET"
                "STMT-MERGE-ALIAS"
                "STMT-MERGE-SOURCE"
                "STMT-MERGE-ON-EXPR"
                "STMT-MERGE-CLAUSES"
                "STMT-ALTER-INDEX"
                "MAKE-STMT-ALTER-INDEX"
                "STMT-ALTER-INDEX-P"
                "STMT-ALTER-INDEX-NAME"
                "STMT-ALTER-INDEX-ACTION"
                "STMT-ALTER-INDEX-ARGS"
                "STMT-ALTER-INDEX-IF-EXISTS"))
       (bad (loop for n in names
                  for status = (nth-value 1 (find-symbol n pkg))
                  unless (eq status :external)
                    collect (list n status))))
  (if bad
      (format t "BAD ~S~%" bad)
      (format t "OK ~D~%" (length names))))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK 31")

    def test_stmt_create_enum(self):
        lisp = '''
(let* ((d (asql.sql:make-stmt-create-enum))
       (e (asql.sql:make-stmt-create-enum
            :name "mood"
            :labels '("sad" "ok" "happy")))
       (ec (asql.sql::copy-stmt-create-enum e)))
  (assert (asql.sql:stmt-create-enum-p d))
  (assert (asql.sql:stmt-create-enum-p e))
  (assert (not (asql.sql:stmt-create-enum-p (asql.sql:make-stmt-create-operator))))
  (assert (null (asql.sql:stmt-create-enum-name d)))
  (assert (null (asql.sql:stmt-create-enum-labels d)))
  (assert (equal (asql.sql:stmt-create-enum-name e) "mood"))
  (assert (equal (asql.sql:stmt-create-enum-labels e) '("sad" "ok" "happy")))
  (assert (equal (asql.sql:stmt-create-enum-labels ec) '("sad" "ok" "happy")))
  (assert (asql.sql:stmt-node-p d))
  (assert (asql.sql:stmt-node-p e))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_create_operator(self):
        lisp = '''
(let* ((d (asql.sql:make-stmt-create-operator))
       (o (asql.sql:make-stmt-create-operator
            :name "==="
            :options '((:leftarg . "int4") (:rightarg . "int4") (:function . "int4eq"))))
       (oc (asql.sql::copy-stmt-create-operator o)))
  (assert (asql.sql:stmt-create-operator-p d))
  (assert (asql.sql:stmt-create-operator-p o))
  (assert (not (asql.sql:stmt-create-operator-p (asql.sql:make-stmt-create-enum))))
  (assert (null (asql.sql:stmt-create-operator-name d)))
  (assert (null (asql.sql:stmt-create-operator-options d)))
  (assert (equal (asql.sql:stmt-create-operator-name o) "==="))
  (assert (equal (asql.sql:stmt-create-operator-options o)
                 '((:leftarg . "int4") (:rightarg . "int4") (:function . "int4eq"))))
  (assert (equal (asql.sql:stmt-create-operator-name oc) "==="))
  (assert (asql.sql:stmt-node-p d))
  (assert (asql.sql:stmt-node-p o))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_declare_cursor(self):
        lisp = '''
(let* ((d (asql.sql:make-stmt-declare-cursor))
       (q (asql.sql:make-stmt-select))
       (c (asql.sql:make-stmt-declare-cursor
            :name "c1"
            :options '(:scroll :with-hold)
            :query q))
       (cc (asql.sql::copy-stmt-declare-cursor c)))
  (assert (asql.sql:stmt-declare-cursor-p d))
  (assert (asql.sql:stmt-declare-cursor-p c))
  (assert (not (asql.sql:stmt-declare-cursor-p (asql.sql:make-stmt-merge))))
  (assert (null (asql.sql:stmt-declare-cursor-name d)))
  (assert (null (asql.sql:stmt-declare-cursor-options d)))
  (assert (null (asql.sql:stmt-declare-cursor-query d)))
  (assert (equal (asql.sql:stmt-declare-cursor-name c) "c1"))
  (assert (equal (asql.sql:stmt-declare-cursor-options c) '(:scroll :with-hold)))
  (assert (eq (asql.sql:stmt-declare-cursor-query c) q))
  (assert (eq (asql.sql:stmt-declare-cursor-query cc) q))
  (assert (asql.sql:stmt-node-p d))
  (assert (asql.sql:stmt-node-p c))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_merge(self):
        lisp = '''
(let* ((d (asql.sql:make-stmt-merge))
       (src (asql.sql:make-table-ref :name "src" :alias "s"))
       (on-node (asql.sql:make-lit-expr :value 1))
       (clauses '((:matched :update ((("v" . nil))) nil)))
       (m (asql.sql:make-stmt-merge
            :target "tgt"
            :alias "t"
            :source src
            :on-expr on-node
            :clauses clauses))
       (mc (asql.sql::copy-stmt-merge m)))
  (assert (asql.sql:stmt-merge-p d))
  (assert (asql.sql:stmt-merge-p m))
  (assert (not (asql.sql:stmt-merge-p (asql.sql:make-stmt-alter-index))))
  (assert (null (asql.sql:stmt-merge-target d)))
  (assert (null (asql.sql:stmt-merge-alias d)))
  (assert (null (asql.sql:stmt-merge-source d)))
  (assert (null (asql.sql:stmt-merge-on-expr d)))
  (assert (null (asql.sql:stmt-merge-clauses d)))
  (assert (equal (asql.sql:stmt-merge-target m) "tgt"))
  (assert (equal (asql.sql:stmt-merge-alias m) "t"))
  (assert (eq (asql.sql:stmt-merge-source m) src))
  (assert (eq (asql.sql:stmt-merge-on-expr m) on-node))
  (assert (equal (asql.sql:stmt-merge-clauses m) clauses))
  (assert (equal (asql.sql:stmt-merge-target mc) "tgt"))
  (assert (asql.sql:stmt-node-p d))
  (assert (asql.sql:stmt-node-p m))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_alter_index(self):
        lisp = '''
(let* ((d (asql.sql:make-stmt-alter-index))
       (a (asql.sql:make-stmt-alter-index
            :name "idx_old"
            :action :rename-to
            :args '("idx_new")
            :if-exists t))
       (ac (asql.sql::copy-stmt-alter-index a)))
  (assert (asql.sql:stmt-alter-index-p d))
  (assert (asql.sql:stmt-alter-index-p a))
  (assert (not (asql.sql:stmt-alter-index-p (asql.sql:make-stmt-merge))))
  (assert (null (asql.sql:stmt-alter-index-name d)))
  (assert (null (asql.sql:stmt-alter-index-action d)))
  (assert (null (asql.sql:stmt-alter-index-args d)))
  (assert (null (asql.sql:stmt-alter-index-if-exists d)))
  (assert (equal (asql.sql:stmt-alter-index-name a) "idx_old"))
  (assert (eq (asql.sql:stmt-alter-index-action a) :rename-to))
  (assert (equal (asql.sql:stmt-alter-index-args a) '("idx_new")))
  (assert (eq (asql.sql:stmt-alter-index-if-exists a) t))
  (assert (equal (asql.sql:stmt-alter-index-name ac) "idx_old"))
  (assert (asql.sql:stmt-node-p d))
  (assert (asql.sql:stmt-node-p a))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_existing_structs_backward_compat(self):
        lisp = '''
(let ((ty (asql.sql:make-stmt-create-type
            :name "pair"
            :fields '(("a" . "int") ("b" . "text"))
            :temp nil
            :if-not-exists t))
      (ix (asql.sql:make-stmt-create-index
            :name "idx1"
            :table "t1"
            :columns '("a")
            :unique t
            :if-not-exists nil))
      (ca (asql.sql:make-stmt-create-cast
            :src-type "text"
            :dst-type "int4"
            :func "text_to_int4"
            :context :implicit
            :inout-p nil)))
  (assert (asql.sql:stmt-create-type-p ty))
  (assert (asql.sql:stmt-create-index-p ix))
  (assert (asql.sql:stmt-create-cast-p ca))
  (assert (asql.sql:stmt-node-p ty))
  (assert (asql.sql:stmt-node-p ix))
  (assert (asql.sql:stmt-node-p ca))
  (assert (equal (asql.sql:stmt-create-type-name ty) "pair"))
  (assert (eq (asql.sql:stmt-create-type-kind ty) :composite))
  (assert (equal (asql.sql:stmt-create-index-name ix) "idx1"))
  (assert (equal (asql.sql:stmt-create-cast-src-type ca) "text"))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")


if __name__ == "__main__":
    unittest.main()
