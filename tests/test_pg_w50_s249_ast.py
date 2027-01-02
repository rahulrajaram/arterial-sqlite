#!/usr/bin/env python3
"""Wave 50 Slice S249: AST support for CREATE SEQUENCE and index key-colls/key-opclasses.

Verifies directly via `arterial eval` (loading package/util/ast):
  - `stmt-create-sequence` struct has slots `(name temp if-not-exists options)`
    all defaulting to `nil`, is recognized by `stmt-node-p`, and exports all 7
    symbols (type, constructor, predicate, and 4 accessors) from `ASQL.SQL`.
  - `stmt-create-index` has optional `(key-colls nil)` and `(key-opclasses nil)`
    slots defaulting to `nil`, preserving backwards compatibility for existing
    callers, and exports `stmt-create-index-key-colls` and
    `stmt-create-index-key-opclasses` from `ASQL.SQL`.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW50S249Ast(unittest.TestCase):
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
       (names '("STMT-CREATE-SEQUENCE"
                "MAKE-STMT-CREATE-SEQUENCE"
                "STMT-CREATE-SEQUENCE-P"
                "STMT-CREATE-SEQUENCE-NAME"
                "STMT-CREATE-SEQUENCE-TEMP"
                "STMT-CREATE-SEQUENCE-IF-NOT-EXISTS"
                "STMT-CREATE-SEQUENCE-OPTIONS"
                "STMT-CREATE-INDEX-KEY-COLLS"
                "STMT-CREATE-INDEX-KEY-OPCLASSES"))
       (bad (loop for n in names
                  for status = (nth-value 1 (find-symbol n pkg))
                  unless (eq status :external)
                    collect (list n status))))
  (if bad
      (format t "BAD ~S~%" bad)
      (format t "OK ~D~%" (length names))))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK 9")

    def test_stmt_create_sequence_defaults_and_stmt_node_p(self):
        lisp = '''
(let* ((dflt (asql.sql:make-stmt-create-sequence))
       (full (asql.sql:make-stmt-create-sequence
               :name "s1"
               :temp t
               :if-not-exists t
               :options '((:increment . 2) (:start . 10))))
       (copied (asql.sql::copy-stmt-create-sequence full)))
  (assert (asql.sql:stmt-create-sequence-p dflt))
  (assert (asql.sql:stmt-create-sequence-p full))
  (assert (not (asql.sql:stmt-create-sequence-p (asql.sql:make-stmt-create-table :name "t"))))
  (assert (not (asql.sql:stmt-create-sequence-p (asql.sql:make-table-ref :name "s1"))))
  (assert (null (asql.sql:stmt-create-sequence-name dflt)))
  (assert (null (asql.sql:stmt-create-sequence-temp dflt)))
  (assert (null (asql.sql:stmt-create-sequence-if-not-exists dflt)))
  (assert (null (asql.sql:stmt-create-sequence-options dflt)))
  (assert (equal (asql.sql:stmt-create-sequence-name full) "s1"))
  (assert (eq (asql.sql:stmt-create-sequence-temp full) t))
  (assert (eq (asql.sql:stmt-create-sequence-if-not-exists full) t))
  (assert (equal (asql.sql:stmt-create-sequence-options full) '((:increment . 2) (:start . 10))))
  (assert (equal (asql.sql:stmt-create-sequence-name copied) "s1"))
  (assert (equal (asql.sql:stmt-create-sequence-options copied) '((:increment . 2) (:start . 10))))
  (assert (asql.sql:stmt-node-p dflt))
  (assert (asql.sql:stmt-node-p full))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_create_index_key_colls_and_opclasses(self):
        lisp = '''
(let* ((dflt (asql.sql:make-stmt-create-index
               :name "idx_dflt"
               :table "t"
               :columns '("a" "b")
               :unique nil
               :if-not-exists nil))
       (with-meta (asql.sql:make-stmt-create-index
                    :name "idx_meta"
                    :table "t"
                    :columns '("a" "b")
                    :unique t
                    :if-not-exists t
                    :key-colls '("C" nil)
                    :key-opclasses '(nil "text_pattern_ops")))
       (copied (asql.sql::copy-stmt-create-index with-meta)))
  (assert (asql.sql:stmt-create-index-p dflt))
  (assert (asql.sql:stmt-create-index-p with-meta))
  (assert (asql.sql:stmt-node-p dflt))
  (assert (asql.sql:stmt-node-p with-meta))
  (assert (equal (asql.sql:stmt-create-index-columns dflt) '("a" "b")))
  (assert (null (asql.sql:stmt-create-index-key-colls dflt)))
  (assert (null (asql.sql:stmt-create-index-key-opclasses dflt)))
  (assert (equal (asql.sql:stmt-create-index-key-colls with-meta) '("C" nil)))
  (assert (equal (asql.sql:stmt-create-index-key-opclasses with-meta) '(nil "text_pattern_ops")))
  (assert (equal (asql.sql:stmt-create-index-key-colls copied) '("C" nil)))
  (assert (equal (asql.sql:stmt-create-index-key-opclasses copied) '(nil "text_pattern_ops")))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")


if __name__ == "__main__":
    unittest.main()
