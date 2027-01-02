#!/usr/bin/env python3
"""Wave 51 Slice S250: AST support for PG roles & auth statements.

Verifies directly via `arterial eval` (loading package/util/ast):
  - `stmt-create-role` struct has slots `(name options)` defaulting to `nil`,
    is recognized by `stmt-node-p`, and exports all 5 symbols from `ASQL.SQL`.
  - `stmt-drop-role` struct has slots `(names if-exists)` defaulting to `nil`,
    is recognized by `stmt-node-p`, and exports all 5 symbols from `ASQL.SQL`.
  - `stmt-set-role` struct has slots `(name kind reset-p)` defaulting to `nil`,
    where `kind` is `:role` or `:session-authorization` and `reset-p` is `t` for
    `RESET ROLE` / `RESET SESSION AUTHORIZATION`, is recognized by `stmt-node-p`,
    and exports all 6 symbols from `ASQL.SQL`.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW51S250Ast(unittest.TestCase):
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
       (names '("STMT-CREATE-ROLE"
                "MAKE-STMT-CREATE-ROLE"
                "STMT-CREATE-ROLE-P"
                "STMT-CREATE-ROLE-NAME"
                "STMT-CREATE-ROLE-OPTIONS"
                "STMT-DROP-ROLE"
                "MAKE-STMT-DROP-ROLE"
                "STMT-DROP-ROLE-P"
                "STMT-DROP-ROLE-NAMES"
                "STMT-DROP-ROLE-IF-EXISTS"
                "STMT-SET-ROLE"
                "MAKE-STMT-SET-ROLE"
                "STMT-SET-ROLE-P"
                "STMT-SET-ROLE-NAME"
                "STMT-SET-ROLE-KIND"
                "STMT-SET-ROLE-RESET-P"))
       (bad (loop for n in names
                  for status = (nth-value 1 (find-symbol n pkg))
                  unless (eq status :external)
                    collect (list n status))))
  (if bad
      (format t "BAD ~S~%" bad)
      (format t "OK ~D~%" (length names))))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK 16")

    def test_stmt_create_role_defaults_and_stmt_node_p(self):
        lisp = '''
(let* ((dflt (asql.sql:make-stmt-create-role))
       (full (asql.sql:make-stmt-create-role
               :name "app_user"
               :options '((:login . t) (:superuser . nil))))
       (copied (asql.sql::copy-stmt-create-role full)))
  (assert (asql.sql:stmt-create-role-p dflt))
  (assert (asql.sql:stmt-create-role-p full))
  (assert (not (asql.sql:stmt-create-role-p (asql.sql:make-stmt-drop-role))))
  (assert (not (asql.sql:stmt-create-role-p (asql.sql:make-table-ref :name "app_user"))))
  (assert (null (asql.sql:stmt-create-role-name dflt)))
  (assert (null (asql.sql:stmt-create-role-options dflt)))
  (assert (equal (asql.sql:stmt-create-role-name full) "app_user"))
  (assert (equal (asql.sql:stmt-create-role-options full) '((:login . t) (:superuser . nil))))
  (assert (equal (asql.sql:stmt-create-role-name copied) "app_user"))
  (assert (equal (asql.sql:stmt-create-role-options copied) '((:login . t) (:superuser . nil))))
  (assert (asql.sql:stmt-node-p dflt))
  (assert (asql.sql:stmt-node-p full))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_drop_role_defaults_and_stmt_node_p(self):
        lisp = '''
(let* ((dflt (asql.sql:make-stmt-drop-role))
       (full (asql.sql:make-stmt-drop-role
               :names '("r1" "r2")
               :if-exists t))
       (copied (asql.sql::copy-stmt-drop-role full)))
  (assert (asql.sql:stmt-drop-role-p dflt))
  (assert (asql.sql:stmt-drop-role-p full))
  (assert (not (asql.sql:stmt-drop-role-p (asql.sql:make-stmt-create-role))))
  (assert (not (asql.sql:stmt-drop-role-p (asql.sql:make-stmt-drop-schema))))
  (assert (null (asql.sql:stmt-drop-role-names dflt)))
  (assert (null (asql.sql:stmt-drop-role-if-exists dflt)))
  (assert (equal (asql.sql:stmt-drop-role-names full) '("r1" "r2")))
  (assert (eq (asql.sql:stmt-drop-role-if-exists full) t))
  (assert (equal (asql.sql:stmt-drop-role-names copied) '("r1" "r2")))
  (assert (eq (asql.sql:stmt-drop-role-if-exists copied) t))
  (assert (asql.sql:stmt-node-p dflt))
  (assert (asql.sql:stmt-node-p full))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_stmt_set_role_defaults_and_stmt_node_p(self):
        lisp = '''
(let* ((dflt (asql.sql:make-stmt-set-role))
       (set-r (asql.sql:make-stmt-set-role :name "reader" :kind :role :reset-p nil))
       (reset-sa (asql.sql:make-stmt-set-role :name nil :kind :session-authorization :reset-p t))
       (copied (asql.sql::copy-stmt-set-role set-r)))
  (assert (asql.sql:stmt-set-role-p dflt))
  (assert (asql.sql:stmt-set-role-p set-r))
  (assert (asql.sql:stmt-set-role-p reset-sa))
  (assert (not (asql.sql:stmt-set-role-p (asql.sql::make-stmt-set))))
  (assert (not (asql.sql:stmt-set-role-p (asql.sql::make-stmt-reset))))
  (assert (null (asql.sql:stmt-set-role-name dflt)))
  (assert (null (asql.sql:stmt-set-role-kind dflt)))
  (assert (null (asql.sql:stmt-set-role-reset-p dflt)))
  (assert (equal (asql.sql:stmt-set-role-name set-r) "reader"))
  (assert (eq (asql.sql:stmt-set-role-kind set-r) :role))
  (assert (null (asql.sql:stmt-set-role-reset-p set-r)))
  (assert (null (asql.sql:stmt-set-role-name reset-sa)))
  (assert (eq (asql.sql:stmt-set-role-kind reset-sa) :session-authorization))
  (assert (eq (asql.sql:stmt-set-role-reset-p reset-sa) t))
  (assert (equal (asql.sql:stmt-set-role-name copied) "reader"))
  (assert (eq (asql.sql:stmt-set-role-kind copied) :role))
  (assert (asql.sql:stmt-node-p dflt))
  (assert (asql.sql:stmt-node-p set-r))
  (assert (asql.sql:stmt-node-p reset-sa))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")


if __name__ == "__main__":
    unittest.main()
