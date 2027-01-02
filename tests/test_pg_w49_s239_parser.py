#!/usr/bin/env python3
"""Wave 49 Slice S239: Parser support for SET CONSTRAINTS, JOIN USING AS alias,
and PG boolean typing on IS TRUE / IS FALSE / IS NOT TRUE / IS NOT FALSE.
"""
import os
import subprocess
import unittest


def _arterial_bin():
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


class TestPgW49S239Parser(unittest.TestCase):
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

    def test_set_constraints_pg_ast(self):
        lisp = '''
(let ((asql.util:*sql-dialect* :postgres))
  (flet ((check-sc (sql exp-names exp-all exp-def)
           (let ((st (asql.sql:parse-sql sql)))
             (assert (asql.sql:stmt-set-constraints-p st))
             (assert (asql.sql:stmt-node-p st))
             (assert (equal (asql.sql:stmt-set-constraints-names st) exp-names))
             (assert (eq (asql.sql:stmt-set-constraints-all-p st) exp-all))
             (assert (eq (asql.sql:stmt-set-constraints-deferred-p st) exp-def)))))
    (check-sc "SET CONSTRAINTS ALL DEFERRED" nil t t)
    (check-sc "SET CONSTRAINTS ALL IMMEDIATE" nil t nil)
    (check-sc "SET CONSTRAINTS unique_tbl_i_key DEFERRED"
              '("unique_tbl_i_key") nil t)
    (check-sc "SET CONSTRAINTS s.cname IMMEDIATE"
              '("s.cname") nil nil)
    (check-sc "SET CONSTRAINTS c1, s.c2 DEFERRED"
              '("c1" "s.c2") nil t)
    (check-sc "SET CONSTRAINTS \\"all\\" DEFERRED"
              '("all") nil t)
    (check-sc "SET CONSTRAINTS \\"deferred\\" IMMEDIATE"
              '("deferred") nil nil)
    (check-sc "SET CONSTRAINTS \\"S\\".\\"CName\\" DEFERRED"
              '("s.cname") nil t)
    (check-sc "SET CONSTRAINTS parted_uniq_tbl_i_key DEFERRED"
              '("parted_uniq_tbl_i_key") nil t)
    (check-sc "SET CONSTRAINTS s.deferred DEFERRED"
              '("s.deferred") nil t))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_set_constraints_errors_and_sqlite_rejection(self):
        lisp = '''
(flet ((expect-code (dialect sql want)
         (let ((asql.util:*sql-dialect* dialect)
               (got nil))
           (handler-case
               (progn (asql.sql:parse-sql sql) (setq got :ok))
             (asql.util:sql-syntax-error (e)
               (setq got (asql.util:asql-error-code e)))
             (asql.util:sql-unsupported-error (e)
               (setq got (asql.util:asql-error-code e))))
           (unless (equal got want)
             (error "For dialect=~S sql=~S expected ~S got ~S"
                    dialect sql want got)))))
  (dolist (sql '("SET CONSTRAINTS ALL"
                 "SET CONSTRAINTS c1"
                 "SET CONSTRAINTS ALL BOGUS"
                 "SET CONSTRAINTS"
                 "SET CONSTRAINTS ;"
                 "SET CONSTRAINTS DEFERRED"
                 "SET CONSTRAINTS IMMEDIATE"
                 "SET CONSTRAINTS DEFERRED DEFERRED"
                 "SET CONSTRAINTS c1, DEFERRED"
                 "SET CONSTRAINTS c1, ;"
                 "SET CONSTRAINTS ALL, c1 DEFERRED"
                 "SET CONSTRAINTS ALL.foo DEFERRED"
                 "SET CONSTRAINTS s.c1.c2 DEFERRED"
                 "SET CONSTRAINTS ALL DEFERRED EXTRA"))
    (expect-code :postgres sql "42601"))
  (dolist (sql '("SET CONSTRAINTS ALL DEFERRED"
                 "SET CONSTRAINTS c1 IMMEDIATE"))
    (expect-code :sqlite sql "42601"))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_join_using_alias_pg_ast(self):
        lisp = '''
(let ((asql.util:*sql-dialect* :postgres))
  (flet ((from-of (sql)
           (asql.sql:stmt-select-from (asql.sql:parse-sql sql))))
    (let ((jf (from-of "SELECT * FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE J1_TBL.t = 'one'")))
      (assert (asql.sql:join-ref-p jf))
      (assert (eq (asql.sql:join-ref-type jf) :inner))
      (assert (equal (asql.sql:join-ref-using jf) '("i")))
      (assert (equal (asql.sql:join-ref-using-alias jf) "x"))
      (assert (null (asql.sql:join-ref-natural jf))))
    (let ((jf (from-of "SELECT * FROM J1_TBL LEFT JOIN J2_TBL USING (i, j) AS x")))
      (assert (eq (asql.sql:join-ref-type jf) :left))
      (assert (equal (asql.sql:join-ref-using jf) '("i" "j")))
      (assert (equal (asql.sql:join-ref-using-alias jf) "x")))
    (let ((jf (from-of "SELECT * FROM J1_TBL JOIN J2_TBL USING (i) AS \\"X\\"")))
      ;; lexer.lisp lower-cases :qident values
      (assert (equal (asql.sql:join-ref-using-alias jf) "x")))
    (dolist (sql '("SELECT * FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE x.i = 1"
                   "SELECT * FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE x.t = 'one'"
                   "SELECT x.* FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE J1_TBL.t = 'one'"
                   "SELECT ROW(x.*) FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE J1_TBL.t = 'one'"
                   "SELECT row_to_json(x.*) FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE J1_TBL.t = 'one'"))
      (let ((jf (from-of sql)))
        (assert (asql.sql:join-ref-p jf))
        (assert (equal (asql.sql:join-ref-using jf) '("i")))
        (assert (equal (asql.sql:join-ref-using-alias jf) "x"))))
    (let ((jf (from-of "SELECT * FROM J1_TBL JOIN J2_TBL USING (i)")))
      (assert (null (asql.sql:join-ref-using-alias jf))))
    (let ((jf (from-of "SELECT * FROM a JOIN b USING (i) AS ab JOIN c USING (j) AS abc")))
      (assert (asql.sql:join-ref-p jf))
      (assert (equal (asql.sql:join-ref-using-alias jf) "abc"))
      (assert (equal (asql.sql:join-ref-using-alias (asql.sql:join-ref-left jf)) "ab")))
    ;; join.sql:136 parses into join-ref (duplicate alias a1 is semantic)
    (let ((jf (from-of "SELECT * FROM J1_TBL a1 JOIN J2_TBL a2 USING (i) AS a1")))
      (assert (asql.sql:join-ref-p jf))
      (assert (equal (asql.sql:table-ref-alias (asql.sql:join-ref-left jf)) "a1"))
      (assert (equal (asql.sql:table-ref-alias (asql.sql:join-ref-right jf)) "a2"))
      (assert (equal (asql.sql:join-ref-using-alias jf) "a1"))))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_join_using_alias_errors_and_sqlite_parity(self):
        lisp = '''
(flet ((expect-code (dialect sql want)
         (let ((asql.util:*sql-dialect* dialect)
               (got nil))
           (handler-case
               (progn (asql.sql:parse-sql sql) (setq got :ok))
             (asql.util:sql-syntax-error (e)
               (setq got (asql.util:asql-error-code e)))
             (asql.util:sql-unsupported-error (e)
               (setq got (asql.util:asql-error-code e))))
           (unless (equal got want)
             (error "For dialect=~S sql=~S expected ~S got ~S"
                    dialect sql want got)))))
  (expect-code :postgres "SELECT * FROM t1 NATURAL JOIN t2 USING (i) AS x" "42601")
  (expect-code :postgres "SELECT * FROM t1 JOIN t2 USING (i) AS" "42601")
  (expect-code :postgres "SELECT * FROM t1 JOIN t2 USING () AS x" "42601")
  ;; join.sql:135 outer alias on parenthesized join still hits 0A000 because
  ;; join-ref has no outer alias slot separate from using-alias.
  (expect-code :postgres
               "SELECT * FROM (J1_TBL JOIN J2_TBL USING (i) AS x) AS xx WHERE x.i = 1"
               "0A000")
  (expect-code :sqlite "SELECT * FROM t1 JOIN t2 USING (id) AS j" "42601")
  (let ((asql.util:*sql-dialect* :sqlite))
    (let ((jf (asql.sql:stmt-select-from
               (asql.sql:parse-sql "SELECT * FROM t1 JOIN t2 USING (id)"))))
      (assert (asql.sql:join-ref-p jf))
      (assert (null (asql.sql:join-ref-using-alias jf)))))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")

    def test_is_true_false_bool_p_by_dialect(self):
        lisp = '''
(flet ((check-expr (dialect sql exp-then exp-else exp-bool-p)
         (let* ((asql.util:*sql-dialect* dialect)
                (e (asql.sql:parse-expr-string sql)))
           (assert (asql.sql:case-expr-p e))
           (let ((then-v (cdr (first (asql.sql:case-expr-whens e))))
                 (else-v (asql.sql:case-expr-else e)))
             (assert (asql.sql:lit-expr-p then-v))
             (assert (asql.sql:lit-expr-p else-v))
             (assert (eql (asql.sql:lit-expr-value then-v) exp-then))
             (assert (eql (asql.sql:lit-expr-value else-v) exp-else))
             (assert (eq (not (null (asql.sql:lit-expr-bool-p then-v))) exp-bool-p))
             (assert (eq (not (null (asql.sql:lit-expr-bool-p else-v))) exp-bool-p))))))
  (check-expr :postgres "b IS TRUE" 1 0 t)
  (check-expr :postgres "b IS NOT TRUE" 0 1 t)
  (check-expr :postgres "b IS FALSE" 1 0 t)
  (check-expr :postgres "b IS NOT FALSE" 0 1 t)
  (check-expr :sqlite "b IS TRUE" 1 0 nil)
  (check-expr :sqlite "b IS NOT TRUE" 0 1 nil)
  (check-expr :sqlite "b IS FALSE" 1 0 nil)
  (check-expr :sqlite "b IS NOT FALSE" 0 1 nil)
  (let ((asql.util:*sql-dialect* :postgres))
    (assert (asql.sql:is-null-expr-p (asql.sql:parse-expr-string "b IS UNKNOWN")))
    (assert (asql.sql:is-null-expr-p (asql.sql:parse-expr-string "b IS NOT UNKNOWN"))))
  (format t "OK~%"))
'''
        self.assertEqual(self._eval_lisp(lisp), "OK")


if __name__ == "__main__":
    unittest.main()
