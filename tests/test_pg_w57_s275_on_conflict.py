#!/usr/bin/env python3
"""Wave 57 S275 tests: ON CONFLICT ON CONSTRAINT target resolution and
UNIQUE NULLS NOT DISTINCT DO UPDATE handling in PG dialect.

Sets `stmt-insert-upsert-target` to `(:constraint "<name>")` directly on parsed
`stmt-insert` AST nodes so this suite runs independently before S273 parser merges.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_test(body: str, dialect: str = "pg") -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    driver = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let* ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'       (db (open-db ":memory:")))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (ex (sql) (exec-statement-1 db (p1 sql) nil))\n'
        f'         (rows (sql) (result-rows (ex sql)))\n'
        f'         (ins-con (sql cname)\n'
        f'           (let ((st (p1 sql)))\n'
        f'             (setf (asql.sql::stmt-insert-upsert-target st)\n'
        f'                   (list :constraint cname))\n'
        f'             (exec-statement-1 db st nil)))\n'
        f'         (assert-true (cond msg)\n'
        f'           (unless cond (error "ASSERT-TRUE failed: ~A" msg)))\n'
        f'         (assert-eq (a b msg)\n'
        f'           (unless (equalp a b) (error "ASSERT-EQ failed (~A): got ~S, expected ~S" msg a b)))\n'
        f'         (assert-err (fn code msg)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-ERR failed (~A): no error raised" msg))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (unless (string= (asql-error-code e) code)\n'
        f'                 (error "ASSERT-ERR failed (~A): got ~A (~A), expected ~A"\n'
        f'                        msg (asql-error-code e) (asql-error-message e) code))))))\n'
        f'  (declare (ignorable #\'p1 #\'ex #\'rows #\'ins-con #\'assert-true #\'assert-eq #\'assert-err))\n'
        f'{body}\n'
        f'  (format t "OK~%")))\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=85,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


class TestPgW57S275OnConflict(unittest.TestCase):
    def test_named_and_default_pk_and_unique_constraints(self) -> None:
        out = _run_test(
            """
            ;; Explicit named PK + explicit named composite UNIQUE
            (ex "CREATE TABLE t1 (id INT, a INT, b INT, v TEXT)")
            (ex "ALTER TABLE t1 ADD CONSTRAINT pk_t1 PRIMARY KEY (id)")
            (ex "ALTER TABLE t1 ADD CONSTRAINT uq_t1_ab UNIQUE (a, b)")
            (ex "INSERT INTO t1 VALUES (1, 10, 20, 'init')")

            ;; Named PK: DO NOTHING and DO UPDATE
            (let ((r (ins-con "INSERT INTO t1 VALUES (1, 99, 99, 'skip') ON CONFLICT DO NOTHING" "pk_t1")))
              (assert-eq (result-tag r) "INSERT 0 0" "pk_t1 do nothing tag"))
            (let ((r (ins-con "INSERT INTO t1 VALUES (1, 10, 20, 'upd') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v" "pk_t1")))
              (assert-eq (result-tag r) "INSERT 0 1" "pk_t1 do update tag"))
            (assert-eq (rows "SELECT id, a, b, v FROM t1") '((1 10 20 "upd")) "after pk_t1 update")

            ;; Fabricated default names are rejected after explicitly naming constraints
            (assert-err (lambda () (ins-con "INSERT INTO t1 VALUES (1, 99, 99, 'x') ON CONFLICT DO NOTHING" "t1_pkey"))
                        "42704" "fabricated t1_pkey rejected after explicit pk_t1")
            (assert-err (lambda () (ins-con "INSERT INTO t1 VALUES (2, 10, 20, 'x') ON CONFLICT DO NOTHING" "t1_a_b_key"))
                        "42704" "fabricated t1_a_b_key rejected after explicit uq_t1_ab")

            ;; Named composite UNIQUE: DO NOTHING and DO UPDATE
            (let ((r (ins-con "INSERT INTO t1 VALUES (2, 10, 20, 'skip2') ON CONFLICT DO NOTHING" "uq_t1_ab")))
              (assert-eq (result-tag r) "INSERT 0 0" "uq_t1_ab do nothing tag"))
            (let ((r (ins-con "INSERT INTO t1 VALUES (2, 10, 20, 'upd2') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v" "uq_t1_ab")))
              (assert-eq (result-tag r) "INSERT 0 1" "uq_t1_ab do update tag"))
            (assert-eq (rows "SELECT id, a, b, v FROM t1") '((1 10 20 "upd2")) "after uq_t1_ab update")

            ;; Default PG names: t2_pkey, t2_u_key, t2_a_b_key
            (ex "CREATE TABLE t2 (id INT PRIMARY KEY, u INT UNIQUE, a INT, b INT, v TEXT, UNIQUE (a, b))")
            (ex "INSERT INTO t2 VALUES (1, 10, 2, 3, 'x')")
            (ins-con "INSERT INTO t2 VALUES (1, 99, 8, 9, 'pk') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v" "t2_pkey")
            (assert-eq (rows "SELECT v FROM t2 WHERE id = 1") '(("pk")) "default t2_pkey")
            (ins-con "INSERT INTO t2 VALUES (9, 10, 8, 9, 'u') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v" "t2_u_key")
            (assert-eq (rows "SELECT v FROM t2 WHERE id = 1") '(("u")) "default t2_u_key")
            (ins-con "INSERT INTO t2 VALUES (9, 99, 2, 3, 'ab') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v" "t2_a_b_key")
            (assert-eq (rows "SELECT v FROM t2 WHERE id = 1") '(("ab")) "default t2_a_b_key")

            ;; Exact case sensitivity at the catalog/resolver level (matching PG 17.12).
            ;; Register directly because the parser/lexer currently lowercases :qident
            ;; ("MixedCase" -> "mixedcase") on ALTER TABLE ADD CONSTRAINT.
            (ex "CREATE TABLE t3 (id INT, v TEXT)")
            (let ((t3 (require-table db "t3")))
              (push (list "id") (asql-table-uniques t3))
              (%register-table-constraint db t3 "MixedCase" :unique (first (asql-table-uniques t3)))
              (ex "INSERT INTO t3 VALUES (1, 'a')")
              (ins-con "INSERT INTO t3 VALUES (1, 'b') ON CONFLICT DO NOTHING" "MixedCase")
              (assert-eq (rows "SELECT v FROM t3") '(("a")) "exact MixedCase matched")
              (assert-err (lambda () (ins-con "INSERT INTO t3 VALUES (1, 'c') ON CONFLICT DO NOTHING" "mixedcase"))
                          "42704" "wrong-case mixedcase rejected against MixedCase"))

            ;; Schema isolation: same base table name in two schemas
            (ex "CREATE SCHEMA s1")
            (ex "CREATE SCHEMA s2")
            (ex "CREATE TABLE s1.dup (id INT, v TEXT)")
            (ex "CREATE TABLE s2.dup (id INT, v TEXT)")
            (ex "ALTER TABLE s1.dup ADD CONSTRAINT uq_s1_dup UNIQUE (id)")
            (ex "ALTER TABLE s2.dup ADD CONSTRAINT uq_s2_dup UNIQUE (id)")
            (ex "INSERT INTO s1.dup VALUES (1, 'one')")
            (ex "INSERT INTO s2.dup VALUES (1, 'two')")
            (ins-con "INSERT INTO s1.dup VALUES (1, 'one-u') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v" "uq_s1_dup")
            (assert-eq (rows "SELECT v FROM s1.dup") '(("one-u")) "s1.dup updated via uq_s1_dup")
            (assert-eq (rows "SELECT v FROM s2.dup") '(("two")) "s2.dup untouched")
            (assert-err (lambda () (ins-con "INSERT INTO s2.dup VALUES (1, 'x') ON CONFLICT DO NOTHING" "uq_s1_dup"))
                        "42704" "s1 constraint not visible on s2.dup")
            """
        )
        self.assertIn("OK", out)

    def test_standalone_unique_indexes_rejected_for_on_constraint(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE tix (id INT PRIMARY KEY, k INT, s TEXT, v TEXT)")
            (ex "CREATE UNIQUE INDEX ix_plain ON tix (k)")
            (ex "CREATE UNIQUE INDEX ix_partial ON tix (s) WHERE k > 0")
            (ex "CREATE UNIQUE INDEX ix_expr ON tix (lower(s))")
            (ex "INSERT INTO tix VALUES (1, 10, 'Foo', 'init')")

            ;; PG 17.12: ON CONFLICT ON CONSTRAINT resolves only pg_constraint, never standalone indexes
            (dolist (ixname '("ix_plain" "ix_partial" "ix_expr"))
              (handler-case
                  (progn
                    (ins-con "INSERT INTO tix VALUES (2, 10, 'Foo', 'skip') ON CONFLICT DO NOTHING" ixname)
                    (error "expected 42704 for standalone index ~A" ixname))
                (sql-runtime-error (e)
                  (assert-eq (asql-error-code e) "42704" ixname)
                  (assert-true (search (format nil "constraint \\"~A\\" for table \\"tix\\" does not exist" ixname)
                                       (asql-error-message e))
                               (format nil "42704 message for ~A" ixname)))))

            ;; Positive control: standalone unique indexes still infer via :target-elems
            (let ((st (p1 "INSERT INTO tix VALUES (2, 10, 'Bar', 'upd-k') ON CONFLICT (k) DO UPDATE SET v = EXCLUDED.v RETURNING id, v")))
              (let ((r (exec-statement-1 db st nil)))
                (assert-eq (result-rows r) '((1 "upd-k")) "column inference still matches ix_plain")))
            (let ((st (p1 "INSERT INTO tix VALUES (3, -1, 'FOO', 'upd-expr') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v RETURNING id, v")))
              (setf (asql.sql::stmt-insert-upsert-target st)
                    (list :target-elems
                          (list (list :expr (asql.sql::make-func-expr
                                             :name "lower"
                                             :args (list (asql.sql::make-col-expr :name "s")))
                                      :collation nil
                                      :opclass nil))
                          :where nil))
              (let ((r (exec-statement-1 db st nil)))
                (assert-eq (result-rows r) '((1 "upd-expr")) ":target-elems still matches ix_expr")))
            """
        )
        self.assertIn("OK", out)

    def test_unique_nulls_not_distinct_do_nothing_and_do_update(self) -> None:
        out = _run_test(
            """
            ;; Named UNIQUE NULLS NOT DISTINCT via ALTER TABLE
            (ex "CREATE TABLE tnnd (id INT, n INT, v TEXT)")
            (ex "ALTER TABLE tnnd ADD CONSTRAINT uq_tnnd UNIQUE NULLS NOT DISTINCT (n)")
            (ex "INSERT INTO tnnd VALUES (1, NULL, 'first')")

            (let ((r (ins-con "INSERT INTO tnnd VALUES (2, NULL, 'skip') ON CONFLICT DO NOTHING" "uq_tnnd")))
              (assert-eq (result-tag r) "INSERT 0 0" "nnd on constraint do nothing"))
            (let ((r (ins-con "INSERT INTO tnnd VALUES (2, NULL, 'upd') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v RETURNING id, n, v" "uq_tnnd")))
              (assert-eq (result-tag r) "INSERT 0 1" "nnd on constraint do update tag")
              (assert-eq (result-rows r) '((1 :sql-null "upd")) "nnd on constraint do update returning"))
            (assert-eq (rows "SELECT id, n, v FROM tnnd") '((1 :sql-null "upd")) "nnd single row updated")

            ;; DO UPDATE WHERE false RETURNING yields 0 rows and leaves existing row unchanged
            (let ((r (ins-con "INSERT INTO tnnd VALUES (3, NULL, 'where-skip') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v WHERE tnnd.v = 'nope' RETURNING id, n, v" "uq_tnnd")))
              (assert-eq (result-tag r) "INSERT 0 0" "nnd do update where false tag")
              (assert-eq (result-rows r) nil "nnd do update where false returning 0 rows"))
            (assert-eq (rows "SELECT id, n, v FROM tnnd") '((1 :sql-null "upd")) "nnd unchanged after where false")

            ;; Self-conflict on NULL in one DO UPDATE statement raises 21000 and preserves original row
            (assert-err
             (lambda ()
               (ins-con "INSERT INTO tnnd VALUES (4, NULL, 'a'), (5, NULL, 'b') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v" "uq_tnnd"))
             "21000" "nnd self-conflict in DO UPDATE")
            (assert-eq (rows "SELECT id, n, v FROM tnnd") '((1 :sql-null "upd")) "original row preserved after 21000")

            ;; Two conflicting NULL candidates against an initially empty table raise 21000 and roll back
            (ex "CREATE TABLE tnnd_empty (id INT, n INT, v TEXT)")
            (ex "ALTER TABLE tnnd_empty ADD CONSTRAINT uq_tnnd_empty UNIQUE NULLS NOT DISTINCT (n)")
            (assert-err
             (lambda ()
               (ins-con "INSERT INTO tnnd_empty VALUES (1, NULL, 'a'), (2, NULL, 'b') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v" "uq_tnnd_empty"))
             "21000" "two conflicting NULL candidates on empty table")
            (assert-eq (rows "SELECT id, n, v FROM tnnd_empty") nil "empty table stays empty after 21000")

            ;; Composite UNIQUE NULLS NOT DISTINCT
            (ex "CREATE TABLE tnnd_comp (a INT, b INT, v TEXT)")
            (ex "ALTER TABLE tnnd_comp ADD CONSTRAINT uq_tnnd_comp UNIQUE NULLS NOT DISTINCT (a, b)")
            (ex "INSERT INTO tnnd_comp VALUES (1, NULL, 'orig')")
            ;; (1, NULL) conflicts with (1, NULL)
            (let ((r (ins-con "INSERT INTO tnnd_comp VALUES (1, NULL, 'upd') ON CONFLICT (a) DO UPDATE SET v = EXCLUDED.v" "uq_tnnd_comp")))
              (assert-eq (result-tag r) "INSERT 0 1" "composite NND (1, NULL) updates"))
            ;; (2, NULL), (1, 5), (NULL, NULL) do NOT conflict with (1, NULL)
            (ins-con "INSERT INTO tnnd_comp VALUES (2, NULL, 'two') ON CONFLICT (a) DO UPDATE SET v = EXCLUDED.v" "uq_tnnd_comp")
            (ins-con "INSERT INTO tnnd_comp VALUES (1, 5, 'five') ON CONFLICT (a) DO UPDATE SET v = EXCLUDED.v" "uq_tnnd_comp")
            (ins-con "INSERT INTO tnnd_comp VALUES (NULL, NULL, 'both-null') ON CONFLICT (a) DO UPDATE SET v = EXCLUDED.v" "uq_tnnd_comp")
            (assert-eq (rows "SELECT a, b, v FROM tnnd_comp ORDER BY v")
                       '((:sql-null :sql-null "both-null")
                         (1 5 "five")
                         (2 :sql-null "two")
                         (1 :sql-null "upd"))
                       "composite NND rows")

            ;; Column inference ON CONFLICT (n) DO UPDATE against CREATE TABLE UNIQUE NULLS NOT DISTINCT
            (ex "CREATE TABLE tnnd2 (n INT, v INT, UNIQUE NULLS NOT DISTINCT (n))")
            (ex "INSERT INTO tnnd2 VALUES (NULL, 1)")
            (let ((r (ex "INSERT INTO tnnd2 VALUES (NULL, 2) ON CONFLICT (n) DO UPDATE SET v = EXCLUDED.v RETURNING n, v")))
              (assert-eq (result-rows r) '((:sql-null 2)) "nnd column target do update"))
            (assert-eq (rows "SELECT n, v FROM tnnd2") '((:sql-null 2)) "nnd2 updated")

            ;; Mixed constraints sharing columns: uq_plain (NULLS DISTINCT) + uq_nnd (NULLS NOT DISTINCT)
            (ex "CREATE TABLE tmix (k INT, v INT)")
            (ex "ALTER TABLE tmix ADD CONSTRAINT uq_plain UNIQUE (k)")
            (ex "ALTER TABLE tmix ADD CONSTRAINT uq_nnd UNIQUE NULLS NOT DISTINCT (k)")
            (ex "INSERT INTO tmix VALUES (NULL, 1)")
            ;; Targeting uq_plain must NOT match NULL via uq_nnd; post-insert NND check raises 23505
            (assert-err
             (lambda ()
               (ins-con "INSERT INTO tmix VALUES (NULL, 2) ON CONFLICT (k) DO UPDATE SET v = EXCLUDED.v" "uq_plain"))
             "23505" "uq_plain must not absorb uq_nnd NULL conflict")
            (assert-eq (rows "SELECT k, v FROM tmix") '((:sql-null 1)) "tmix unchanged after uq_plain 23505")
            ;; Targeting uq_nnd DOES match NULL and updates the existing row
            (let ((r (ins-con "INSERT INTO tmix VALUES (NULL, 2) ON CONFLICT (k) DO UPDATE SET v = EXCLUDED.v RETURNING k, v" "uq_nnd")))
              (assert-eq (result-rows r) '((:sql-null 2)) "uq_nnd updates NULL conflict"))
            (assert-eq (rows "SELECT k, v FROM tmix") '((:sql-null 2)) "tmix updated via uq_nnd")

            ;; Negative control: plain UNIQUE (NULLS DISTINCT) does NOT treat NULL as conflicting
            (ex "CREATE TABLE tplain (id INT, n INT, v TEXT)")
            (ex "ALTER TABLE tplain ADD CONSTRAINT uq_plain_only UNIQUE (n)")
            (ex "INSERT INTO tplain VALUES (1, NULL, 'a')")
            (ins-con "INSERT INTO tplain VALUES (2, NULL, 'b') ON CONFLICT (id) DO UPDATE SET v = EXCLUDED.v" "uq_plain_only")
            (assert-eq (rows "SELECT id, n, v FROM tplain ORDER BY id") '((1 :sql-null "a") (2 :sql-null "b")) "plain unique keeps both NULL rows")
            """
        )
        self.assertIn("OK", out)

    def test_negative_controls_pg(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE p (id INT PRIMARY KEY)")
            (ex "CREATE TABLE neg (id INT PRIMARY KEY, n INT, pid INT)")
            (ex "ALTER TABLE neg ADD CONSTRAINT chk_pos CHECK (n > 0)")
            (ex "ALTER TABLE neg ADD CONSTRAINT fk_p FOREIGN KEY (pid) REFERENCES p(id)")
            (ex "CREATE INDEX ix_nonuniq ON neg (n)")
            (ex "CREATE TABLE other (id INT, x INT)")
            (ex "ALTER TABLE other ADD CONSTRAINT uq_other UNIQUE (x)")
            (ex "INSERT INTO p VALUES (1)")
            (ex "INSERT INTO neg VALUES (1, 5, 1)")

            ;; Missing constraint -> 42704
            (handler-case
                (progn
                  (ins-con "INSERT INTO neg VALUES (2, 6, 1) ON CONFLICT DO NOTHING" "no_such")
                  (error "expected 42704 for missing constraint"))
              (sql-runtime-error (e)
                (assert-eq (asql-error-code e) "42704" "missing code")
                (assert-true (search "constraint \\"no_such\\" for table \\"neg\\" does not exist"
                                     (asql-error-message e))
                             "missing message")))

            ;; Constraint on another table -> 42704
            (assert-err (lambda () (ins-con "INSERT INTO neg VALUES (2, 6, 1) ON CONFLICT DO NOTHING" "uq_other"))
                        "42704" "other table constraint")

            ;; Non-unique index -> 42704 (matches PG 17.12)
            (assert-err (lambda () (ins-con "INSERT INTO neg VALUES (2, 6, 1) ON CONFLICT DO NOTHING" "ix_nonuniq"))
                        "42704" "non-unique index")

            ;; CHECK constraint -> 42809
            (handler-case
                (progn
                  (ins-con "INSERT INTO neg VALUES (2, 6, 1) ON CONFLICT DO NOTHING" "chk_pos")
                  (error "expected 42809 for CHECK constraint"))
              (sql-runtime-error (e)
                (assert-eq (asql-error-code e) "42809" "CHECK code")
                (assert-true (search "has no associated index" (asql-error-message e))
                             "CHECK message")))

            ;; FOREIGN KEY constraint -> 42809
            (assert-err (lambda () (ins-con "INSERT INTO neg VALUES (2, 6, 1) ON CONFLICT DO NOTHING" "fk_p"))
                        "42809" "FK constraint")

            ;; Malformed (:constraint ...) shapes -> 42P10
            (let ((tbl (require-table db "neg")))
              (dolist (bad (list (list :constraint)
                                 (list :constraint 123)
                                 (list :constraint "a" "b")
                                 (cons :constraint "a")))
                (assert-err (lambda () (resolve-upsert-target tbl bad db :nothing "neg"))
                            "42P10" "malformed :constraint shape")))

            ;; Empty constraint name -> 42704
            (assert-err (lambda () (ins-con "INSERT INTO neg VALUES (2, 6, 1) ON CONFLICT DO NOTHING" ""))
                        "42704" "empty constraint name")

            ;; Null-safe target resolver with db = NIL -> 42704
            (let ((tbl (require-table db "neg")))
              (assert-err (lambda () (resolve-upsert-target tbl (list :constraint "neg_pkey") nil :nothing "neg"))
                          "42704" "nil db"))
            """
        )
        self.assertIn("OK", out)

    def test_non_pg_dialect_rejects_constraint_target(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE s (id INTEGER PRIMARY KEY, v TEXT)")
            (let ((tbl (require-table db "s")))
              (assert-err (lambda () (resolve-upsert-target tbl (list :constraint "s_pkey") db :nothing "s"))
                          "42601" "sqlite rejects :constraint"))
            """,
            dialect="sqlite",
        )
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
