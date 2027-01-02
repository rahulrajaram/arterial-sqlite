#!/usr/bin/env python3
"""Wave 55 S268 tests: PG CREATE/DROP POLICY, COMMENT ON, DROP CAST.

Constructs S267's exact tagged list forms directly and executes them via
`exec-statement-1` so this suite runs independently before S267 parser merges.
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
        f'         (ex-ast (ast) (exec-statement-1 db ast nil))\n'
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
        f'                        msg (asql-error-code e) (asql-error-message e) code)))))\n'
        f'         (assert-unsup (fn msg)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-UNSUP failed (~A): no error raised" msg))\n'
        f'             (sql-unsupported-error () t))))\n'
        f'  (declare (ignorable #\'p1 #\'ex #\'ex-ast #\'assert-true #\'assert-eq #\'assert-err #\'assert-unsup))\n'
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


class TestPgW55S268DdlCore(unittest.TestCase):
    def test_policy_happy_errors_predicates_and_rename(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT, owner TEXT)")
            (ex "CREATE VIEW v1 AS SELECT id FROM t1")

            ;; Predicates
            (let ((cp '(:create-policy "P_Sel" "public.t1" t :select ("public" "app_user") (:expr-using) (:expr-check)))
                  (dp '(:drop-policy "p_sel" "t1" nil)))
              (assert-true (stmt-schema-mutating-p cp) "create-policy schema mutating")
              (assert-true (tx-replayable-p cp) "create-policy tx replayable")
              (assert-eq (stmt-touches-temp-p db cp) nil "create-policy perm not temp")
              (assert-true (stmt-schema-mutating-p dp) "drop-policy schema mutating")
              (assert-true (tx-replayable-p dp) "drop-policy tx replayable")
              (assert-eq (stmt-touches-temp-p db dp) nil "drop-policy perm not temp")

              ;; Happy create
              (let ((res (ex-ast cp)))
                (assert-eq (exec-result-tag res) "CREATE POLICY" "create policy tag")))

            ;; Lookup & copy isolation
            (let ((pols (pg-lookup-policies db "t1" "P_SEL")))
              (assert-eq (length pols) 1 "one policy found case-insensitive")
              (let ((p (first pols)))
                (assert-eq (pg-policy-def-name p) "p_sel" "policy name lowercased")
                (assert-eq (pg-policy-def-table p) "t1" "policy table canonicalized")
                (assert-eq (pg-policy-def-permissive-p p) t "permissive t")
                (assert-eq (pg-policy-def-cmd p) :select "cmd :select")
                (assert-eq (pg-policy-def-roles p) '("PUBLIC" "app_user") "roles normalized")
                (assert-eq (pg-policy-def-using-expr p) '(:expr-using) "using expr kept")
                (assert-eq (pg-policy-def-with-check-expr p) '(:expr-check) "check expr kept")
                (setf (pg-policy-def-permissive-p p) nil)
                (setf (char (first (pg-policy-def-roles p)) 0) #\\X)))
            (let ((p2 (first (pg-lookup-policies db "t1" "p_sel"))))
              (assert-eq (pg-policy-def-permissive-p p2) t "struct copy isolated")
              (assert-eq (first (pg-policy-def-roles p2)) "PUBLIC" "roles copy isolated"))

            ;; Defaults (restrictive, nil cmd -> :all, nil roles -> PUBLIC)
            (ex-ast '(:create-policy "p_rest" "t1" nil nil nil nil nil))
            (let ((p (first (pg-lookup-policies db "t1" "p_rest"))))
              (assert-eq (pg-policy-def-permissive-p p) nil "restrictive policy")
              (assert-eq (pg-policy-def-cmd p) :all "default cmd :all")
              (assert-eq (pg-policy-def-roles p) '("PUBLIC") "default role PUBLIC"))

            ;; Duplicate policy -> 42710
            (assert-err
             (lambda () (ex-ast '(:create-policy "p_sel" "t1" t :all nil nil nil)))
             "42710" "duplicate policy")

            ;; Missing table -> 42P01 (even DROP POLICY IF EXISTS)
            (assert-err
             (lambda () (ex-ast '(:create-policy "p1" "no_such_tbl" t :all nil nil nil)))
             "42P01" "create policy missing table")
            (assert-err
             (lambda () (ex-ast '(:drop-policy "p1" "no_such_tbl" t)))
             "42P01" "drop policy if exists missing table")

            ;; View target -> 42809
            (assert-err
             (lambda () (ex-ast '(:create-policy "p1" "v1" t :all nil nil nil)))
             "42809" "create policy on view")
            (assert-err
             (lambda () (ex-ast '(:drop-policy "p1" "v1" nil)))
             "42809" "drop policy on view")

            ;; Missing policy -> 42704 without IF EXISTS, OK with IF EXISTS
            (assert-err
             (lambda () (ex-ast '(:drop-policy "no_such_pol" "t1" nil)))
             "42704" "drop missing policy")
            (assert-eq (exec-result-tag (ex-ast '(:drop-policy "no_such_pol" "t1" t)))
                       "DROP POLICY" "drop missing policy if exists")

            ;; Malformed forms -> 42601
            (assert-err (lambda () (ex-ast '(:create-policy "p1" "t1"))) "42601" "short create policy")
            (assert-err (lambda () (ex-ast '(:create-policy "" "t1" t :all nil nil nil))) "42601" "empty policy name")
            (assert-err (lambda () (ex-ast '(:create-policy "p_bad" "t1" t :bogus nil nil nil))) "42601" "bad policy cmd")
            (assert-err (lambda () (ex-ast '(:create-policy "p_bad" "t1" t :all ("") nil nil))) "42601" "empty role name")
            (assert-err (lambda () (ex-ast '(:drop-policy "p1"))) "42601" "short drop policy")

            ;; Drop one policy leaves the other
            (assert-eq (exec-result-tag (ex-ast '(:drop-policy "P_SEL" "t1" nil)))
                       "DROP POLICY" "drop policy tag")
            (assert-eq (pg-lookup-policies db "t1" "p_sel") nil "p_sel dropped")
            (assert-eq (length (pg-lookup-policies db "t1")) 1 "p_rest remains")

            ;; Rename table moves policies and updates policy-def-table
            (ex "ALTER TABLE t1 RENAME TO t2")
            (assert-eq (pg-lookup-policies db "t1") nil "old table policies cleared on rename")
            (let ((moved (pg-lookup-policies db "t2")))
              (assert-eq (length moved) 1 "policy moved to t2")
              (assert-eq (pg-policy-def-table (first moved)) "t2" "policy table updated"))
            """
        )
        self.assertIn("OK", out)

    def test_comment_on_happy_null_errors_and_rename(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT, note TEXT)")
            (ex "CREATE TABLE t10 (id INT)")
            (ex "CREATE VIEW v1 AS SELECT id FROM t1")
            (ex "CREATE SEQUENCE s1")
            (ex "CREATE SCHEMA app")

            ;; Predicates
            (let ((cm '(:comment-on :table "t1" "orders table")))
              (assert-true (stmt-schema-mutating-p cm) "comment-on schema mutating")
              (assert-true (tx-replayable-p cm) "comment-on tx replayable")
              (assert-eq (stmt-touches-temp-p db cm) nil "comment-on perm not temp"))

            ;; Table, column, view, schema, sequence, cast, role, materialized view
            (assert-eq (exec-result-tag (ex-ast '(:comment-on :table "public.t1" "table note")))
                       "COMMENT" "comment table tag")
            (assert-eq (pg-lookup-comment db :table "t1") "table note" "table comment")
            (ex-ast '(:comment-on :column "public.t1.NOTE" "note col"))
            (assert-eq (pg-lookup-comment db :column "t1.note") "note col" "col comment canonicalized")
            (ex-ast '(:comment-on :column "t10.id" "other col"))
            (ex-ast '(:comment-on :table "v1" "view via table"))
            (assert-eq (pg-lookup-comment db :view "v1") "view via table" "view comment via :view")
            (assert-eq (pg-lookup-comment db :table "v1") "view via table" "view comment via :table")
            (ex-ast '(:comment-on :schema "APP" "app schema"))
            (assert-eq (pg-lookup-comment db :schema "app") "app schema" "schema comment")
            (ex-ast '(:comment-on :sequence "public.s1" "seq note"))
            (assert-eq (pg-lookup-comment db :sequence "s1") "seq note" "seq comment")
            (ex-ast '(:comment-on :cast "(integer AS text)" "cast note"))
            (assert-eq (pg-lookup-comment db :cast "(INTEGER as TEXT)") "cast note" "cast comment")
            (ex-ast '(:comment-on :role "AdminRole" "role note"))
            (assert-eq (pg-lookup-comment db :role "AdminRole") "role note" "role comment case-sensitive")
            (assert-eq (pg-lookup-comment db :role "adminrole") nil "role comment case mismatch")
            (ex-ast '(:comment-on "materialized view" "mv1" "mv note"))
            (assert-eq (pg-lookup-comment db :materialized-view "mv1") "mv note" "string kind normalized")

            ;; Copy isolation
            (let ((s (pg-lookup-comment db :table "t1")))
              (setf (char s 0) #\\X))
            (assert-eq (pg-lookup-comment db :table "t1") "table note" "comment copy isolated")

            ;; Overwrite and delete via NIL (PG IS NULL)
            (ex-ast '(:comment-on :table "t1" "updated note"))
            (assert-eq (pg-lookup-comment db :table "t1") "updated note" "comment overwritten")
            (assert-eq (exec-result-tag (ex-ast '(:comment-on :table "t1" nil)))
                       "COMMENT" "delete comment tag")
            (assert-eq (pg-lookup-comment db :table "t1") nil "comment deleted by nil")
            (assert-eq (exec-result-tag (ex-ast '(:comment-on :table "missing_comment_tbl" nil)))
                       "COMMENT" "delete absent comment is no-op")

            ;; Rename moves table & column comments, leaves t10.id untouched
            (ex-ast '(:comment-on :table "t1" "renamed table note"))
            (ex "ALTER TABLE t1 RENAME TO t2")
            (assert-eq (pg-lookup-comment db :table "t1") nil "old table comment cleared")
            (assert-eq (pg-lookup-comment db :table "t2") "renamed table note" "table comment moved")
            (assert-eq (pg-lookup-comment db :column "t1.note") nil "old col comment cleared")
            (assert-eq (pg-lookup-comment db :column "t2.note") "note col" "col comment moved")
            (assert-eq (pg-lookup-comment db :column "t10.id") "other col" "t10 col untouched")

            ;; Malformed forms -> 42601
            (assert-err (lambda () (ex-ast '(:comment-on :table "t2"))) "42601" "short comment-on")
            (assert-err (lambda () (ex-ast '(:comment-on "" "t2" "x"))) "42601" "empty kind")
            (assert-err (lambda () (ex-ast '(:comment-on :table "" "x"))) "42601" "empty target")
            (assert-err (lambda () (ex-ast '(:comment-on :column "t2" "x"))) "42601" "column without dot")
            (assert-err (lambda () (ex-ast '(:comment-on :table "t2" 123))) "42601" "non-string comment")
            """
        )
        self.assertIn("OK", out)

    def test_drop_cast_happy_alias_and_errors(self) -> None:
        out = _run_test(
            """
            (let ((dc '(:drop-cast "int4" "character varying" nil nil)))
              (assert-true (stmt-schema-mutating-p dc) "drop-cast schema mutating")
              (assert-true (tx-replayable-p dc) "drop-cast tx replayable"))

            ;; Missing without IF EXISTS -> 42704; with IF EXISTS -> DROP CAST
            (assert-err
             (lambda () (ex-ast '(:drop-cast "integer" "varchar" nil nil)))
             "42704" "drop missing cast")
            (assert-eq (exec-result-tag (ex-ast '(:drop-cast "integer" "varchar" t nil)))
                       "DROP CAST" "drop missing cast if exists")

            ;; Create cast then drop via normalized type aliases
            (ex-ast (asql.sql:make-stmt-create-cast
                     :src-type "integer"
                     :dst-type "varchar"
                     :inout-p t
                     :context :explicit))
            (assert-true (pg-lookup-cast db "int4" "character varying") "cast present before drop")
            (assert-eq (exec-result-tag (ex-ast '(:drop-cast "int4" "character varying" nil t)))
                       "DROP CAST" "drop cast tag")
            (assert-eq (pg-lookup-cast db "integer" "varchar") nil "cast removed")

            ;; Second drop without IF EXISTS -> 42704
            (assert-err
             (lambda () (ex-ast '(:drop-cast "integer" "varchar" nil nil)))
             "42704" "second drop missing cast")

            ;; Malformed -> 42601
            (assert-err (lambda () (ex-ast '(:drop-cast "integer"))) "42601" "short drop cast")
            (assert-err (lambda () (ex-ast '(:drop-cast "" "text" nil nil))) "42601" "empty src type")
            (assert-err (lambda () (ex-ast '(:drop-cast "int" "" nil nil))) "42601" "empty dst type")
            """
        )
        self.assertIn("OK", out)

    def test_drop_cleanup_and_temp_isolation(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT, a TEXT)")
            (ex "CREATE TABLE t10 (id INT)")
            (ex "CREATE VIEW v1 AS SELECT id FROM t1")
            (ex "CREATE VIEW v_keep AS SELECT id FROM t10")
            (ex "CREATE TEMP TABLE t1 (id INT, a TEXT)")

            ;; Temp shadowing perm
            (assert-true (stmt-touches-temp-p db '(:create-policy "p_tmp" "t1" t :all nil nil nil))
                         "shadowed temp create-policy touches temp")
            (assert-true (stmt-touches-temp-p db '(:comment-on :table "t1" "temp note"))
                         "shadowed temp comment table touches temp")
            (assert-true (stmt-touches-temp-p db '(:comment-on :column "t1.a" "temp col"))
                         "shadowed temp comment col touches temp")

            (ex-ast '(:create-policy "p_tmp" "t1" t :select nil nil nil))
            (ex-ast '(:create-policy "p_perm" "public.t1" t :insert nil nil nil))
            (ex-ast '(:comment-on :table "t1" "temp tbl note"))
            (ex-ast '(:comment-on :column "t1.a" "temp col note"))
            (ex-ast '(:comment-on :table "public.t1" "perm tbl note"))
            (ex-ast '(:comment-on :column "public.t1.a" "perm col note"))
            (ex-ast '(:comment-on :table "t10" "t10 note"))
            (ex-ast '(:comment-on :column "t10.id" "t10 col note"))
            (ex-ast '(:comment-on :view "v1" "v1 note"))
            (ex-ast '(:comment-on :column "v1.id" "v1 col note"))
            (ex-ast '(:comment-on :view "v_keep" "v_keep note"))

            ;; Drop temp t1 cleans up only temp entries
            (ex "DROP TABLE t1")
            (assert-eq (pg-lookup-policies db "pg_temp.t1") nil "temp t1 policies gone")
            (assert-eq (pg-lookup-comment db :table "pg_temp.t1") nil "temp t1 comment gone")
            (assert-eq (pg-lookup-comment db :column "pg_temp.t1.a") nil "temp t1 col comment gone")
            (assert-eq (pg-lookup-comment db :table "t1") "perm tbl note" "perm t1 comment intact after temp drop")
            (assert-eq (pg-lookup-comment db :column "t1.a") "perm col note" "perm t1 col comment intact after temp drop")
            (assert-eq (length (pg-lookup-policies db "t1")) 1 "perm t1 policy intact via unqualified t1")
            (assert-eq (length (pg-lookup-policies db "public.t1")) 1 "perm t1 policy intact")

            ;; DROP TABLE perm t1 CASCADE cleans up perm t1 policies/comments + dependent v1 comments
            (ex "DROP TABLE public.t1 CASCADE")
            (assert-eq (pg-lookup-policies db "t1") nil "perm t1 policies removed")
            (assert-eq (pg-lookup-comment db :table "t1") nil "perm t1 comment removed")
            (assert-eq (pg-lookup-comment db :column "t1.a") nil "perm t1 col comment removed")
            (assert-eq (pg-lookup-comment db :view "v1") nil "dep v1 comment removed")
            (assert-eq (pg-lookup-comment db :column "v1.id") nil "dep v1 col comment removed")
            (assert-eq (pg-lookup-comment db :table "t10") "t10 note" "t10 comment untouched")
            (assert-eq (pg-lookup-comment db :column "t10.id") "t10 col note" "t10 col comment untouched")

            ;; DROP VIEW cleans up view comment
            (ex "DROP VIEW v_keep")
            (assert-eq (pg-lookup-comment db :view "v_keep") nil "v_keep comment removed")

            ;; DROP SCHEMA RESTRICT failure preserves schema/table policies & comments
            (ex "CREATE SCHEMA s_meta")
            (ex "CREATE TABLE s_meta.mt (id INT, x TEXT)")
            (ex-ast '(:create-policy "mp" "s_meta.mt" t :all nil nil nil))
            (ex-ast '(:comment-on :schema "s_meta" "schema note"))
            (ex-ast '(:comment-on :table "s_meta.mt" "mt note"))
            (ex-ast '(:comment-on :column "s_meta.mt.x" "mt col note"))
            (ex-ast '(:comment-on :index "s_meta.mi" "mi note"))
            (ex-ast '(:comment-on :type "s_meta.mty" "mty note"))
            (assert-err (lambda () (ex "DROP SCHEMA s_meta RESTRICT")) "2BP01" "drop schema restrict")
            (assert-eq (length (pg-lookup-policies db "s_meta.mt")) 1 "policy survives failed DROP SCHEMA RESTRICT")
            (assert-eq (pg-lookup-comment db :schema "s_meta") "schema note" "schema comment survives RESTRICT")

            ;; DROP SCHEMA CASCADE cleans up all schema metadata
            (ex "DROP SCHEMA s_meta CASCADE")
            (assert-eq (pg-lookup-policies db "s_meta.mt") nil "s_meta.mt policy cleaned")
            (assert-eq (pg-lookup-comment db :schema "s_meta") nil "s_meta comment cleaned")
            (assert-eq (pg-lookup-comment db :table "s_meta.mt") nil "s_meta.mt comment cleaned")
            (assert-eq (pg-lookup-comment db :column "s_meta.mt.x") nil "s_meta.mt.x comment cleaned")
            (assert-eq (pg-lookup-comment db :index "s_meta.mi") nil "s_meta.mi comment cleaned")
            (assert-eq (pg-lookup-comment db :type "s_meta.mty") nil "s_meta.mty comment cleaned")
            """
        )
        self.assertIn("OK", out)

    def test_tx_savepoint_rollback_and_isolation(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT)")
            (ex-ast '(:create-policy "p_base" "t1" t :select nil nil nil))
            (ex-ast '(:comment-on :table "t1" "base comment"))
            (ex-ast (asql.sql:make-stmt-create-cast :src-type "int4" :dst-type "text" :inout-p t :context :explicit))

            ;; TX with nested savepoints + ROLLBACK TO + ROLLBACK
            (ex "BEGIN")
            (ex-ast '(:create-policy "p_tx" "t1" t :insert nil nil nil))
            (ex-ast '(:comment-on :table "t1" "tx comment"))
            (ex-ast '(:drop-cast "integer" "text" nil nil))
            (ex "SAVEPOINT sp1")
            (ex-ast '(:drop-policy "p_base" "t1" nil))
            (ex-ast '(:comment-on :table "t1" nil))
            (ex-ast '(:create-policy "p_sp" "t1" nil :delete ("r1") nil nil))
            (assert-eq (pg-lookup-policies db "t1" "p_base") nil "p_base dropped in sp1")
            (assert-eq (pg-lookup-comment db :table "t1") nil "comment deleted in sp1")
            (ex "ROLLBACK TO SAVEPOINT sp1")
            (assert-eq (length (pg-lookup-policies db "t1" "p_base")) 1 "p_base restored by sp1 rollback")
            (assert-eq (pg-lookup-policies db "t1" "p_sp") nil "p_sp rolled back")
            (assert-eq (length (pg-lookup-policies db "t1" "p_tx")) 1 "p_tx survives sp1 rollback")
            (assert-eq (pg-lookup-comment db :table "t1") "tx comment" "tx comment restored by sp1 rollback")
            (assert-eq (pg-lookup-cast db "int4" "text") nil "cast drop still active before outer rollback")
            (ex "ROLLBACK")

            (assert-eq (length (pg-lookup-policies db "t1")) 1 "only p_base after outer rollback")
            (assert-eq (pg-lookup-policies db "t1" "p_tx") nil "p_tx gone after outer rollback")
            (assert-eq (pg-lookup-comment db :table "t1") "base comment" "base comment restored after rollback")
            (assert-true (pg-lookup-cast db "int4" "text") "cast restored after outer rollback")

            ;; TX COMMIT persists changes
            (ex "BEGIN")
            (ex-ast '(:create-policy "p_commit" "t1" t :update nil nil nil))
            (ex-ast '(:comment-on :table "t1" "committed comment"))
            (ex-ast '(:drop-cast "int4" "text" nil nil))
            (ex "COMMIT")
            (assert-eq (length (pg-lookup-policies db "t1" "p_commit")) 1 "committed policy persists")
            (assert-eq (pg-lookup-comment db :table "t1") "committed comment" "committed comment persists")
            (assert-eq (pg-lookup-cast db "int4" "text") nil "committed cast drop persists")

            ;; Multi-DB isolation
            (let ((db2 (open-db ":memory:")))
              (assert-eq (pg-lookup-policies db2 "t1") nil "db2 policies isolated")
              (assert-eq (pg-lookup-comment db2 :table "t1") nil "db2 comments isolated"))
            """
        )
        self.assertIn("OK", out)

    def test_sqlite_dialect_rejects_all_forms(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT)")
            (assert-unsup (lambda () (ex-ast '(:create-policy "p1" "t1" t :all nil nil nil)))
                          "sqlite rejects create-policy")
            (assert-unsup (lambda () (ex-ast '(:drop-policy "p1" "t1" t)))
                          "sqlite rejects drop-policy")
            (assert-unsup (lambda () (ex-ast '(:comment-on :table "t1" "x")))
                          "sqlite rejects comment-on")
            (assert-unsup (lambda () (ex-ast '(:drop-cast "int" "text" t nil)))
                          "sqlite rejects drop-cast")
            """,
            dialect="sqlite",
        )
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
