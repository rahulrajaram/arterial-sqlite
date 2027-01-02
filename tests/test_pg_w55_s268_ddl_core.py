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
            (ex-ast (asql.sql:make-stmt-create-role :name "app_user"))

            ;; Predicates & deep-copy safety on nested expr trees/strings/vectors
            (let* ((uexpr (list :eq (copy-seq "owner") (vector (copy-seq "alice"))))
                   (cexpr (list :gt (copy-seq "id") 0))
                   (cp (list :create-policy "P_Sel" "public.t1" t :select '("public" "app_user") uexpr cexpr))
                   (dp '(:drop-policy "p_sel" "t1" nil)))
              (assert-true (stmt-schema-mutating-p cp) "create-policy schema mutating")
              (assert-true (tx-replayable-p cp) "create-policy tx replayable")
              (assert-eq (stmt-touches-temp-p db cp) nil "create-policy perm not temp")
              (assert-true (stmt-schema-mutating-p dp) "drop-policy schema mutating")
              (assert-true (tx-replayable-p dp) "drop-policy tx replayable")
              (assert-eq (stmt-touches-temp-p db dp) nil "drop-policy perm not temp")

              ;; Happy create
              (let ((res (ex-ast cp)))
                (assert-eq (exec-result-tag res) "CREATE POLICY" "create policy tag"))

              ;; Mutating input AST after CREATE POLICY must not corrupt catalog
              (setf (char (second uexpr) 0) #\\Z
                    (char (aref (third uexpr) 0) 0) #\\Z
                    (char (second cexpr) 0) #\\Z))

            ;; Lookup & deep copy isolation
            (let ((pols (pg-lookup-policies db "t1" "P_SEL")))
              (assert-eq (length pols) 1 "one policy found case-insensitive")
              (let ((p (first pols)))
                (assert-eq (pg-policy-def-name p) "p_sel" "policy name lowercased")
                (assert-eq (pg-policy-def-table p) "t1" "policy table canonicalized")
                (assert-eq (pg-policy-def-permissive-p p) t "permissive t")
                (assert-eq (pg-policy-def-cmd p) :select "cmd :select")
                (assert-eq (pg-policy-def-roles p) '("PUBLIC" "app_user") "roles normalized")
                (assert-eq (pg-policy-def-using-expr p) '(:eq "owner" #("alice")) "using expr intact after input mutation")
                (assert-eq (pg-policy-def-with-check-expr p) '(:gt "id" 0) "check expr intact after input mutation")
                (setf (pg-policy-def-permissive-p p) nil)
                (setf (char (pg-policy-def-name p) 0) #\\X)
                (setf (char (first (pg-policy-def-roles p)) 0) #\\X)
                (setf (char (second (pg-policy-def-using-expr p)) 0) #\\X)
                (setf (char (aref (third (pg-policy-def-using-expr p)) 0) 0) #\\X)
                (setf (char (second (pg-policy-def-with-check-expr p)) 0) #\\X)))
            (let ((p2 (first (pg-lookup-policies db "t1" "p_sel"))))
              (assert-eq (pg-policy-def-permissive-p p2) t "struct copy isolated")
              (assert-eq (pg-policy-def-name p2) "p_sel" "name string copy isolated")
              (assert-eq (first (pg-policy-def-roles p2)) "PUBLIC" "roles copy isolated")
              (assert-eq (pg-policy-def-using-expr p2) '(:eq "owner" #("alice")) "using-expr deep copy isolated")
              (assert-eq (pg-policy-def-with-check-expr p2) '(:gt "id" 0) "with-check-expr deep copy isolated"))

            ;; Defaults (restrictive, nil cmd -> :all, nil roles -> PUBLIC)
            (ex-ast '(:create-policy "p_rest" "t1" nil nil nil nil nil))
            (let ((p (first (pg-lookup-policies db "t1" "p_rest"))))
              (assert-eq (pg-policy-def-permissive-p p) nil "restrictive policy")
              (assert-eq (pg-policy-def-cmd p) :all "default cmd :all")
              (assert-eq (pg-policy-def-roles p) '("PUBLIC") "default role PUBLIC"))

            ;; Pseudo-roles resolve cleanly; missing role -> 42704
            (ex-ast '(:create-policy "p_cur" "t1" t :update ("current_user" "session_user") nil nil))
            (assert-eq (pg-policy-def-roles (first (pg-lookup-policies db "t1" "p_cur")))
                       '("postgres" "postgres") "pseudo-roles resolved")
            (assert-err
             (lambda () (ex-ast '(:create-policy "p_norole" "t1" t :all ("ghost_role") nil nil)))
             "42704" "create policy missing role")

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

            ;; Comment on policy is cleaned up on DROP POLICY and moved on RENAME TABLE
            (ex-ast '(:comment-on :policy "P_SEL ON public.t1" "sel policy note"))
            (ex-ast '(:comment-on :policy "p_rest ON t1" "rest policy note"))
            (assert-eq (pg-lookup-comment db :policy "p_sel ON t1") "sel policy note" "policy comment stored")
            (assert-eq (exec-result-tag (ex-ast '(:drop-policy "P_SEL" "t1" nil)))
                       "DROP POLICY" "drop policy tag")
            (assert-eq (pg-lookup-policies db "t1" "p_sel") nil "p_sel dropped")
            (assert-eq (pg-lookup-comment db :policy "p_sel ON t1") nil "p_sel comment removed on DROP POLICY")
            (assert-eq (length (pg-lookup-policies db "t1")) 2 "p_rest and p_cur remain")

            ;; Rename table moves policies, updates policy-def-table, and moves :policy comments
            (ex "ALTER TABLE t1 RENAME TO t2")
            (assert-eq (pg-lookup-policies db "t1") nil "old table policies cleared on rename")
            (let ((moved (pg-lookup-policies db "t2" "p_rest")))
              (assert-eq (length moved) 1 "policy moved to t2")
              (assert-eq (pg-policy-def-table (first moved)) "t2" "policy table updated"))
            (assert-eq (pg-lookup-comment db :policy "p_rest ON t1") nil "old policy comment cleared on rename")
            (assert-eq (pg-lookup-comment db :policy "p_rest ON t2") "rest policy note" "policy comment moved on rename")
            """
        )
        self.assertIn("OK", out)

    def test_role_policy_dependency_and_role_comment_cleanup(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT)")
            (ex-ast (asql.sql:make-stmt-create-role :name "r_dep"))
            (ex-ast (asql.sql:make-stmt-create-role :name "r_free"))
            (ex-ast '(:create-policy "p_dep" "t1" t :select ("r_dep") nil nil))
            (ex-ast '(:comment-on :role "r_dep" "dependent role"))
            (ex-ast '(:comment-on :role "r_free" "free role"))

            ;; DROP ROLE fails with 2BP01 if referenced by an active policy (atomic!)
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-role :names '("r_free" "r_dep"))))
             "2BP01" "drop role referenced by policy")
            (assert-true (pg-role-exists-p db "r_free") "r_free survives atomic DROP ROLE failure")
            (assert-true (pg-role-exists-p db "r_dep") "r_dep survives DROP ROLE failure")
            (assert-eq (pg-lookup-comment db :role "r_dep") "dependent role" "r_dep comment survives")

            ;; After dropping the policy, DROP ROLE succeeds and prunes :role comment
            (ex-ast '(:drop-policy "p_dep" "t1" nil))
            (ex-ast (asql.sql:make-stmt-drop-role :names '("r_dep")))
            (assert-eq (pg-role-exists-p db "r_dep") nil "r_dep dropped")
            (assert-eq (pg-lookup-comment db :role "r_dep") nil "r_dep comment pruned on DROP ROLE")
            (assert-eq (pg-lookup-comment db :role "r_free") "free role" "r_free comment untouched")
            """
        )
        self.assertIn("OK", out)

    def test_comment_on_validation_col_lifecycle_and_rename(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT, note TEXT, extra INT)")
            (ex "CREATE TABLE t10 (id INT)")
            (ex "CREATE VIEW v1 AS SELECT id FROM t1")
            (ex "CREATE SEQUENCE s1")
            (ex "CREATE SCHEMA app")
            (ex-ast (asql.sql:make-stmt-create-role :name "AdminRole"))

            ;; Predicates
            (let ((cm '(:comment-on :table "t1" "orders table")))
              (assert-true (stmt-schema-mutating-p cm) "comment-on schema mutating")
              (assert-true (tx-replayable-p cm) "comment-on tx replayable")
              (assert-eq (stmt-touches-temp-p db cm) nil "comment-on perm not temp"))

            ;; Strict validation errors (Astra finding 4)
            (assert-err (lambda () (ex-ast '(:comment-on :table "no_such_tbl" "x")))
                        "42P01" "comment on missing table")
            (assert-err (lambda () (ex-ast '(:comment-on :table "v1" "x")))
                        "42809" "comment on table rejects view")
            (assert-err (lambda () (ex-ast '(:comment-on :view "no_such_view" "x")))
                        "42P01" "comment on missing view")
            (assert-err (lambda () (ex-ast '(:comment-on :view "t1" "x")))
                        "42809" "comment on view rejects table")
            (assert-err (lambda () (ex-ast '(:comment-on :column "no_such_tbl.a" "x")))
                        "42P01" "comment on column missing table")
            (assert-err (lambda () (ex-ast '(:comment-on :column "t1.no_such_col" "x")))
                        "42703" "comment on missing table column")
            (assert-err (lambda () (ex-ast '(:comment-on :column "v1.no_such_col" "x")))
                        "42703" "comment on missing view column")
            (assert-err (lambda () (ex-ast '(:comment-on :sequence "no_such_seq" "x")))
                        "42P01" "comment on missing sequence")
            (assert-err (lambda () (ex-ast '(:comment-on :schema "no_such_sc" "x")))
                        "42P01" "comment on missing schema")
            (assert-err (lambda () (ex-ast '(:comment-on :role "no_such_role" "x")))
                        "42704" "comment on missing role")
            (assert-err (lambda () (ex-ast '(:comment-on :table "no_such_tbl" nil)))
                        "42P01" "comment IS NULL on missing table")

            ;; Happy path across object kinds
            (assert-eq (exec-result-tag (ex-ast '(:comment-on :table "public.t1" "table note")))
                       "COMMENT" "comment table tag")
            (assert-eq (pg-lookup-comment db :table "t1") "table note" "table comment")
            (ex-ast '(:comment-on :column "public.t1.NOTE" "note col"))
            (ex-ast '(:comment-on :column "t1.extra" "extra col"))
            (assert-eq (pg-lookup-comment db :column "t1.note") "note col" "col comment canonicalized")
            (ex-ast '(:comment-on :column "t10.id" "other col"))
            (ex-ast '(:comment-on :view "v1" "view note"))
            (assert-eq (pg-lookup-comment db :view "v1") "view note" "view comment")
            (ex-ast '(:comment-on :column "v1.id" "view col note"))
            (assert-eq (pg-lookup-comment db :column "v1.id") "view col note" "view col comment")
            (ex-ast '(:comment-on :schema "APP" "app schema"))
            (assert-eq (pg-lookup-comment db :schema "app") "app schema" "schema comment")
            (ex-ast '(:comment-on :sequence "public.s1" "seq note"))
            (assert-eq (pg-lookup-comment db :sequence "s1") "seq note" "seq comment")
            (ex-ast (asql.sql:make-stmt-create-cast :src-type "integer" :dst-type "text" :context :explicit))
            (ex-ast '(:comment-on :cast "(integer AS text)" "cast note"))
            (assert-eq (pg-lookup-comment db :cast "(int4 as TEXT)") "cast note" "cast comment alias normalized")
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
            (assert-eq (exec-result-tag (ex-ast '(:comment-on :table "t10" nil)))
                       "COMMENT" "delete absent comment on existing table is no-op")

            ;; RENAME COLUMN moves :column comment; DROP COLUMN removes it (Astra finding 1)
            (ex "ALTER TABLE t1 RENAME COLUMN note TO memo")
            (assert-eq (pg-lookup-comment db :column "t1.note") nil "old col comment gone on rename col")
            (assert-eq (pg-lookup-comment db :column "t1.memo") "note col" "col comment moved on rename col")
            (ex "ALTER TABLE t1 DROP COLUMN extra")
            (assert-eq (pg-lookup-comment db :column "t1.extra") nil "dropped col comment removed")
            (assert-eq (pg-lookup-comment db :column "t1.memo") "note col" "surviving col comment untouched")

            ;; RENAME TABLE moves table & column comments, leaves t10.id untouched
            (ex-ast '(:comment-on :table "t1" "renamed table note"))
            (ex "ALTER TABLE t1 RENAME TO t2")
            (assert-eq (pg-lookup-comment db :table "t1") nil "old table comment cleared")
            (assert-eq (pg-lookup-comment db :table "t2") "renamed table note" "table comment moved")
            (assert-eq (pg-lookup-comment db :column "t1.memo") nil "old col comment cleared")
            (assert-eq (pg-lookup-comment db :column "t2.memo") "note col" "col comment moved")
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

    def test_alter_table_actions_atomicity_for_policies_and_comments(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT, note TEXT)")
            (ex-ast '(:create-policy "p_orig" "t1" t :select nil nil nil))
            (ex-ast '(:comment-on :table "t1" "orig table"))
            (ex-ast '(:comment-on :column "t1.note" "orig note"))

            ;; Multi-action ALTER TABLE that mutates policies & comments then fails must roll back all
            (assert-err
             (lambda ()
               (exec-statement-1
                db
                (list :alter-multi
                      '(:create-policy "p_new" "t1" t :insert nil nil nil)
                      '(:drop-policy "p_orig" "t1" nil)
                      '(:comment-on :table "t1" "mutated table")
                      (p1 "ALTER TABLE t1 RENAME COLUMN note TO memo")
                      '(:comment-on :column "t1.no_such_col" "boom"))
                nil))
             "42703" "alter-multi failure propagates")

            (assert-eq (length (pg-lookup-policies db "t1" "p_orig")) 1 "p_orig restored on alter-multi fail")
            (assert-eq (pg-lookup-policies db "t1" "p_new") nil "p_new rolled back on alter-multi fail")
            (assert-eq (pg-lookup-comment db :table "t1") "orig table" "table comment restored on alter-multi fail")
            (assert-eq (pg-lookup-comment db :column "t1.note") "orig note" "col comment restored on alter-multi fail")
            (assert-eq (pg-lookup-comment db :column "t1.memo") nil "renamed col comment rolled back on alter-multi fail")
            """
        )
        self.assertIn("OK", out)

    def test_drop_cast_happy_alias_comment_cleanup_and_errors(self) -> None:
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

            ;; Create cast, add comment, then drop via normalized type aliases (Astra finding 5)
            (ex-ast (asql.sql:make-stmt-create-cast
                     :src-type "integer"
                     :dst-type "varchar"
                     :inout-p t
                     :context :explicit))
            (ex-ast '(:comment-on :cast "(integer AS varchar)" "int to varchar cast"))
            (assert-eq (pg-lookup-comment db :cast "(int4 AS character varying)")
                       "int to varchar cast" "cast comment matches via alias")
            (assert-true (pg-lookup-cast db "int4" "character varying") "cast present before drop")
            (assert-eq (exec-result-tag (ex-ast '(:drop-cast "int4" "character varying" nil t)))
                       "DROP CAST" "drop cast tag")
            (assert-eq (pg-lookup-cast db "integer" "varchar") nil "cast removed")
            (assert-eq (pg-lookup-comment db :cast "(integer AS varchar)") nil "cast comment removed on DROP CAST")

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
            (assert-true (stmt-touches-temp-p db '(:comment-on :policy "p_tmp ON t1" "temp pol"))
                         "shadowed temp comment policy touches temp")

            (ex-ast '(:create-policy "p_tmp" "t1" t :select nil nil nil))
            (ex-ast '(:create-policy "p_perm" "public.t1" t :insert nil nil nil))
            (ex-ast '(:comment-on :table "t1" "temp tbl note"))
            (ex-ast '(:comment-on :column "t1.a" "temp col note"))
            (ex-ast '(:comment-on :policy "p_tmp ON t1" "temp pol note"))
            (ex-ast '(:comment-on :table "public.t1" "perm tbl note"))
            (ex-ast '(:comment-on :column "public.t1.a" "perm col note"))
            (ex-ast '(:comment-on :policy "p_perm ON public.t1" "perm pol note"))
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
            (assert-eq (pg-lookup-comment db :policy "p_tmp ON pg_temp.t1") nil "temp t1 pol comment gone")
            (assert-eq (pg-lookup-comment db :table "t1") "perm tbl note" "perm t1 comment intact after temp drop")
            (assert-eq (pg-lookup-comment db :column "t1.a") "perm col note" "perm t1 col comment intact after temp drop")
            (assert-eq (pg-lookup-comment db :policy "p_perm ON t1") "perm pol note" "perm t1 pol comment intact")
            (assert-eq (length (pg-lookup-policies db "t1")) 1 "perm t1 policy intact via unqualified t1")
            (assert-eq (length (pg-lookup-policies db "public.t1")) 1 "perm t1 policy intact")

            ;; DROP TABLE perm t1 CASCADE cleans up perm t1 policies/comments + dependent v1 comments
            (ex "DROP TABLE public.t1 CASCADE")
            (assert-eq (pg-lookup-policies db "t1") nil "perm t1 policies removed")
            (assert-eq (pg-lookup-comment db :table "t1") nil "perm t1 comment removed")
            (assert-eq (pg-lookup-comment db :column "t1.a") nil "perm t1 col comment removed")
            (assert-eq (pg-lookup-comment db :policy "p_perm ON t1") nil "perm t1 pol comment removed")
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
            (ex-ast '(:comment-on :policy "mp ON s_meta.mt" "mp note"))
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
            (assert-eq (pg-lookup-comment db :policy "mp ON s_meta.mt") nil "mp comment cleaned")
            (assert-eq (pg-lookup-comment db :index "s_meta.mi") nil "s_meta.mi comment cleaned")
            (assert-eq (pg-lookup-comment db :type "s_meta.mty") nil "s_meta.mty comment cleaned")
            """
        )
        self.assertIn("OK", out)

    def test_tx_savepoint_rollback_and_isolation(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT)")
            (ex-ast (asql.sql:make-stmt-create-role :name "r1"))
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
