#!/usr/bin/env python3
"""Wave 54 S264 tests: PG GRANT/REVOKE, CREATE AGGREGATE, CREATE/DROP RULE, CREATE CAST.

Constructs S259's exact AST structs directly and executes them via
`exec-statement-1` so this suite runs independently before S263 parser merges.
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


class TestPgW54S264DdlCore(unittest.TestCase):
    def test_grant_revoke_happy_and_options(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT)")
            (ex "CREATE VIEW v1 AS SELECT id FROM t1")
            (ex "CREATE SEQUENCE s1")
            (ex "CREATE SCHEMA app")
            (ex-ast (asql.sql:make-stmt-create-role :name "r1"))
            (ex-ast (asql.sql:make-stmt-create-role :name "r2"))

            ;; GRANT SELECT, INSERT on table with GRANT OPTION
            (let ((res (ex-ast (asql.sql:make-stmt-grant
                                :privileges '("SELECT" "insert")
                                :obj-kind :table
                                :objects '("public.t1")
                                :grantees '("r1")
                                :with-grant-option t))))
              (assert-eq (exec-result-tag res) "GRANT" "grant table tag"))
            (let ((acls (pg-lookup-acls db :table "t1" "r1")))
              (assert-eq (length acls) 2 "two privs granted")
              (assert-true (every #'pg-acl-entry-grant-option-p acls) "grant option set")
              (assert-true (every (lambda (e) (string= (pg-acl-entry-grantor e) "postgres")) acls) "grantor set")
              ;; Mutating returned copy must not mutate catalog
              (setf (pg-acl-entry-grant-option-p (first acls)) nil))
            (assert-true (every #'pg-acl-entry-grant-option-p (pg-lookup-acls db :table "t1" "r1"))
                         "acl lookup returns fresh copy")

            ;; GRANT on view via both :table and :view
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("SELECT")
                     :obj-kind :table
                     :objects '("v1")
                     :grantees '("r1")))
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("SELECT")
                     :obj-kind :view
                     :objects '("v1")
                     :grantees '("r2")))
            (assert-eq (length (pg-lookup-acls db :table "v1" "r1")) 1 "view acl under :table")
            (assert-eq (length (pg-lookup-acls db :view "v1" "r2")) 1 "view acl under :view")

            ;; GRANT on sequence & schema (with PUBLIC case-insensitive)
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("USAGE")
                     :obj-kind :sequence
                     :objects '("public.s1")
                     :grantees '("r1")))
            (assert-eq (length (pg-lookup-acls db :sequence "s1" "r1")) 1 "seq acl canonicalized")
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("USAGE")
                     :obj-kind :schema
                     :objects '("app")
                     :grantees '("public")))
            (assert-eq (length (pg-lookup-acls db :schema "app" "PUBLIC")) 1 "PUBLIC grantee canonicalized")

            ;; GRANT ALL PRIVILEGES expands to 7 canonical table privileges; REVOKE ALL removes all 7
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("ALL PRIVILEGES")
                     :obj-kind :table
                     :objects '("t1")
                     :grantees '("r2")
                     :with-grant-option t))
            (assert-eq (length (pg-lookup-acls db :table "t1" "r2")) 7 "ALL expanded to 7 table privs")
            (ex-ast (asql.sql:make-stmt-revoke
                     :privileges '("SELECT")
                     :obj-kind :table
                     :objects '("t1")
                     :grantees '("r2")))
            (assert-eq (length (pg-lookup-acls db :table "t1" "r2")) 6 "partial REVOKE SELECT leaves 6")
            (ex-ast (asql.sql:make-stmt-revoke
                     :privileges '("UPDATE")
                     :obj-kind :table
                     :objects '("t1")
                     :grantees '("r2")
                     :grant-option-for t))
            (let ((upd (find "UPDATE" (pg-lookup-acls db :table "t1" "r2")
                             :key #'pg-acl-entry-privilege :test #'string=)))
              (assert-true upd "UPDATE kept after revoke grant option")
              (assert-eq (pg-acl-entry-grant-option-p upd) nil "UPDATE grant option cleared"))
            (let ((res (ex-ast (asql.sql:make-stmt-revoke
                                :privileges '("ALL")
                                :obj-kind :table
                                :objects '("t1")
                                :grantees '("r2")))))
              (assert-eq (exec-result-tag res) "REVOKE" "revoke tag"))
            (assert-eq (pg-lookup-acls db :table "t1" "r2") nil "r2 privs revoked")

            ;; REVOKE GRANT OPTION FOR keeps privilege, clears grant-option-p
            (ex-ast (asql.sql:make-stmt-revoke
                     :privileges '("SELECT")
                     :obj-kind :table
                     :objects '("t1")
                     :grantees '("r1")
                     :grant-option-for t))
            (let ((sel (find "SELECT" (pg-lookup-acls db :table "t1" "r1")
                             :key #'pg-acl-entry-privilege :test #'string=))
                  (ins (find "INSERT" (pg-lookup-acls db :table "t1" "r1")
                             :key #'pg-acl-entry-privilege :test #'string=)))
              (assert-true sel "SELECT kept after revoke grant option")
              (assert-eq (pg-acl-entry-grant-option-p sel) nil "SELECT grant option cleared")
              (assert-true ins "INSERT untouched")
              (assert-eq (pg-acl-entry-grant-option-p ins) t "INSERT grant option still t"))

            ;; REVOKE INSERT removes only INSERT
            (ex-ast (asql.sql:make-stmt-revoke
                     :privileges '("INSERT")
                     :obj-kind :table
                     :objects '("t1")
                     :grantees '("r1")))
            (assert-eq (length (pg-lookup-acls db :table "t1" "r1")) 1 "only SELECT remains")
            """
        )
        self.assertIn("OK", out)

    def test_grant_revoke_errors_and_atomicity(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT)")
            (ex-ast (asql.sql:make-stmt-create-role :name "r1"))
            (ex-ast (asql.sql:make-stmt-create-role :name "r_case"))

            ;; Missing grantee role -> 42704 (atomic: r1 not granted either)
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("SELECT")
                                 :obj-kind :table
                                 :objects '("t1")
                                 :grantees '("r1" "no_such_role"))))
             "42704" "grant missing role")
            (assert-eq (pg-lookup-acls db :table "t1" "r1") nil "grant atomic on missing role")

            ;; Case-sensitive role check -> 42704
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-revoke
                                 :privileges '("SELECT")
                                 :obj-kind :table
                                 :objects '("t1")
                                 :grantees '("R_CASE"))))
             "42704" "revoke wrong-case role")

            ;; Missing table/view/sequence/schema -> 42P01
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("SELECT")
                                 :obj-kind :table
                                 :objects '("t1" "missing_tbl")
                                 :grantees '("r1"))))
             "42P01" "grant missing table")
            (assert-eq (pg-lookup-acls db :table "t1" "r1") nil "grant atomic on missing table")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("SELECT")
                                 :obj-kind :view
                                 :objects '("t1")
                                 :grantees '("r1"))))
             "42P01" "grant :view on table fails")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("USAGE")
                                 :obj-kind :sequence
                                 :objects '("missing_seq")
                                 :grantees '("r1"))))
             "42P01" "grant missing sequence")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("USAGE")
                                 :obj-kind :schema
                                 :objects '("missing_schema")
                                 :grantees '("r1"))))
             "42P01" "grant missing schema")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-revoke
                                 :privileges '("USAGE")
                                 :obj-kind :schema
                                 :objects '("missing_schema")
                                 :grantees '("r1"))))
             "42P01" "revoke missing schema")

            ;; Missing role object on :role -> 42704
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("USAGE")
                                 :obj-kind :role
                                 :objects '("missing_role")
                                 :grantees '("r1"))))
             "42704" "grant missing role object")

            ;; Empty lists -> 42601
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges nil :obj-kind :table :objects '("t1") :grantees '("r1"))))
             "42601" "empty privileges")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("SELECT") :obj-kind :table :objects nil :grantees '("r1"))))
             "42601" "empty objects")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("SELECT") :obj-kind :table :objects '("t1") :grantees nil)))
             "42601" "empty grantees")
            """
        )
        self.assertIn("OK", out)

    def test_create_aggregate_and_lookup(self) -> None:
        out = _run_test(
            """
            ;; Alist options happy path
            (let ((res (ex-ast (asql.sql:make-stmt-create-aggregate
                                :name "public.my_sum"
                                :args '("int4")
                                :options '((:sfunc . "int4pl")
                                           (:stype . "int4")
                                           (:finalfunc . "my_fin")
                                           (:initcond . "0"))))))
              (assert-eq (exec-result-tag res) "CREATE AGGREGATE" "create agg tag"))
            (let ((a (pg-lookup-aggregate db "my_sum" '("integer"))))
              (assert-true a "lookup normalized args")
              (assert-eq (pg-aggregate-def-sfunc a) "int4pl" "sfunc")
              (assert-eq (pg-aggregate-def-stype a) "integer" "stype normalized")
              (assert-eq (pg-aggregate-def-finalfunc a) "my_fin" "finalfunc")
              (assert-eq (pg-aggregate-def-initcond a) "0" "initcond")
              ;; Mutating copy must not leak
              (setf (pg-aggregate-def-sfunc a) "corrupted"))
            (assert-eq (pg-aggregate-def-sfunc (pg-lookup-aggregate db "MY_SUM")) "int4pl"
                       "2-arg lookup unaffected by copy mutation")

            ;; Duplicate without OR REPLACE -> 42723
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-aggregate
                                 :name "my_sum"
                                 :args '("integer")
                                 :options '((:sfunc . "int4pl") (:stype . "integer")))))
             "42723" "duplicate aggregate")

            ;; OR REPLACE updates existing definition
            (ex-ast (asql.sql:make-stmt-create-aggregate
                     :name "my_sum"
                     :args '("integer")
                     :options '((:sfunc . "int4mi") (:stype . "bigint"))
                     :or-replace t))
            (assert-eq (pg-aggregate-def-sfunc (pg-lookup-aggregate db "my_sum" '("int4")))
                       "int4mi" "or-replace updated sfunc")
            (assert-eq (pg-aggregate-def-stype (pg-lookup-aggregate db "my_sum" '("int4")))
                       "bigint" "or-replace updated stype")

            ;; Plist options & wildcard (*) arg
            (ex-ast (asql.sql:make-stmt-create-aggregate
                     :name "my_cnt"
                     :args '("*")
                     :options '(:sfunc "cnt_step" :stype "bigint")))
            (assert-true (pg-lookup-aggregate db "my_cnt" '("*")) "wildcard arg aggregate found")

            ;; Missing SFUNC / STYPE -> 42P17
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-aggregate
                                 :name "bad1" :args '("int") :options '((:stype . "int")))))
             "42P17" "missing sfunc")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-aggregate
                                 :name "bad2" :args '("int") :options '((:sfunc . "f")))))
             "42P17" "missing stype")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-aggregate
                                 :name "bad3" :args '("int") :options '((:sfunc . "  ") (:stype . "int")))))
             "42P17" "empty sfunc")
            """
        )
        self.assertIn("OK", out)

    def test_create_drop_rule_and_lookup(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE items (id INT)")
            (ex "CREATE VIEW items_v AS SELECT id FROM items")

            ;; Missing target -> 42P01
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-rule
                                 :name "r1" :table "no_such" :event :insert :instead-p t)))
             "42P01" "create rule missing table")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-rule
                                 :name "r1" :table "no_such" :if-exists t)))
             "42P01" "drop rule missing table even with if-exists")

            ;; Create rules on table & view
            (let ((res (ex-ast (asql.sql:make-stmt-create-rule
                                :name "r_ins"
                                :table "public.items"
                                :event :insert
                                :instead-p t
                                :actions nil))))
              (assert-eq (exec-result-tag res) "CREATE RULE" "create rule tag"))
            (ex-ast (asql.sql:make-stmt-create-rule
                     :name "r_upd"
                     :table "items"
                     :event :update
                     :instead-p nil
                     :actions (list (p1 "SELECT 1"))))
            (ex-ast (asql.sql:make-stmt-create-rule
                     :name "r_view"
                     :table "items_v"
                     :event :delete
                     :instead-p t))
            (assert-eq (length (pg-lookup-rules db "items")) 2 "two rules on items")
            (assert-eq (length (pg-lookup-rules db "items" :insert)) 1 "one insert rule")
            (assert-eq (pg-rule-def-instead-p (first (pg-lookup-rules db "items" :insert))) t "instead-p true")
            (assert-eq (length (pg-rule-def-actions (first (pg-lookup-rules db "items" :update)))) 1 "update action kept")
            (assert-eq (length (pg-lookup-rules db "items_v" :delete)) 1 "view rule found")

            ;; Duplicate without OR REPLACE -> 42710
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-rule
                                 :name "R_INS" :table "items" :event :insert :instead-p nil)))
             "42710" "duplicate rule")

            ;; OR REPLACE updates in place
            (ex-ast (asql.sql:make-stmt-create-rule
                     :name "r_ins" :table "items" :event :insert :instead-p nil :or-replace t))
            (assert-eq (length (pg-lookup-rules db "items")) 2 "or-replace keeps rule count")
            (assert-eq (pg-rule-def-instead-p (first (pg-lookup-rules db "items" :insert))) nil "instead-p replaced")

            ;; DROP RULE missing without IF EXISTS -> 42704; with IF EXISTS succeeds
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-drop-rule :name "no_rule" :table "items")))
             "42704" "drop missing rule")
            (assert-eq (exec-result-tag
                        (ex-ast (asql.sql:make-stmt-drop-rule :name "no_rule" :table "items" :if-exists t)))
                       "DROP RULE" "drop missing rule if exists")

            ;; Drop existing rule
            (assert-eq (exec-result-tag
                        (ex-ast (asql.sql:make-stmt-drop-rule :name "R_INS" :table "public.items")))
                       "DROP RULE" "drop existing rule")
            (assert-eq (length (pg-lookup-rules db "items")) 1 "one rule remains")
            (assert-eq (pg-lookup-rules db "items" :insert) nil "insert rule dropped")

            ;; Invalid event -> 42601
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-rule
                                 :name "bad_ev" :table "items" :event :truncate)))
             "42601" "invalid rule event")
            """
        )
        self.assertIn("OK", out)

    def test_create_cast_and_lookup(self) -> None:
        out = _run_test(
            """
            ;; WITH FUNCTION (:explicit default)
            (let ((res (ex-ast (asql.sql:make-stmt-create-cast
                                :src-type "int4"
                                :dst-type "text"
                                :func "int4_to_text"))))
              (assert-eq (exec-result-tag res) "CREATE CAST" "create cast tag"))
            (let ((c (pg-lookup-cast db "integer" "text")))
              (assert-true c "cast found via normalized src type")
              (assert-eq (pg-cast-def-func c) "int4_to_text" "cast func")
              (assert-eq (pg-cast-def-context c) :explicit "default explicit context")
              (assert-eq (pg-cast-def-inout-p c) nil "inout-p nil"))

            ;; WITH INOUT (:implicit) and WITHOUT FUNCTION (:assignment)
            (ex-ast (asql.sql:make-stmt-create-cast
                     :src-type "varchar" :dst-type "jsonb" :inout-p t :context :implicit))
            (assert-eq (pg-cast-def-inout-p (pg-lookup-cast db "character varying" "jsonb")) t "inout cast")
            (assert-eq (pg-cast-def-context (pg-lookup-cast db "character varying" "jsonb")) :implicit "implicit context")

            (ex-ast (asql.sql:make-stmt-create-cast
                     :src-type "bigint" :dst-type "numeric" :context :assignment))
            (assert-eq (pg-cast-def-context (pg-lookup-cast db "int8" "decimal")) :assignment "assignment context")

            ;; Duplicate -> 42710 (even via type alias)
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-cast
                                 :src-type "integer" :dst-type "text" :func "other")))
             "42710" "duplicate cast")

            ;; Self-cast -> 42P17 (even via type alias)
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-cast
                                 :src-type "int4" :dst-type "integer" :context :explicit)))
             "42P17" "self cast rejected")

            ;; Invalid arguments -> 42601
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-cast :src-type "" :dst-type "text")))
             "42601" "empty src-type")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-cast :src-type "text" :dst-type "  ")))
             "42601" "empty dst-type")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-cast
                                 :src-type "text" :dst-type "bigint" :func "f" :inout-p t)))
             "42601" "conflicting func and inout")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-create-cast
                                 :src-type "text" :dst-type "bigint" :context :bogus)))
             "42601" "invalid context")
            """
        )
        self.assertIn("OK", out)

    def test_tx_and_savepoint_rollback(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT)")
            (ex-ast (asql.sql:make-stmt-create-role :name "r1"))

            ;; All 6 ASTs wired into stmt-schema-mutating-p and tx-replayable-p
            (dolist (s (list (asql.sql:make-stmt-grant :privileges '("SELECT") :obj-kind :table :objects '("t1") :grantees '("r1"))
                             (asql.sql:make-stmt-revoke :privileges '("SELECT") :obj-kind :table :objects '("t1") :grantees '("r1"))
                             (asql.sql:make-stmt-create-aggregate :name "a" :args '("int") :options '((:sfunc . "f") (:stype . "int")))
                             (asql.sql:make-stmt-create-rule :name "ru" :table "t1" :event :insert)
                             (asql.sql:make-stmt-drop-rule :name "ru" :table "t1")
                             (asql.sql:make-stmt-create-cast :src-type "int" :dst-type "text")))
              (assert-true (stmt-schema-mutating-p s) "stmt-schema-mutating-p")
              (assert-true (tx-replayable-p s) "tx-replayable-p"))

            ;; Full transaction ROLLBACK
            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-grant :privileges '("SELECT") :obj-kind :table :objects '("t1") :grantees '("r1")))
            (ex-ast (asql.sql:make-stmt-create-aggregate :name "agg_tx" :args '("int") :options '((:sfunc . "f") (:stype . "int"))))
            (ex-ast (asql.sql:make-stmt-create-rule :name "rule_tx" :table "t1" :event :insert))
            (ex-ast (asql.sql:make-stmt-create-cast :src-type "int" :dst-type "text" :func "f"))
            (assert-eq (length (pg-lookup-acls db :table "t1" "r1")) 1 "acl in tx")
            (assert-true (pg-lookup-aggregate db "agg_tx") "agg in tx")
            (assert-eq (length (pg-lookup-rules db "t1")) 1 "rule in tx")
            (assert-true (pg-lookup-cast db "integer" "text") "cast in tx")
            (ex "ROLLBACK")
            (assert-eq (pg-lookup-acls db :table "t1" "r1") nil "acl rolled back")
            (assert-eq (pg-lookup-aggregate db "agg_tx") nil "agg rolled back")
            (assert-eq (pg-lookup-rules db "t1") nil "rule rolled back")
            (assert-eq (pg-lookup-cast db "integer" "text") nil "cast rolled back")

            ;; Savepoint rollback (including double rollback to same savepoint)
            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-grant :privileges '("SELECT") :obj-kind :table :objects '("t1") :grantees '("r1") :with-grant-option t))
            (ex-ast (asql.sql:make-stmt-create-aggregate :name "agg_sp" :args '("int") :options '((:sfunc . "f1") (:stype . "int"))))
            (ex-ast (asql.sql:make-stmt-create-rule :name "rule_sp" :table "t1" :event :insert))
            (ex "SAVEPOINT sp1")
            (ex-ast (asql.sql:make-stmt-revoke :privileges '("SELECT") :obj-kind :table :objects '("t1") :grantees '("r1") :grant-option-for t))
            (ex-ast (asql.sql:make-stmt-create-aggregate :name "agg_sp" :args '("int") :options '((:sfunc . "f2") (:stype . "bigint")) :or-replace t))
            (ex-ast (asql.sql:make-stmt-drop-rule :name "rule_sp" :table "t1"))
            (ex-ast (asql.sql:make-stmt-create-cast :src-type "int" :dst-type "text" :func "f"))
            (assert-eq (pg-acl-entry-grant-option-p (first (pg-lookup-acls db :table "t1" "r1"))) nil "gof inside sp1")
            (assert-eq (pg-aggregate-def-sfunc (pg-lookup-aggregate db "agg_sp")) "f2" "agg replaced in sp1")
            (assert-eq (pg-lookup-rules db "t1") nil "rule dropped in sp1")
            (assert-true (pg-lookup-cast db "integer" "text") "cast added in sp1")
            (ex "ROLLBACK TO SAVEPOINT sp1")
            (assert-eq (pg-acl-entry-grant-option-p (first (pg-lookup-acls db :table "t1" "r1"))) t "grant option restored")
            (assert-eq (pg-aggregate-def-sfunc (pg-lookup-aggregate db "agg_sp")) "f1" "agg restored")
            (assert-eq (length (pg-lookup-rules db "t1")) 1 "rule restored")
            (assert-eq (pg-lookup-cast db "integer" "text") nil "cast removed")
            ;; Mutate again and rollback to sp1 a second time
            (ex-ast (asql.sql:make-stmt-create-cast :src-type "int" :dst-type "text" :func "f"))
            (ex "ROLLBACK TO SAVEPOINT sp1")
            (assert-eq (pg-lookup-cast db "integer" "text") nil "double rollback to sp1 works")
            (ex "RELEASE SAVEPOINT sp1")
            (ex "COMMIT")
            (assert-eq (length (pg-lookup-acls db :table "t1" "r1")) 1 "acl persisted on commit")
            (assert-eq (pg-aggregate-def-sfunc (pg-lookup-aggregate db "agg_sp")) "f1" "agg persisted on commit")
            (assert-eq (length (pg-lookup-rules db "t1")) 1 "rule persisted on commit")
            """
        )
        self.assertIn("OK", out)

    def test_sqlite_dialect_rejected(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT)")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-grant
                                              :privileges '("SELECT") :obj-kind :table :objects '("t1") :grantees '("PUBLIC"))))
                          "sqlite grant rejected")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-revoke
                                              :privileges '("SELECT") :obj-kind :table :objects '("t1") :grantees '("PUBLIC"))))
                          "sqlite revoke rejected")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-create-aggregate
                                              :name "a1" :args '("int") :options '((:sfunc . "f") (:stype . "int")))))
                          "sqlite create aggregate rejected")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-create-rule
                                              :name "ru1" :table "t1" :event :insert)))
                          "sqlite create rule rejected")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-drop-rule
                                              :name "ru1" :table "t1")))
                          "sqlite drop rule rejected")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-create-cast
                                              :src-type "int" :dst-type "text")))
                          "sqlite create cast rejected")
            """,
            dialect="sqlite",
        )
        self.assertIn("OK", out)

    def test_astra_r1_cleanup_validation_and_s263_alignment(self) -> None:
        out = _run_test(
            """
            (ex "CREATE SCHEMA sc1")
            (ex "CREATE SCHEMA empty_sc")
            (ex "CREATE TABLE t1 (id INT, a INT, b INT)")
            (ex "CREATE TABLE sc1.st1 (id INT)")
            (ex "CREATE VIEW v1 AS SELECT id FROM t1")
            (ex "CREATE SEQUENCE s1")
            (ex-ast (asql.sql:make-stmt-create-role :name "r1"))
            (ex-ast (asql.sql:make-stmt-create-role :name "r2"))

            ;; 1. PUBLIC WITH GRANT OPTION -> 0LP01 (atomic: r1 not granted either)
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("SELECT") :obj-kind :table
                                 :objects '("t1") :grantees '("r1" "PUBLIC")
                                 :with-grant-option t)))
             "0LP01" "PUBLIC with grant option rejected")
            (assert-eq (pg-lookup-acls db :table "t1" "r1") nil "PUBLIC wgo rejection is atomic")

            ;; 2. Invalid privilege for kind -> 0LP01; unknown object kind -> 42601
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("EXECUTE") :obj-kind :table
                                 :objects '("t1") :grantees '("r1"))))
             "0LP01" "EXECUTE invalid on table")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("SELECT") :obj-kind :schema
                                 :objects '("sc1") :grantees '("r1"))))
             "0LP01" "SELECT invalid on schema")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("BOGUS") :obj-kind :table
                                 :objects '("t1") :grantees '("r1"))))
             "0LP01" "BOGUS privilege rejected")
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("SELECT") :obj-kind :bogus-kind
                                 :objects '("t1") :grantees '("r1"))))
             "42601" "unknown obj-kind rejected")

            ;; 3. Canonicalize view ACL identity: GRANT ON TABLE v and REVOKE ON VIEW v match
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("SELECT") :obj-kind :table
                     :objects '("v1") :grantees '("r1")))
            (assert-eq (pg-acl-entry-obj-kind (first (pg-lookup-acls db :table "v1" "r1"))) :view
                       "view stored under :view even when granted via :table")
            (assert-eq (length (pg-lookup-acls db :view "v1" "r1")) 1 "lookup via :view matches")
            (ex-ast (asql.sql:make-stmt-revoke
                     :privileges '("SELECT") :obj-kind :view
                     :objects '("v1") :grantees '("r1")))
            (assert-eq (pg-lookup-acls db :table "v1" "r1") nil "REVOKE ON VIEW cleared GRANT ON TABLE")
            (assert-eq (pg-lookup-acls db :view "v1" "r1") nil "REVOKE ON VIEW cleared :view entry")

            ;; 4. Column-level privileges (:update "a" "b") and pseudo-roles
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '((:update "a" "b")) :obj-kind :table
                     :objects '("t1") :grantees '("current_user")))
            (assert-eq (length (pg-lookup-acls db :table "t1" "postgres")) 2 "current_user resolved to postgres")
            (assert-true (find "UPDATE(a)" (pg-lookup-acls db :table "t1" "postgres")
                               :key #'pg-acl-entry-privilege :test #'string=) "UPDATE(a) stored")
            (ex-ast (asql.sql:make-stmt-revoke
                     :privileges '((:update "a")) :obj-kind :table
                     :objects '("t1") :grantees '("current_role")))
            (assert-eq (length (pg-lookup-acls db :table "t1" "postgres")) 1 "UPDATE(a) revoked via current_role")
            (ex-ast (asql.sql:make-stmt-revoke
                     :privileges '("UPDATE") :obj-kind :table
                     :objects '("t1") :grantees '("session_user")))
            (assert-eq (pg-lookup-acls db :table "t1" "postgres") nil "table-level UPDATE revoked UPDATE(b)")

            ;; 5. ALL expansion on sequence & schema + ALL TABLES IN SCHEMA
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("ALL") :obj-kind :sequence
                     :objects '("s1") :grantees '("r1")))
            (assert-eq (length (pg-lookup-acls db :sequence "s1" "r1")) 3 "ALL on sequence -> 3 privs")
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("ALL") :obj-kind :schema
                     :objects '("sc1") :grantees '("r1")))
            (assert-eq (length (pg-lookup-acls db :schema "sc1" "r1")) 2 "ALL on schema -> 2 privs")
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("SELECT") :obj-kind :all-tables-in-schema
                     :objects '("sc1") :grantees '("r1")))
            (assert-eq (length (pg-lookup-acls db :table "sc1.st1" "r1")) 1 "all-tables-in-schema expanded")
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("SELECT") :obj-kind :all-tables-in-schema
                     :objects '("empty_sc") :grantees '("r1")))
            (assert-err
             (lambda () (ex-ast (asql.sql:make-stmt-grant
                                 :privileges '("SELECT") :obj-kind :all-tables-in-schema
                                 :objects '("no_such_sc") :grantees '("r1"))))
             "42P01" "all-tables-in-schema missing schema")

            ;; 6. DROP cleanup: DROP VIEW, DROP TABLE, DROP ROLE, DROP SCHEMA CASCADE
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("SELECT") :obj-kind :table
                     :objects '("t1" "v1") :grantees '("r1" "r2")))
            (ex-ast (asql.sql:make-stmt-create-rule :name "r_t1" :table "t1" :event :insert))
            (ex-ast (asql.sql:make-stmt-create-rule :name "r_v1" :table "v1" :event :select))
            (ex-ast (asql.sql:make-stmt-create-rule :name "r_st1" :table "sc1.st1" :event :delete))

            ;; DROP ROLE prunes r2 ACLs while leaving r1 intact
            (ex-ast (asql.sql:make-stmt-drop-role :names '("r2")))
            (assert-eq (pg-lookup-acls db :table "t1" "r2") nil "r2 ACL pruned on DROP ROLE")
            (assert-eq (length (pg-lookup-acls db :table "t1" "r1")) 1 "r1 ACL preserved")

            ;; DROP VIEW cleans up view ACLs and rules
            (ex "DROP VIEW v1")
            (assert-eq (pg-lookup-acls db :view "v1") nil "v1 ACLs removed on DROP VIEW")
            (assert-eq (pg-lookup-rules db "v1") nil "v1 rules removed on DROP VIEW")

            ;; DROP TABLE cleans up table ACLs and rules
            (ex "DROP TABLE t1")
            (assert-eq (pg-lookup-acls db :table "t1") nil "t1 ACLs removed on DROP TABLE")
            (assert-eq (pg-lookup-rules db "t1") nil "t1 rules removed on DROP TABLE")

            ;; DROP SCHEMA CASCADE cleans up schema, table, type, domain, routine, and rule entries
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("USAGE") :obj-kind :type
                     :objects '("sc1.my_type") :grantees '("r1")))
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("USAGE") :obj-kind :domain
                     :objects '("sc1.my_dom") :grantees '("r1")))
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("EXECUTE") :obj-kind :function
                     :objects '("sc1.my_fn") :grantees '("r1")))
            (assert-eq (length (pg-lookup-acls db :routine "sc1.my_fn" "r1")) 1
                       "GRANT ON FUNCTION visible via :routine")
            (ex-ast (asql.sql:make-stmt-revoke
                     :privileges '("EXECUTE") :obj-kind :routine
                     :objects '("sc1.my_fn") :grantees '("r1")))
            (assert-eq (pg-lookup-acls db :function "sc1.my_fn" "r1") nil
                       "REVOKE ON ROUTINE cleared GRANT ON FUNCTION")
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("EXECUTE") :obj-kind :procedure
                     :objects '("sc1.my_proc") :grantees '("r1")))
            (ex "DROP SCHEMA sc1 CASCADE")
            (assert-eq (pg-lookup-acls db :schema "sc1") nil "sc1 ACLs removed")
            (assert-eq (pg-lookup-acls db :table "sc1.st1") nil "sc1.st1 ACLs removed")
            (assert-eq (pg-lookup-acls db :type "sc1.my_type") nil "sc1.my_type ACLs removed")
            (assert-eq (pg-lookup-acls db :domain "sc1.my_dom") nil "sc1.my_dom ACLs removed")
            (assert-eq (pg-lookup-acls db :routine "sc1.my_proc") nil "sc1.my_proc ACLs removed")
            (assert-eq (pg-lookup-rules db "sc1.st1") nil "sc1.st1 rules removed")

            ;; DROP ROLE also prunes entries where dropped role was GRANTOR
            (ex "CREATE TABLE t_grantor (id INT)")
            (ex-ast (asql.sql:make-stmt-create-role :name "g_role"))
            (ex-ast (asql.sql:make-stmt-set-role :name "g_role" :kind :role))
            (ex-ast (asql.sql:make-stmt-grant
                     :privileges '("SELECT") :obj-kind :table
                     :objects '("t_grantor") :grantees '("r1")))
            (assert-eq (pg-acl-entry-grantor (first (pg-lookup-acls db :table "t_grantor" "r1")))
                       "g_role" "grantor recorded as g_role")
            (ex-ast (asql.sql:make-stmt-set-role :name nil :kind :role :reset-p t))
            (ex-ast (asql.sql:make-stmt-drop-role :names '("g_role")))
            (assert-eq (pg-lookup-acls db :table "t_grantor" "r1") nil
                       "ACL pruned when grantor role dropped")
            """
        )
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
