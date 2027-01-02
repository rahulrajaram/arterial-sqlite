#!/usr/bin/env python3
"""Wave 56 S271 tests: S266 AST structs + COMMENT ON CONSTRAINT validation.

Constructs S266 AST structs directly in Lisp and executes them via
`exec-statement-1` so this suite runs independently before S270 parser merges.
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


class TestPgW56S271DdlCore(unittest.TestCase):
    def test_create_enum_lifecycle_and_errors(self) -> None:
        out = _run_test(
            """
            (ex "CREATE SCHEMA s1")
            (ex "CREATE TYPE comp_t AS (a INT)")
            (ex "CREATE DOMAIN dom_t AS INT")

            ;; Predicates + deep copy isolation
            (let* ((lbls (list (copy-seq "sad") (copy-seq "OK") (copy-seq "ok")))
                   (st (asql.sql:make-stmt-create-enum :name "public.Mood" :labels lbls)))
              (assert-true (stmt-schema-mutating-p st) "enum schema mutating")
              (assert-true (tx-replayable-p st) "enum tx replayable")
              (assert-eq (stmt-touches-temp-p db st) nil "perm enum not temp")
              (assert-true (stmt-touches-temp-p
                            db (asql.sql:make-stmt-create-enum :name "pg_temp.tmood" :labels '("a")))
                           "pg_temp enum touches temp")
              (assert-eq (exec-result-tag (ex-ast st)) "CREATE TYPE" "create enum tag")
              (setf (char (first lbls) 0) #\\Z))

            (let ((def (pg-lookup-enum db "mood")))
              (assert-true def "enum found case-insensitive")
              (assert-eq (pg-enum-def-name def) "mood" "enum name canonicalized")
              (assert-eq (pg-enum-def-labels def) '("sad" "OK" "ok") "enum labels intact & case-sensitive")
              (setf (char (pg-enum-def-name def) 0) #\\X)
              (setf (char (first (pg-enum-def-labels def)) 0) #\\X))
            (let ((def2 (pg-lookup-enum db "PUBLIC.MOOD")))
              (assert-eq (pg-enum-def-name def2) "mood" "enum name copy isolated")
              (assert-eq (pg-enum-def-labels def2) '("sad" "OK" "ok") "enum labels copy isolated"))

            ;; Empty enum labels allowed (PG 9.1+)
            (assert-eq (exec-result-tag
                        (ex-ast (asql.sql:make-stmt-create-enum :name "empty_e" :labels nil)))
                       "CREATE TYPE" "empty enum allowed")
            (assert-eq (pg-enum-def-labels (pg-lookup-enum db "empty_e")) nil "empty labels stored")

            ;; Validation errors
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-enum :name "" :labels '("a"))))
                        "42601" "empty enum name")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-enum :name "bad_l" :labels '(123))))
                        "42601" "non-string enum label")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-enum :name "dup_l" :labels '("a" "b" "a"))))
                        "42710" "duplicate enum label")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-enum :name "mood" :labels '("x"))))
                        "42710" "duplicate enum type")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-enum :name "comp_t" :labels '("x"))))
                        "42710" "enum collides with composite type")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-enum :name "dom_t" :labels '("x"))))
                        "42710" "enum collides with domain")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-enum :name "no_sc.e1" :labels '("x"))))
                        "3F000" "enum unknown schema")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-enum :name "pg_catalog.e1" :labels '("x"))))
                        "42501" "enum pg_catalog denied")

            ;; DROP TYPE cleans up enum and :type comment; mixed drop atomicity
            (ex-ast '(:comment-on :type "mood" "mood enum note"))
            (assert-eq (pg-lookup-comment db :type "mood") "mood enum note" "enum comment stored")
            (assert-err (lambda () (ex "DROP TYPE mood, no_such_type")) "42704" "mixed drop missing fails")
            (assert-true (pg-lookup-enum db "mood") "mood survives failed mixed DROP TYPE")
            (assert-eq (pg-lookup-comment db :type "mood") "mood enum note" "mood comment survives")
            (assert-eq (exec-result-tag (ex "DROP TYPE mood, comp_t")) "DROP TYPE" "mixed drop enum+comp")
            (assert-eq (pg-lookup-enum db "mood") nil "mood dropped")
            (assert-eq (pg-lookup-comment db :type "mood") nil "mood comment pruned on drop")
            (assert-err (lambda () (ex "DROP TYPE mood")) "42704" "second drop mood missing")
            (assert-eq (exec-result-tag (ex "DROP TYPE IF EXISTS mood")) "DROP TYPE" "drop missing if exists")

            ;; DROP SCHEMA CASCADE cleans up schema enum and operator
            (ex-ast (asql.sql:make-stmt-create-enum :name "s1.s_enum" :labels '("x" "y")))
            (ex-ast (asql.sql:make-stmt-create-operator :name "s1.===" :options '((:function . "s_op_fn"))))
            (ex-ast '(:comment-on :type "s1.s_enum" "schema enum note"))
            (ex "DROP SCHEMA s1 CASCADE")
            (assert-eq (pg-lookup-enum db "s1.s_enum") nil "schema enum dropped on DROP SCHEMA CASCADE")
            (assert-eq (pg-lookup-operator db "s1.===") nil "schema operator dropped on DROP SCHEMA CASCADE")
            (assert-eq (pg-lookup-comment db :type "s1.s_enum") nil "schema enum comment cleaned")

            ;; Isolated tx replay helper tracks permanent enums & clears stale override
            (ex-ast (asql.sql:make-stmt-create-enum :name "iso_perm_e" :labels '("a")))
            (ex-ast (asql.sql:make-stmt-create-enum :name "pg_temp.iso_temp_e" :labels '("b")))
            (let ((mixed-drop (asql.sql:make-stmt-drop-type :names '("pg_temp.iso_temp_e" "iso_perm_e"))))
              (ex "BEGIN")
              (setf (gethash db *tx-drop-type-perm-names*) (cons :stale '("junk")))
              (let ((old-shared (asql-db-shared db))
                    (dummy-shared (open-db ":memory:")))
                (setf (asql-db-shared db) dummy-shared)
                (unwind-protect
                     (progn
                       (ex-ast mixed-drop)
                       (let ((saved (gethash db *tx-drop-type-perm-names*)))
                         (assert-true saved "mixed enum drop records perm names")
                         (assert-eq (cdr saved) '("iso_perm_e") "only permanent enum recorded for replay"))
                       ;; Enum-only permanent drop clears stale override
                       (ex-ast (asql.sql:make-stmt-create-enum :name "iso_perm2" :labels '("c")))
                       (ex-ast (asql.sql:make-stmt-drop-type :names '("iso_perm2")))
                       (assert-eq (gethash db *tx-drop-type-perm-names*) nil "enum-only perm drop clears stale override"))
                  (setf (asql-db-shared db) old-shared)))
              (ex "ROLLBACK"))
            """
        )
        self.assertIn("OK", out)

    def test_create_operator_lifecycle_and_errors(self) -> None:
        out = _run_test(
            """
            (let* ((opts (list (cons :function (copy-seq "my_eq"))
                               (cons :leftarg (copy-seq "integer"))
                               (cons :rightarg (copy-seq "integer"))))
                   (st (asql.sql:make-stmt-create-operator :name "public.===" :options opts)))
              (assert-true (stmt-schema-mutating-p st) "operator schema mutating")
              (assert-true (tx-replayable-p st) "operator tx replayable")
              (assert-eq (exec-result-tag (ex-ast st)) "CREATE OPERATOR" "create op tag")
              (setf (char (cdr (first opts)) 0) #\\Z))

            ;; Lookup normalized (public. stripped, int4 alias normalized) & copy isolated
            (let ((def (pg-lookup-operator db "===" "int4" "int4")))
              (assert-true def "operator found via normalized alias")
              (assert-eq (pg-operator-def-name def) "===" "op name normalized")
              (assert-eq (pg-operator-def-function def) "my_eq" "op fn intact after input mutation")
              (setf (char (pg-operator-def-function def) 0) #\\X))
            (assert-eq (pg-operator-def-function (pg-lookup-operator db "===" "integer" "integer"))
                       "my_eq" "op fn copy isolated")

            ;; :procedure option and plist form + overload with different arg types
            (ex-ast (asql.sql:make-stmt-create-operator
                     :name "==="
                     :options '(:procedure "my_text_eq" :leftarg "text" :rightarg "text")))
            (assert-eq (pg-operator-def-function (pg-lookup-operator db "===" "text" "text"))
                       "my_text_eq" "overloaded operator stored")
            (ex-ast (asql.sql:make-stmt-create-operator
                     :name "@@"
                     :options '((:function . "bare_fn"))))
            (assert-eq (pg-operator-def-function (pg-lookup-operator db "@@"))
                       "bare_fn" "operator without left/rightarg stored")

            ;; Errors
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-operator
                                            :name "" :options '((:function . "f")))))
                        "42601" "empty operator name")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-operator
                                            :name "+++" :options '((:leftarg . "int")))))
                        "42P17" "missing function/procedure")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-operator
                                            :name "+++" :options '((:function . "   ")))))
                        "42P17" "blank function")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-operator
                                            :name "===" :options '((:function . "dup") (:leftarg . "int4") (:rightarg . "int4")))))
                        "42723" "duplicate operator")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-operator
                                            :name "no_such_sc.===" :options '((:function . "f")))))
                        "3F000" "operator unknown schema")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-create-operator
                                            :name "pg_catalog.===" :options '((:function . "f")))))
                        "42501" "operator pg_catalog denied")
            """
        )
        self.assertIn("OK", out)

    def test_alter_index_actions_and_errors(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT, val TEXT)")
            (ex "CREATE INDEX idx1 ON t1 (id)")
            (ex "CREATE INDEX idx_part ON t1 (val)")
            (ex "CREATE SCHEMA s_idx")
            (ex "CREATE TEMP TABLE tt1 (id INT)")
            (ex "CREATE INDEX tidx1 ON tt1 (id)")

            ;; Predicates
            (let ((st (asql.sql:make-stmt-alter-index :name "idx1" :action :rename-to :args "idx2")))
              (assert-true (stmt-schema-mutating-p st) "alter index schema mutating")
              (assert-true (tx-replayable-p st) "alter index tx replayable")
              (assert-eq (stmt-touches-temp-p db st) nil "perm index not temp"))
            (assert-true (stmt-touches-temp-p
                          db (asql.sql:make-stmt-alter-index :name "tidx1" :action :rename-to :args "tidx2"))
                         "temp index touches temp")

            ;; Missing index -> 42P01 without IF EXISTS, ok with IF EXISTS
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                            :name "no_idx" :action :rename-to :args "x")))
                        "42P01" "alter missing index")
            (assert-eq (exec-result-tag (ex-ast (asql.sql:make-stmt-alter-index
                                                 :name "no_idx" :action :rename-to :args "x" :if-exists t)))
                       "ALTER INDEX" "alter missing index if exists")

            ;; Rename moves index & :index comment
            (ex-ast '(:comment-on :index "idx1" "primary lookup idx"))
            (assert-eq (exec-result-tag (ex-ast (asql.sql:make-stmt-alter-index
                                                 :name "idx1" :action :rename-to :args "idx2")))
                       "ALTER INDEX" "rename index tag")
            (assert-eq (gethash "idx1" (asql-db-indexes db)) nil "old index key removed")
            (assert-true (gethash "idx2" (asql-db-indexes db)) "new index key present")
            (assert-eq (asql-index-name (gethash "idx2" (asql-db-indexes db))) "idx2" "index struct name updated")
            (assert-eq (pg-lookup-comment db :index "idx1") nil "old index comment removed")
            (assert-eq (pg-lookup-comment db :index "idx2") "primary lookup idx" "index comment moved")

            ;; Temp rename
            (ex-ast (asql.sql:make-stmt-alter-index :name "tidx1" :action :rename-to :args '("tidx2")))
            (assert-eq (gethash "tidx1" (db-temp-indexes db)) nil "old temp index removed")
            (assert-true (gethash "tidx2" (db-temp-indexes db)) "new temp index present")

            ;; Rename collision -> 42P07
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                            :name "idx2" :action :rename-to :args "idx_part")))
                        "42P07" "rename collision")

            ;; Schema-qualified rename preserves schema prefix & moves :index comment
            (ex "CREATE TABLE s_idx.st (id INT)")
            (ex-ast (asql.sql:make-stmt-create-index :name "s_idx.si1" :table "s_idx.st" :columns '("id")))
            (ex-ast '(:comment-on :index "s_idx.si1" "schema idx note"))
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                            :name "s_idx.si1" :action :rename-to :args "s_idx.si2")))
                        "42601" "rename rejects schema-qualified new name")
            (assert-eq (exec-result-tag (ex-ast (asql.sql:make-stmt-alter-index
                                                 :name "s_idx.si1" :action :rename-to :args "si2")))
                       "ALTER INDEX" "schema-qualified rename tag")
            (assert-eq (gethash "s_idx.si1" (asql-db-indexes db)) nil "old schema index key removed")
            (assert-true (gethash "s_idx.si2" (asql-db-indexes db)) "new schema index key preserves prefix")
            (assert-eq (pg-lookup-comment db :index "s_idx.si1") nil "old schema index comment moved")
            (assert-eq (pg-lookup-comment db :index "s_idx.si2") "schema idx note" "new schema index comment present")

            ;; Unimplemented actions validate args first, then refuse loudly with 0A000 (sql-unsupported-error)
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                              :name "idx2" :action :attach-partition :args "idx_part")))
                          "attach partition refuses loudly")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                            :name "idx2" :action :attach-partition :args "no_part")))
                        "42P01" "attach missing partition")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                              :name "idx2" :action :set :args '((:fillfactor . 80)))))
                          "set storage param refuses loudly")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                              :name "idx2" :action :reset :args '("fillfactor"))))
                          "reset storage param refuses loudly")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                              :name "idx2" :action :set-schema :args "s_idx")))
                          "set schema refuses loudly")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                            :name "idx2" :action :set-schema :args "no_sc")))
                        "3F000" "set missing schema")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                              :name "idx2" :action :set-tablespace :args "pg_default")))
                          "set tablespace refuses loudly")

            ;; Validation & unsupported action
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                            :name "" :action :rename-to :args "x")))
                        "42601" "empty index name")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                            :name "idx2" :action nil :args nil)))
                        "42601" "missing action")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                            :name "idx2" :action :set :args nil)))
                        "42601" "set without args")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-alter-index
                                              :name "idx2" :action :bogus-op :args '("x"))))
                          "unsupported action")
            """
        )
        self.assertIn("OK", out)

    def test_declare_cursor_lifecycle_and_errors(self) -> None:
        out = _run_test(
            """
            ;; Non-HOLD cursor requires active transaction (25P01)
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-declare-cursor
                                            :name "no_tx_cur" :options nil :query '(:select 1))))
                        "25P01" "non-HOLD cursor outside tx rejected")

            ;; WITH HOLD cursor works outside tx and survives COMMIT
            (let* ((opts (list :scroll t :hold (copy-seq "yes")))
                   (qry (list :select (copy-seq "t1")))
                   (st (asql.sql:make-stmt-declare-cursor :name "MyCur" :options opts :query qry)))
              (assert-true (stmt-schema-mutating-p st) "cursor schema mutating")
              (assert-true (tx-replayable-p st) "cursor tx replayable")
              (assert-eq (exec-result-tag (ex-ast st)) "DECLARE CURSOR" "declare cursor tag")
              (setf (char (fourth opts) 0) #\\Z
                    (char (second qry) 0) #\\Z))

            (let ((def (pg-lookup-cursor db "mycur")))
              (assert-true def "cursor found case-insensitive")
              (assert-eq (pg-cursor-def-name def) "mycur" "cursor name lowercased")
              (assert-eq (pg-cursor-def-options def) '(:scroll t :hold "yes") "options intact")
              (assert-eq (pg-cursor-def-query def) '(:select "t1") "query intact")
              (setf (char (fourth (pg-cursor-def-options def)) 0) #\\X)
              (setf (char (second (pg-cursor-def-query def)) 0) #\\X))
            (assert-eq (pg-cursor-def-options (pg-lookup-cursor db "MYCUR"))
                       '(:scroll t :hold "yes") "options copy isolated")
            (assert-eq (pg-cursor-def-query (pg-lookup-cursor db "MYCUR"))
                       '(:select "t1") "query copy isolated")

            ;; Duplicate cursor -> 42P03
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-declare-cursor
                                            :name "mycur" :options '(:hold t) :query '(:select 1))))
                        "42P03" "duplicate cursor")
            ;; Validation errors
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-declare-cursor
                                            :name "" :options '(:hold t) :query '(:select 1))))
                        "42601" "empty cursor name")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-declare-cursor
                                            :name "c_empty" :options '(:hold t) :query nil)))
                        "42601" "missing cursor query")

            ;; Non-HOLD cursor is pruned on COMMIT so redeclaring succeeds
            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-declare-cursor :name "tx_only_c" :options nil :query '(:select 1)))
            (assert-true (pg-lookup-cursor db "tx_only_c") "tx cursor exists in tx")
            (ex "COMMIT")
            (assert-eq (pg-lookup-cursor db "tx_only_c") nil "non-HOLD cursor pruned on COMMIT")
            (assert-true (pg-lookup-cursor db "mycur") "WITH HOLD cursor survives COMMIT")
            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-declare-cursor :name "tx_only_c" :options nil :query '(:select 2)))
            (ex "COMMIT")
            """
        )
        self.assertIn("OK", out)

    def test_merge_validation_and_0a000(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE m_tgt (k INT, v TEXT)")
            (ex "CREATE TABLE m_src (k INT, v TEXT)")
            (ex "CREATE VIEW m_v AS SELECT k FROM m_tgt")

            (let ((st (asql.sql:make-stmt-merge :target "m_tgt" :alias "t"
                                                :source "m_src" :on-expr '(:eq "t.k" "m_src.k")
                                                :clauses nil)))
              (assert-true (stmt-schema-mutating-p st) "merge schema mutating")
              (assert-true (tx-replayable-p st) "merge tx replayable")
              (assert-err (lambda () (ex-ast st)) "0A000" "valid merge reports 0A000"))

            ;; Subquery source & (:only "tbl") target shape (S270)
            (ex "CREATE TEMP TABLE m_tmp (k INT)")
            (assert-true (stmt-touches-temp-p db (asql.sql:make-stmt-merge :target '(:only "m_tmp") :source "m_src"))
                         "merge (:only temp) touches temp")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-merge
                                            :target '(:only "m_tgt") :alias nil
                                            :source '(:subquery) :on-expr t :clauses nil)))
                        "0A000" "merge with (:only target) and subquery source reports 0A000")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-merge
                                            :target '(:only "no_tbl") :source "m_src")))
                        "42P01" "merge with (:only missing target) reports 42P01")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-merge
                                            :target '(:only "") :source "m_src")))
                        "42601" "merge with (:only empty) reports 42601")

            ;; Validation errors
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-merge :target "" :source "m_src")))
                        "42601" "empty merge target")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-merge :target "no_tbl" :source "m_src")))
                        "42P01" "missing merge target")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-merge :target "m_v" :source "m_src")))
                        "42809" "merge target view")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-merge :target "m_tgt" :source nil)))
                        "42601" "missing merge source")
            (assert-err (lambda () (ex-ast (asql.sql:make-stmt-merge :target "m_tgt" :source "no_src")))
                        "42P01" "missing merge string source")
            """
        )
        self.assertIn("OK", out)

    def test_comment_on_constraint_validation_and_cleanup(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE ct (id INT PRIMARY KEY, x INT)")
            (ex "ALTER TABLE ct ADD CONSTRAINT chk_pos CHECK (x > 0)")
            (ex "CREATE VIEW cv AS SELECT id FROM ct")
            (ex "CREATE DOMAIN pos_dom AS INT NOT NULL CHECK (VALUE > 0)")
            (ex "CREATE SCHEMA s_con")
            (ex "CREATE TABLE s_con.sct (id INT)")
            (ex "ALTER TABLE s_con.sct ADD CONSTRAINT s_chk CHECK (id > 0)")

            ;; Missing table / view / constraint
            (assert-err (lambda () (ex-ast '(:comment-on :constraint "c1 ON missing_tbl" "x")))
                        "42P01" "constraint comment missing table")
            (assert-err (lambda () (ex-ast '(:comment-on :constraint "c1 ON cv" "x")))
                        "42809" "constraint comment on view")
            (assert-err (lambda () (ex-ast '(:comment-on :constraint "no_chk ON ct" "x")))
                        "42704" "constraint comment missing table constraint")

            ;; Missing domain (42704 matching PG 17.12) / domain constraint
            (assert-err (lambda () (ex-ast '(:comment-on :constraint "c1 ON DOMAIN missing_dom" "x")))
                        "42704" "constraint comment missing domain")
            (assert-err (lambda () (ex-ast '(:comment-on :constraint "no_chk ON DOMAIN pos_dom" "x")))
                        "42704" "constraint comment missing domain constraint")

            ;; Domain with only named checks rejects default <dom>_check
            (let ((nd (make-asql-domain :name "named_dom" :base-type "int4"
                                        :checks '((:named "only_named" t)))))
              (assert-eq (%pg-w56-domain-constraint-exists-p nd "named_dom_check") nil
                         "domain with only named checks rejects default _check")
              (assert-true (%pg-w56-domain-constraint-exists-p nd "only_named")
                           "domain recognizes explicit named check"))

            ;; Malformed
            (assert-err (lambda () (ex-ast '(:comment-on :constraint "bad_target" "x")))
                        "42601" "constraint comment missing ON")
            (assert-err (lambda () (ex-ast '(:comment-on :constraint "c1 ON DOMAIN " "x")))
                        "42601" "constraint comment empty domain")

            ;; Happy: named constraint, default _pkey, domain _not_null & _check
            (assert-eq (exec-result-tag (ex-ast '(:comment-on :constraint "CHK_POS ON public.ct" "positive x")))
                       "COMMENT" "comment named table constraint")
            (assert-eq (pg-lookup-comment db :constraint "chk_pos ON ct") "positive x" "table constraint lookup")
            (ex-ast '(:comment-on :constraint "ct_pkey ON ct" "pk note"))
            (assert-eq (pg-lookup-comment db :constraint "ct_pkey ON ct") "pk note" "default pkey lookup")
            (ex-ast '(:comment-on :constraint "pos_dom_not_null ON DOMAIN pos_dom" "dom nn"))
            (assert-eq (pg-lookup-comment db :constraint "pos_dom_not_null ON DOMAIN pos_dom") "dom nn" "dom nn lookup")
            (ex-ast '(:comment-on :constraint "pos_dom_check ON DOMAIN pos_dom" "dom chk"))
            (assert-eq (pg-lookup-comment db :constraint "pos_dom_check ON DOMAIN pos_dom") "dom chk" "dom chk lookup")

            ;; Delete via IS NULL (nil)
            (ex-ast '(:comment-on :constraint "chk_pos ON ct" nil))
            (assert-eq (pg-lookup-comment db :constraint "chk_pos ON ct") nil "constraint comment deleted")

            ;; RENAME TABLE moves :constraint comment
            (ex "ALTER TABLE ct RENAME TO ct2")
            (assert-eq (pg-lookup-comment db :constraint "ct_pkey ON ct") nil "old constraint comment cleared on rename")
            (assert-eq (pg-lookup-comment db :constraint "ct_pkey ON ct2") "pk note" "constraint comment moved on rename")

            ;; Cleanup on DROP TABLE and DROP SCHEMA CASCADE
            (ex "DROP TABLE ct2 CASCADE")
            (assert-eq (pg-lookup-comment db :constraint "ct_pkey ON ct2") nil "constraint comment cleaned on DROP TABLE")
            (ex-ast '(:comment-on :constraint "s_chk ON s_con.sct" "schema con note"))
            (ex "DROP SCHEMA s_con CASCADE")
            (assert-eq (pg-lookup-comment db :constraint "s_chk ON s_con.sct") nil "constraint comment cleaned on DROP SCHEMA")
            """
        )
        self.assertIn("OK", out)

    def test_tx_savepoint_rollback_and_isolation(self) -> None:
        out = _run_test(
            """
            (ex-ast (asql.sql:make-stmt-create-enum :name "base_e" :labels '("a")))
            (ex-ast (asql.sql:make-stmt-create-operator :name "~=" :options '((:function . "base_fn"))))
            (ex-ast (asql.sql:make-stmt-declare-cursor :name "base_c" :options '(:hold t) :query '(:select 1)))

            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-create-enum :name "tx_e" :labels '("b")))
            (ex-ast (asql.sql:make-stmt-create-operator :name "~~=" :options '((:function . "tx_fn"))))
            (ex-ast (asql.sql:make-stmt-declare-cursor :name "tx_c" :options '(:hold t) :query '(:select 2)))
            (ex "SAVEPOINT sp1")
            (ex-ast (asql.sql:make-stmt-create-enum :name "sp_e" :labels '("c")))
            (ex-ast (asql.sql:make-stmt-create-operator :name "~~~=" :options '((:function . "sp_fn"))))
            (ex-ast (asql.sql:make-stmt-declare-cursor :name "sp_c" :options '(:hold t) :query '(:select 3)))
            (ex "ROLLBACK TO SAVEPOINT sp1")
            (assert-eq (pg-lookup-enum db "sp_e") nil "sp_e rolled back")
            (assert-eq (pg-lookup-operator db "~~~=") nil "sp op rolled back")
            (assert-eq (pg-lookup-cursor db "sp_c") nil "sp cursor rolled back")
            (assert-true (pg-lookup-enum db "tx_e") "tx_e survives sp1 rollback")
            (assert-true (pg-lookup-operator db "~~=") "tx op survives sp1 rollback")
            (assert-true (pg-lookup-cursor db "tx_c") "tx cursor survives sp1 rollback")
            (ex "ROLLBACK")

            (assert-eq (pg-lookup-enum db "tx_e") nil "tx_e rolled back")
            (assert-eq (pg-lookup-operator db "~~=") nil "tx op rolled back")
            (assert-eq (pg-lookup-cursor db "tx_c") nil "tx cursor rolled back")
            (assert-true (pg-lookup-enum db "base_e") "base_e survives")
            (assert-true (pg-lookup-operator db "~=") "base op survives")
            (assert-true (pg-lookup-cursor db "base_c") "base cursor survives")

            (ex "BEGIN")
            (ex-ast (asql.sql:make-stmt-create-enum :name "cm_e" :labels '("z")))
            (ex-ast (asql.sql:make-stmt-create-operator :name "<->" :options '((:function . "dist"))))
            (ex-ast (asql.sql:make-stmt-declare-cursor :name "cm_c" :options '(:hold t) :query '(:select 9)))
            (ex "COMMIT")
            (assert-true (pg-lookup-enum db "cm_e") "committed enum persists")
            (assert-true (pg-lookup-operator db "<->") "committed op persists")
            (assert-true (pg-lookup-cursor db "cm_c") "committed WITH HOLD cursor persists")

            ;; Multi-DB isolation
            (let ((db2 (open-db ":memory:")))
              (assert-eq (pg-lookup-enum db2 "base_e") nil "db2 enums isolated")
              (assert-eq (pg-lookup-operator db2 "~=") nil "db2 ops isolated")
              (assert-eq (pg-lookup-cursor db2 "base_c") nil "db2 cursors isolated"))
            """
        )
        self.assertIn("OK", out)

    def test_sqlite_dialect_rejects_all_forms(self) -> None:
        out = _run_test(
            """
            (ex "CREATE TABLE t1 (id INT)")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-create-enum :name "e1" :labels '("a"))))
                          "sqlite rejects create-enum")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-create-operator :name "==" :options '((:function . "f")))))
                          "sqlite rejects create-operator")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-alter-index :name "i1" :action :rename-to :args "i2")))
                          "sqlite rejects alter-index")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-declare-cursor :name "c1" :query '(:select 1))))
                          "sqlite rejects declare-cursor")
            (assert-unsup (lambda () (ex-ast (asql.sql:make-stmt-merge :target "t1" :source '(:subquery))))
                          "sqlite rejects merge")
            """,
            dialect="sqlite",
        )
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
