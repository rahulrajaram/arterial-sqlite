#!/usr/bin/env python3
"""Wave 49 S243 tests: PostgreSQL 17.12 SET CONSTRAINTS execution in engine-ddl-core.lisp.

Constructs S234's `stmt-set-constraints` AST directly (parser wiring is in S239)
and executes it through `exec-statement-1` to verify:
  - Non-PG dialect rejection (sql-unsupported-error)
  - stmt-schema-mutating-p and tx-replayable-p are NIL
  - ALL DEFERRED / ALL IMMEDIATE command tag and mode tracking
  - Named default constraint lookup (PK, col UNIQUE, composite UNIQUE, col FK, composite FK)
  - Explicitly registered constraints (ALTER TABLE ADD CONSTRAINT)
  - Schema-qualified and TEMP constraint lookup isolation
  - 42704 on missing constraint (in-tx and outside-tx)
  - 55000 on non-deferrable FK / CHECK with DEFERRED (no false 55000 on PK/UNIQUE)
  - Atomicity when one constraint in a list fails 42704 or 55000
  - Outside-tx validation without leaking state into the next transaction
  - COMMIT / ROLLBACK clearing and SAVEPOINT / ROLLBACK TO / RELEASE restoration
  - Retroactive 23503 validation on ALL IMMEDIATE and single-FK named IMMEDIATE
    (both permanent and TEMP tables, without checking unrelated deferred FKs)
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg") -> str:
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
        f'         (sc (&key names all-p deferred-p)\n'
        f'           (exec-statement-1 db\n'
        f'             (asql.sql:make-stmt-set-constraints\n'
        f'              :names names :all-p all-p :deferred-p deferred-p)\n'
        f'             nil))\n'
        f'         (mode-of (tbl-key cname)\n'
        f'           (%deferred-constraint-mode db (cons tbl-key cname)))\n'
        f'         (state-present-p ()\n'
        f'           (nth-value 1 (gethash db *db-deferred-constraints*)))\n'
        f'         (capture (label fn)\n'
        f'           (handler-case\n'
        f'               (let ((res (funcall fn)))\n'
        f'                 (format t "KV:~A:OK:~A:~A~%" label\n'
        f'                         (if (exec-result-p res) (exec-result-command-p res) "NONE")\n'
        f'                         (if (exec-result-p res) (exec-result-tag res) res)))\n'
        f'             (sql-unsupported-error (e)\n'
        f'               (format t "KV:~A:UNSUPPORTED:~A~%" label (asql-error-message e)))\n'
        f'             (sql-syntax-error (e)\n'
        f'               (format t "KV:~A:SYNTAX:~A~%" label (asql-error-message e)))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (format t "KV:~A:ERR:~A:~A~%" label (asql-error-code e) (asql-error-message e))))))\n'
        f'{expr}\n'
        f'  ))\n'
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
            f"Arterial failed (rc={proc.returncode}):\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


def _parse_kv(stdout: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for line in stdout.splitlines():
        if line.startswith("KV:"):
            _, k, v = line.split(":", 2)
            out[k] = v
    return out


class TestPgW49S243SetConstraints(unittest.TestCase):
    def test_predicates_and_non_pg_rejection(self):
        out_pg = _run_lisp(
            '''
(let ((s (asql.sql:make-stmt-set-constraints :all-p t :deferred-p t)))
  (format t "KV:mut:~A~%" (stmt-schema-mutating-p s))
  (format t "KV:rep:~A~%" (tx-replayable-p s)))
''',
            dialect="pg",
        )
        kv_pg = _parse_kv(out_pg)
        self.assertEqual(kv_pg["mut"], "NIL")
        self.assertEqual(kv_pg["rep"], "NIL")

        out_sq = _run_lisp(
            '(capture "sq" (lambda () (sc :all-p t :deferred-p t)))',
            dialect="sqlite",
        )
        kv_sq = _parse_kv(out_sq)
        self.assertTrue(kv_sq["sq"].startswith("UNSUPPORTED:"), kv_sq["sq"])

    def test_validation_42704_55000_and_atomicity(self):
        out = _run_lisp(
            '''
(ex "CREATE TABLE parent (id int PRIMARY KEY)")
(ex "CREATE TABLE unique_tbl (i int UNIQUE DEFERRABLE, t text)")
(ex "CREATE TABLE comp_u (a int, b int, UNIQUE (a, b))")
(ex "CREATE TABLE child (id int PRIMARY KEY, p_def int REFERENCES parent DEFERRABLE, p_imm int REFERENCES parent, v int)")
(ex "ALTER TABLE child ADD CONSTRAINT chk_v CHECK (v > 0)")
(ex "ALTER TABLE child ADD CONSTRAINT u_v UNIQUE (v)")
(ex "CREATE TABLE comp_fk (a int, b int, FOREIGN KEY (a, b) REFERENCES comp_u (a, b) DEFERRABLE)")

(capture "empty" (lambda () (sc :names nil :all-p nil :deferred-p t)))
(capture "non_str" (lambda () (sc :names '(123) :all-p nil :deferred-p t)))
(capture "missing_out" (lambda () (sc :names '("no_such_c") :all-p nil :deferred-p t)))
(capture "nondef_out" (lambda () (sc :names '("child_p_imm_fkey") :all-p nil :deferred-p t)))
(capture "check_out" (lambda () (sc :names '("chk_v") :all-p nil :deferred-p t)))

;; Valid outside-tx SET CONSTRAINTS returns tag and does not leak into next tx.
(capture "out_ok" (lambda () (sc :names '("unique_tbl_i_key") :all-p nil :deferred-p t)))
(format t "KV:out_present:~A~%" (state-present-p))

(ex "BEGIN")
(format t "KV:begin_mode:~A~%" (mode-of "unique_tbl" "unique_tbl_i_key"))
(capture "uniq_def" (lambda () (sc :names '("unique_tbl_i_key") :all-p nil :deferred-p t)))
(capture "pk_def" (lambda () (sc :names '("parent_pkey") :all-p nil :deferred-p t)))
(capture "comp_u_def" (lambda () (sc :names '("comp_u_a_b_key") :all-p nil :deferred-p t)))
(capture "named_u_def" (lambda () (sc :names '("u_v") :all-p nil :deferred-p t)))
(capture "comp_fk_def" (lambda () (sc :names '("comp_fk_a_b_fkey") :all-p nil :deferred-p t)))
(capture "fk_def" (lambda () (sc :names '("child_p_def_fkey") :all-p nil :deferred-p t)))
(capture "fk_nondef" (lambda () (sc :names '("child_p_imm_fkey") :all-p nil :deferred-p t)))
(capture "fk_nondef_imm" (lambda () (sc :names '("child_p_imm_fkey") :all-p nil :deferred-p nil)))
(capture "chk_def" (lambda () (sc :names '("chk_v") :all-p nil :deferred-p t)))
(capture "missing_in" (lambda () (sc :names '("child_nope_fkey") :all-p nil :deferred-p t)))

;; Atomicity: failing second item must not change first item.
(capture "atom_42704" (lambda () (sc :names '("child_p_def_fkey" "nope") :all-p nil :deferred-p nil)))
(format t "KV:after_atom_42704:~A~%" (mode-of "child" "child_p_def_fkey"))
(capture "atom_55000" (lambda () (sc :names '("comp_u_a_b_key" "child_p_imm_fkey") :all-p nil :deferred-p t)))
(format t "KV:after_atom_55000:~A~%" (mode-of "comp_u" "comp_u_a_b_key"))
(ex "COMMIT")
(format t "KV:after_commit_present:~A~%" (state-present-p))
'''
        )
        kv = _parse_kv(out)
        self.assertTrue(kv["empty"].startswith("ERR:42601:"), kv["empty"])
        self.assertTrue(kv["non_str"].startswith("ERR:42704:"), kv["non_str"])
        self.assertTrue(kv["missing_out"].startswith("ERR:42704:"), kv["missing_out"])
        self.assertTrue(kv["nondef_out"].startswith("ERR:55000:"), kv["nondef_out"])
        self.assertTrue(kv["check_out"].startswith("ERR:55000:"), kv["check_out"])
        self.assertEqual(kv["out_ok"], "OK:T:SET CONSTRAINTS")
        self.assertEqual(kv["out_present"], "NIL")
        self.assertEqual(kv["begin_mode"], "NIL")
        for key in ("uniq_def", "pk_def", "comp_u_def", "named_u_def", "comp_fk_def", "fk_def", "fk_nondef_imm"):
            self.assertEqual(kv[key], "OK:T:SET CONSTRAINTS", f"{key}: {kv[key]}")
        self.assertTrue(kv["fk_nondef"].startswith("ERR:55000:"), kv["fk_nondef"])
        self.assertTrue(kv["chk_def"].startswith("ERR:55000:"), kv["chk_def"])
        self.assertTrue(kv["missing_in"].startswith("ERR:42704:"), kv["missing_in"])
        self.assertTrue(kv["atom_42704"].startswith("ERR:42704:"), kv["atom_42704"])
        self.assertEqual(kv["after_atom_42704"], "DEFERRED")
        self.assertTrue(kv["atom_55000"].startswith("ERR:55000:"), kv["atom_55000"])
        self.assertEqual(kv["after_atom_55000"], "DEFERRED")
        self.assertEqual(kv["after_commit_present"], "NIL")

    def test_schema_qualified_and_temp_isolation(self):
        out = _run_lisp(
            '''
(ex "CREATE SCHEMA s1")
(ex "CREATE SCHEMA s2")
(ex "CREATE TABLE s1.p (id int PRIMARY KEY)")
(ex "CREATE TABLE s1.c (a int)")
(ex "ALTER TABLE s1.c ADD CONSTRAINT fkey FOREIGN KEY (a) REFERENCES s1.p DEFERRABLE")
(ex "CREATE TABLE s2.c (a int)")
(ex "ALTER TABLE s2.c ADD CONSTRAINT fkey FOREIGN KEY (a) REFERENCES s1.p")
(ex "CREATE TEMP TABLE tp (id int PRIMARY KEY)")
(ex "CREATE TEMP TABLE tc (a int REFERENCES tp DEFERRABLE)")

(ex "BEGIN")
(capture "s1_ok" (lambda () (sc :names '("s1.fkey") :all-p nil :deferred-p t)))
(format t "KV:s1_mode:~A~%" (mode-of "s1.c" "fkey"))
(format t "KV:s2_mode:~A~%" (mode-of "s2.c" "fkey"))
(capture "s2_nondef" (lambda () (sc :names '("s2.fkey") :all-p nil :deferred-p t)))
(capture "pub_miss" (lambda () (sc :names '("public.fkey") :all-p nil :deferred-p t)))
(capture "s3_miss" (lambda () (sc :names '("s3.fkey") :all-p nil :deferred-p t)))
(capture "tmp_ok" (lambda () (sc :names '("pg_temp.tc_a_fkey") :all-p nil :deferred-p t)))
(format t "KV:tmp_mode:~A~%" (mode-of "pg_temp.tc" "tc_a_fkey"))
(capture "tmp_wrong" (lambda () (sc :names '("public.tc_a_fkey") :all-p nil :deferred-p t)))
(ex "ROLLBACK")
(format t "KV:after_rb_present:~A~%" (state-present-p))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["s1_ok"], "OK:T:SET CONSTRAINTS")
        self.assertEqual(kv["s1_mode"], "DEFERRED")
        self.assertEqual(kv["s2_mode"], "NIL")
        self.assertTrue(kv["s2_nondef"].startswith("ERR:55000:"), kv["s2_nondef"])
        self.assertTrue(kv["pub_miss"].startswith("ERR:42704:"), kv["pub_miss"])
        self.assertTrue(kv["s3_miss"].startswith("ERR:42704:"), kv["s3_miss"])
        self.assertEqual(kv["tmp_ok"], "OK:T:SET CONSTRAINTS")
        self.assertEqual(kv["tmp_mode"], "DEFERRED")
        self.assertTrue(kv["tmp_wrong"].startswith("ERR:42704:"), kv["tmp_wrong"])
        self.assertEqual(kv["after_rb_present"], "NIL")

    def test_savepoint_rollback_release_and_all_override(self):
        out = _run_lisp(
            '''
(ex "CREATE TABLE p (id int PRIMARY KEY)")
(ex "CREATE TABLE c (a int REFERENCES p DEFERRABLE)")
(ex "BEGIN")
(ex "SAVEPOINT sp0")
(sc :names '("c_a_fkey") :all-p nil :deferred-p t)
(format t "KV:m1:~A~%" (mode-of "c" "c_a_fkey"))
(ex "SAVEPOINT sp1")
(sc :all-p t :deferred-p nil)
(format t "KV:m2:~A~%" (mode-of "c" "c_a_fkey"))
(ex "ROLLBACK TO SAVEPOINT sp1")
(format t "KV:m3:~A~%" (mode-of "c" "c_a_fkey"))
;; Second ROLLBACK TO same savepoint proves snapshot was deep-copied.
(sc :all-p t :deferred-p nil)
(ex "ROLLBACK TO SAVEPOINT sp1")
(format t "KV:m4:~A~%" (mode-of "c" "c_a_fkey"))
(ex "RELEASE SAVEPOINT sp1")
(format t "KV:m5:~A~%" (mode-of "c" "c_a_fkey"))
(ex "ROLLBACK TO SAVEPOINT sp0")
(format t "KV:m6:~A~%" (mode-of "c" "c_a_fkey"))
(sc :all-p t :deferred-p t)
(format t "KV:m7:~A~%" (mode-of "c" "c_a_fkey"))
(ex "COMMIT")
(format t "KV:after_commit:~A~%" (state-present-p))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["m1"], "DEFERRED")
        self.assertEqual(kv["m2"], "IMMEDIATE")
        self.assertEqual(kv["m3"], "DEFERRED")
        self.assertEqual(kv["m4"], "DEFERRED")
        self.assertEqual(kv["m5"], "DEFERRED")
        self.assertEqual(kv["m6"], "NIL")
        self.assertEqual(kv["m7"], "DEFERRED")
        self.assertEqual(kv["after_commit"], "NIL")

    def test_retroactive_immediate_validation_perm_and_temp(self):
        out = _run_lisp(
            '''
(ex "CREATE TABLE p1 (id int PRIMARY KEY)")
(ex "CREATE TABLE p2 (id int PRIMARY KEY)")
(ex "CREATE TABLE c (id int PRIMARY KEY, a int REFERENCES p1 DEFERRABLE INITIALLY DEFERRED, b int REFERENCES p2 DEFERRABLE INITIALLY DEFERRED)")

;; 1. ALL IMMEDIATE checks pending deferred FK and leaves deferred-fk-pending set on error.
(ex "BEGIN")
(ex "INSERT INTO c VALUES (1, 999, NULL)")
(capture "all_imm_fail" (lambda () (sc :all-p t :deferred-p nil)))
(format t "KV:pending_after_fail:~A~%" (asql-db-deferred-fk-pending db))
(ex "INSERT INTO p1 VALUES (999)")
(capture "all_imm_ok" (lambda () (sc :all-p t :deferred-p nil)))
(ex "COMMIT")

;; 2. Named IMMEDIATE validates ONLY that single FK (b is still broken and must NOT fail c_a_fkey).
(ex "BEGIN")
(ex "INSERT INTO c VALUES (2, 999, 888)")
(capture "named_a_ok" (lambda () (sc :names '("c_a_fkey") :all-p nil :deferred-p nil)))
(capture "named_b_fail" (lambda () (sc :names '("c_b_fkey") :all-p nil :deferred-p nil)))
(ex "ROLLBACK")

;; 3. TEMP table self-referencing / temp-parent named IMMEDIATE.
(ex "CREATE TEMP TABLE tp (id int PRIMARY KEY)")
(ex "CREATE TEMP TABLE tc (id int PRIMARY KEY, a int REFERENCES tp DEFERRABLE INITIALLY DEFERRED, b int REFERENCES tp DEFERRABLE INITIALLY DEFERRED)")
(ex "BEGIN")
(ex "INSERT INTO tc VALUES (1, 50, 60)")
(ex "INSERT INTO tp VALUES (50)")
(capture "tmp_a_ok" (lambda () (sc :names '("tc_a_fkey") :all-p nil :deferred-p nil)))
(capture "tmp_b_fail" (lambda () (sc :names '("tc_b_fkey") :all-p nil :deferred-p nil)))
(ex "ROLLBACK")
'''
        )
        kv = _parse_kv(out)
        self.assertTrue(kv["all_imm_fail"].startswith("ERR:23503:"), kv["all_imm_fail"])
        self.assertEqual(kv["pending_after_fail"], "T")
        self.assertEqual(kv["all_imm_ok"], "OK:T:SET CONSTRAINTS")
        self.assertEqual(kv["named_a_ok"], "OK:T:SET CONSTRAINTS")
        self.assertTrue(kv["named_b_fail"].startswith("ERR:23503:"), kv["named_b_fail"])
        self.assertEqual(kv["tmp_a_ok"], "OK:T:SET CONSTRAINTS")
        self.assertTrue(kv["tmp_b_fail"].startswith("ERR:23503:"), kv["tmp_b_fail"])

    def test_failed_commit_rolls_back_and_clears_deferred_state(self):
        out = _run_lisp(
            '''
(ex "CREATE TABLE p (id int PRIMARY KEY)")
(ex "CREATE TABLE c (id int PRIMARY KEY, a int REFERENCES p DEFERRABLE INITIALLY DEFERRED)")
(ex "BEGIN")
(sc :names '("c_a_fkey") :all-p nil :deferred-p t)
(ex "INSERT INTO c VALUES (1, 42)")
(capture "commit_fail" (lambda () (ex "COMMIT")))
(format t "KV:tx_active:~A~%" (asql-db-tx-active db))
(format t "KV:after_fail_mode:~A~%" (mode-of "c" "c_a_fkey"))
(format t "KV:cleared:~A~%" (state-present-p))
(format t "KV:rows:~A~%" (length (exec-result-rows (ex "SELECT id FROM c"))))
'''
        )
        kv = _parse_kv(out)
        self.assertTrue(kv["commit_fail"].startswith("ERR:23503:"), kv["commit_fail"])
        self.assertEqual(kv["tx_active"], "NIL")
        self.assertEqual(kv["after_fail_mode"], "NIL")
        self.assertEqual(kv["cleared"], "NIL")
        self.assertEqual(kv["rows"], "0")

    def test_proper_list_validation_42601(self):
        out = _run_lisp(
            '''
(capture "nil_names" (lambda () (sc :names nil :all-p nil :deferred-p t)))
(capture "atom" (lambda () (sc :names "foo" :all-p nil :deferred-p t)))
(capture "dotted" (lambda () (sc :names '("a" . "b") :all-p nil :deferred-p t)))
(capture "circular"
         (lambda ()
           (let ((c (list "a")))
             (setf (cdr c) c)
             (sc :names c :all-p nil :deferred-p t))))
'''
        )
        kv = _parse_kv(out)
        for key in ("nil_names", "atom", "dotted", "circular"):
            self.assertTrue(kv[key].startswith("ERR:42601:"), f"{key}: {kv[key]}")

    def test_two_fks_same_column_exact_identity(self):
        out = _run_lisp(
            '''
(ex "CREATE TABLE p1 (id int PRIMARY KEY)")
(ex "CREATE TABLE p2 (id int PRIMARY KEY)")
;; fk0 (p1) is non-deferrable; fk1 (p2) is deferrable.
(ex "CREATE TABLE m (id int PRIMARY KEY, a int REFERENCES p1 REFERENCES p2 DEFERRABLE)")
(let* ((tbl (find-table db "m"))
       (fk1 (second (colinfo-fks (aref (asql-table-columns tbl) 1)))))
  (%register-table-constraint db tbl "m_a_fk1" :foreign-key fk1)
  (ex "BEGIN")
  ;; c_a_fkey is fk0 (non-deferrable) -> must raise 55000 despite deferrable sibling fk1.
  (capture "fk0_def" (lambda () (sc :names '("m_a_fkey") :all-p nil :deferred-p t)))
  ;; m_a_fk1 is bare fk-def pointing to fk1 (deferrable) -> must succeed.
  (capture "fk1_def" (lambda () (sc :names '("m_a_fk1") :all-p nil :deferred-p t)))

  ;; Case A: fk0 (p1=1) valid, fk1 (p2=1 missing) violated.
  (ex "INSERT INTO p1 VALUES (1)")
  (setf (asql-table-rows tbl) (list (vector 1 1)))
  (setf (asql-db-deferred-fk-pending db) t)
  (capture "caseA_fk0_imm" (lambda () (sc :names '("m_a_fkey") :all-p nil :deferred-p nil)))
  (capture "caseA_fk1_imm" (lambda () (sc :names '("m_a_fk1") :all-p nil :deferred-p nil)))

  ;; Case B: fk0 (p1=2 missing) violated, fk1 (p2=2) valid.
  (ex "INSERT INTO p2 VALUES (2)")
  (setf (asql-table-rows tbl) (list (vector 2 2)))
  (setf (asql-db-deferred-fk-pending db) t)
  (capture "caseB_fk1_imm" (lambda () (sc :names '("m_a_fk1") :all-p nil :deferred-p nil)))
  (capture "caseB_fk0_imm" (lambda () (sc :names '("m_a_fkey") :all-p nil :deferred-p nil)))
  (ex "ROLLBACK"))
'''
        )
        kv = _parse_kv(out)
        self.assertTrue(kv["fk0_def"].startswith("ERR:55000:"), kv["fk0_def"])
        self.assertEqual(kv["fk1_def"], "OK:T:SET CONSTRAINTS")
        self.assertEqual(kv["caseA_fk0_imm"], "OK:T:SET CONSTRAINTS")
        self.assertTrue(kv["caseA_fk1_imm"].startswith("ERR:23503:"), kv["caseA_fk1_imm"])
        self.assertEqual(kv["caseB_fk1_imm"], "OK:T:SET CONSTRAINTS")
        self.assertTrue(kv["caseB_fk0_imm"].startswith("ERR:23503:"), kv["caseB_fk0_imm"])

    def test_unqualified_schema_precedence_temp_then_public(self):
        out = _run_lisp(
            '''
(ex "CREATE SCHEMA u1")
(ex "CREATE TABLE p (id int PRIMARY KEY)")
(ex "CREATE TABLE u1.p (id int PRIMARY KEY)")
(ex "CREATE TEMP TABLE tp (id int PRIMARY KEY)")

;; dup_fk exists in pg_temp, public, and u1.
(ex "CREATE TEMP TABLE tc (a int REFERENCES tp DEFERRABLE)")
(%register-table-constraint db (gethash "tc" (db-temp-tables db)) "dup_fk" :foreign-key (cons :col-fk 0))
(ex "CREATE TABLE pc (a int)")
(ex "ALTER TABLE pc ADD CONSTRAINT dup_fk FOREIGN KEY (a) REFERENCES p DEFERRABLE")
(ex "CREATE TABLE u1.uc (a int)")
(ex "ALTER TABLE u1.uc ADD CONSTRAINT dup_fk FOREIGN KEY (a) REFERENCES u1.p DEFERRABLE")

;; dup_fk2 exists only in public and u1.
(ex "ALTER TABLE pc ADD CONSTRAINT dup_fk2 FOREIGN KEY (a) REFERENCES p DEFERRABLE")
(ex "ALTER TABLE u1.uc ADD CONSTRAINT dup_fk2 FOREIGN KEY (a) REFERENCES u1.p DEFERRABLE")

;; u1_only_fk exists only in user schema u1.
(ex "ALTER TABLE u1.uc ADD CONSTRAINT u1_only_fk FOREIGN KEY (a) REFERENCES u1.p DEFERRABLE")

(ex "BEGIN")
(capture "dup_unqual" (lambda () (sc :names '("dup_fk") :all-p nil :deferred-p t)))
(format t "KV:dup_tmp:~A~%" (mode-of "pg_temp.tc" "dup_fk"))
(format t "KV:dup_pub:~A~%" (mode-of "pc" "dup_fk"))
(format t "KV:dup_u1:~A~%" (mode-of "u1.uc" "dup_fk"))

(capture "dup2_unqual" (lambda () (sc :names '("dup_fk2") :all-p nil :deferred-p t)))
(format t "KV:dup2_pub:~A~%" (mode-of "pc" "dup_fk2"))
(format t "KV:dup2_u1:~A~%" (mode-of "u1.uc" "dup_fk2"))

(capture "u1_unqual" (lambda () (sc :names '("u1_only_fk") :all-p nil :deferred-p t)))
(capture "u1_qual" (lambda () (sc :names '("u1.u1_only_fk") :all-p nil :deferred-p t)))
(format t "KV:u1_qual_mode:~A~%" (mode-of "u1.uc" "u1_only_fk"))
(ex "ROLLBACK")
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["dup_unqual"], "OK:T:SET CONSTRAINTS")
        self.assertEqual(kv["dup_tmp"], "DEFERRED")
        self.assertEqual(kv["dup_pub"], "NIL")
        self.assertEqual(kv["dup_u1"], "NIL")
        self.assertEqual(kv["dup2_unqual"], "OK:T:SET CONSTRAINTS")
        self.assertEqual(kv["dup2_pub"], "DEFERRED")
        self.assertEqual(kv["dup2_u1"], "NIL")
        self.assertTrue(kv["u1_unqual"].startswith("ERR:42704:"), kv["u1_unqual"])
        self.assertEqual(kv["u1_qual"], "OK:T:SET CONSTRAINTS")
        self.assertEqual(kv["u1_qual_mode"], "DEFERRED")


if __name__ == "__main__":
    unittest.main()
