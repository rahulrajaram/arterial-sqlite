#!/usr/bin/env python3
"""Wave 58 S278 PostgreSQL-derived regression tests for src/exec/pg-identity.lisp.

Exercises `*db-pg-identities*`, `pg-identity-def` accessors, and all exported
lifecycle/runtime hooks against PostgreSQL 17.12-derived expectations.
"""

from __future__ import annotations

import os
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _find_arterial_bin() -> str:
    env_bin = os.environ.get("ARTERIAL_BIN")
    if env_bin:
        return env_bin
    found = shutil.which("arterial")
    if found:
        return found
    raise RuntimeError(
        "arterial binary not found: set ARTERIAL_BIN or add 'arterial' to PATH"
    )


def _run_test(body: str, dialect: str = "pg") -> str:
    arterial_bin = _find_arterial_bin()
    env = dict(os.environ)
    bin_dir = os.path.dirname(arterial_bin)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = arterial_bin
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    driver = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let* ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'       (db (open-db ":memory:"))\n'
        f'       (db2 (open-db ":memory:")))\n'
        f'(labels ((assert-true (cond msg)\n'
        f'           (unless cond (error "ASSERT-TRUE failed: ~A" msg)))\n'
        f'         (assert-eq (a b msg)\n'
        f'           (unless (equal a b)\n'
        f'             (error "ASSERT-EQ failed (~A): got ~S, expected ~S" msg a b)))\n'
        f'         (assert-err (fn code msg &optional substr)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-ERR failed (~A): no error raised" msg))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (unless (string= (asql-error-code e) code)\n'
        f'                 (error "ASSERT-ERR failed (~A): got ~A (~A), expected ~A"\n'
        f'                        msg (asql-error-code e) (asql-error-message e) code))\n'
        f'               (when (and substr (not (search substr (asql-error-message e))))\n'
        f'                 (error "ASSERT-ERR msg mismatch (~A): ~S missing ~S"\n'
        f'                        msg (asql-error-message e) substr)))))\n'
        f'         (assert-unsup (fn msg)\n'
        f'           (handler-case\n'
        f'               (progn (funcall fn) (error "ASSERT-UNSUP failed (~A): no error raised" msg))\n'
        f'             (sql-unsupported-error () t))))\n'
        f'  (declare (ignorable db2 #\'assert-true #\'assert-eq #\'assert-err #\'assert-unsup))\n'
        f'{body}\n'
        f'  (format t "OK~%")))\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        proc = subprocess.run(
            [arterial_bin, tf_path],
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


class TestPgW58S278PgIdentity(unittest.TestCase):
    def test_exports_present(self) -> None:
        out = _run_test(
            """
            (dolist (name '("PG-IDENTITY-REGISTER-COLUMN"
                            "PG-IDENTITY-DROP-TABLE"
                            "PG-IDENTITY-RENAME-TABLE"
                            "PG-IDENTITY-DROP-COLUMN"
                            "PG-IDENTITY-LOOKUP"
                            "PG-IDENTITY-NEXT-VALUE"
                            "PG-IDENTITY-CHECK-INSERT"
                            "PG-IDENTITY-APPLY-DEFAULTS"
                            "PG-IDENTITY-ON-TX-BEGIN"
                            "PG-IDENTITY-ON-TX-COMMIT"
                            "PG-IDENTITY-ON-TX-ROLLBACK"
                            "PG-IDENTITY-ON-SAVEPOINT"
                            "PG-IDENTITY-ON-SAVEPOINT-ROLLBACK"
                            "PG-IDENTITY-ON-RELEASE-SAVEPOINT"
                            "PG-IDENTITY-DEF-P"
                            "PG-IDENTITY-DEF-MODE"
                            "PG-IDENTITY-DEF-SEQ-NAME"
                            "PG-IDENTITY-DEF-START"
                            "PG-IDENTITY-DEF-INCREMENT"
                            "PG-IDENTITY-DEF-MINVALUE"
                            "PG-IDENTITY-DEF-MAXVALUE"
                            "PG-IDENTITY-DEF-CACHE"
                            "PG-IDENTITY-DEF-CYCLE-P"
                            "PG-IDENTITY-DEF-NEXT-VALUE"))
              (multiple-value-bind (sym status) (find-symbol name :asql.exec)
                (assert-true sym (format nil "symbol ~A exists" name))
                (assert-eq status :external (format nil "symbol ~A exported" name))
                (assert-true (fboundp sym) (format nil "symbol ~A fboundp" name))))
            (multiple-value-bind (sym status) (find-symbol "*DB-PG-IDENTITIES*" :asql.exec)
              (assert-true sym "*DB-PG-IDENTITIES* exists")
              (assert-eq status :external "*DB-PG-IDENTITIES* exported")
              (assert-true (boundp sym) "*DB-PG-IDENTITIES* bound"))
            """
        )
        self.assertIn("OK", out)

    def test_register_lookup_and_cow_isolation(self) -> None:
        out = _run_test(
            """
            (let ((d1 (pg-identity-register-column db "public.ID_ALW1" "I" :always))
                  (d2 (pg-identity-register-column db "temp.id_tmp" "id" :by-default
                                                   '((:start . 10) (:increment . 5) (:cache . 2)))))
              (assert-eq (pg-identity-def-mode d1) :always "mode always")
              (assert-eq (pg-identity-def-seq-name d1) "id_alw1_i_seq" "seq name public")
              (assert-eq (pg-identity-def-start d1) 1 "default start")
              (assert-eq (pg-identity-def-increment d1) 1 "default inc")
              (assert-eq (pg-identity-def-minvalue d1) 1 "default min")
              (assert-eq (pg-identity-def-maxvalue d1) +pg-seq-int8-max+ "default max")
              (assert-eq (pg-identity-def-cache d1) 1 "default cache")
              (assert-eq (pg-identity-def-cycle-p d1) nil "default cycle")
              (assert-eq (pg-identity-def-next-value d1) 1 "initial next-value")

              (assert-eq (pg-identity-def-mode d2) :by-default "mode by-default")
              (assert-eq (pg-identity-def-seq-name d2) "id_tmp_id_seq" "seq name temp")
              (assert-eq (pg-identity-def-start d2) 10 "alist start")
              (assert-eq (pg-identity-def-increment d2) 5 "alist inc")
              (assert-eq (pg-identity-def-cache d2) 2 "alist cache")

              ;; Mutating returned copy must not affect catalog state.
              (setf (pg-identity-def-mode d1) :by-default
                    (pg-identity-def-next-value d1) 999)
              (let ((fresh (pg-identity-lookup db "id_alw1" "i")))
                (assert-eq (pg-identity-def-mode fresh) :always "cow mode intact")
                (assert-eq (pg-identity-def-next-value fresh) 1 "cow next-value intact"))
              (assert-true (equalp (pg-identity-lookup db "pg_temp.id_tmp" "ID")
                                   (pg-identity-lookup db "temp.ID_TMP" "id"))
                           "temp/pg_temp canonical match")
              (assert-eq (pg-identity-lookup db "id_alw1" "missing") nil "missing col nil")
              (assert-eq (pg-identity-lookup db "missing_tbl" "i") nil "missing tbl nil")
              ;; Advancing counter updates lookup's next-value snapshot.
              (assert-eq (pg-identity-next-value db "id_alw1" "i") 1 "next 1")
              (assert-eq (pg-identity-def-next-value (pg-identity-lookup db "id_alw1" "i")) 2 "next-value 2")
              (assert-eq (pg-identity-next-value db "temp.id_tmp" "id") 10 "tmp 10")
              (assert-eq (pg-identity-next-value db "pg_temp.id_tmp" "id") 15 "tmp 15"))
            """
        )
        self.assertIn("OK", out)

    def test_check_insert_and_apply_defaults_pg17_rules(self) -> None:
        out = _run_test(
            r"""
            (pg-identity-register-column db "ta" "i" :always)
            (pg-identity-register-column db "td" "i" :by-default)

            ;; Duplicate registration rejected with 42701 before mutation.
            (assert-err (lambda () (pg-identity-register-column db "ta" "I" :by-default))
                        "42701" "duplicate identity column")
            (assert-eq (pg-identity-def-mode (pg-identity-lookup db "ta" "i")) :always
                       "duplicate registration did not mutate existing def")

            ;; check-insert rules (PostgreSQL 17.12-derived)
            (assert-eq (pg-identity-check-insert db "ta" '("v") nil) t "always omit col")
            (assert-err (lambda () (pg-identity-check-insert db "ta" '("i" "v") nil))
                        "428C9" "always explicit no override"
                        "cannot insert a non-DEFAULT value into column \"i\"")
            ;; Value-aware check-insert allows :default for GENERATED ALWAYS without OVERRIDING.
            (assert-eq (pg-identity-check-insert db "ta" '("i") nil '(:default)) t
                       "always single DEFAULT value-aware check")
            (assert-eq (pg-identity-check-insert db "ta" '("i" "v") nil '(:default "ok")) t
                       "always DEFAULT + explicit value-aware check")
            (assert-err (lambda () (pg-identity-check-insert db "ta" '("i" "v") nil '(10 "no")))
                        "428C9" "always non-DEFAULT value-aware check"
                        "cannot insert a non-DEFAULT value into column \"i\"")
            (assert-err (lambda () (pg-identity-check-insert db "ta" '("i" "v") nil '(nil "no")))
                        "428C9" "always NULL value-aware check")
            (assert-err (lambda () (pg-identity-check-insert db "ta" '("i" "v") nil '(:default)))
                        "22023" "check-insert length mismatch")
            (assert-eq (pg-identity-check-insert db "ta" '("I" "v") :system) t "always override system")
            (assert-eq (pg-identity-check-insert db "ta" '("i" "v") :user) t "always override user")
            (assert-eq (pg-identity-check-insert db "td" '("i" "v") nil) t "by-default explicit")
            (assert-eq (pg-identity-check-insert db "td" '("i" "v") :system) t "by-default override system")
            (assert-eq (pg-identity-check-insert db "td" '("i" "v") :user) t "by-default override user")
            (assert-eq (pg-identity-check-insert db "non_id" '("i") :system) t "non-id override system")
            (assert-eq (pg-identity-check-insert db "non_id" '("i") :user) t "non-id override user")
            (assert-err (lambda () (pg-identity-check-insert db "ta" '("i") :bogus))
                        "22023" "bad overriding mode")

            ;; Combined check-and-apply for INSERT INTO ta(i) VALUES (DEFAULT)
            (assert-eq (pg-identity-check-insert db "ta" '("i") nil '(:default)) t
                       "combined check INSERT INTO ta(i) VALUES (DEFAULT)")
            (assert-eq (pg-identity-apply-defaults db "ta" '("i") '(:default) nil) '(1)
                       "combined apply INSERT INTO ta(i) VALUES (DEFAULT)")

            ;; apply-defaults on ALWAYS
            (assert-eq (pg-identity-apply-defaults db "ta" '("i" "v") '(:default "a") nil)
                       '(2 "a") "always DEFAULT -> 2")
            (assert-err (lambda () (pg-identity-apply-defaults db "ta" '("i" "v") '(10 "c") nil))
                        "428C9" "always explicit value error")
            (assert-err (lambda () (pg-identity-apply-defaults db "ta" '("i" "v") '(nil "n") nil))
                        "428C9" "always explicit NULL error")
            (assert-eq (pg-identity-apply-defaults db "ta" '("i" "v") '(10 "c") :system)
                       '(10 "c") "always OVERRIDING SYSTEM keeps 10")
            ;; Counter was NOT burned by errors or :system insert -> next is 3.
            (assert-eq (pg-identity-apply-defaults db "ta" '("i" "v") '(20 "d") :user)
                       '(3 "d") "always OVERRIDING USER ignores 20 -> 3")
            (assert-eq (pg-identity-apply-defaults db "ta" '("i" "v") '(:default "e") :system)
                       '(4 "e") "always OVERRIDING SYSTEM + DEFAULT -> 4")
            (assert-eq (pg-identity-apply-defaults db "ta" '("i" "v") '(:default "f") :user)
                       '(5 "f") "always OVERRIDING USER + DEFAULT -> 5")

            ;; apply-defaults on BY DEFAULT
            (assert-eq (pg-identity-apply-defaults db "td" '("i" "v") '(:default "a") nil)
                       '(1 "a") "by-default DEFAULT -> 1")
            (assert-eq (pg-identity-apply-defaults db "td" '("i" "v") '(10 "b") nil)
                       '(10 "b") "by-default explicit keeps 10")
            (assert-eq (pg-identity-apply-defaults db "td" '("i" "v") '(20 "c") :system)
                       '(20 "c") "by-default :system keeps 20")
            (assert-eq (pg-identity-apply-defaults db "td" '("i" "v") '(30 "d") :user)
                       '(2 "d") "by-default :user ignores 30 -> 2")
            (assert-eq (pg-identity-apply-defaults db "td" '("i" "v") '(nil "n") :user)
                       '(3 "n") "by-default :user ignores NULL -> 3")

            ;; Vector preservation & non-mutation
            (let* ((orig (vector :default "vec"))
                   (res (pg-identity-apply-defaults db "td" #("i" "v") orig nil)))
              (assert-true (vectorp res) "vector output preserved")
              (assert-eq (svref res 0) 4 "vector filled -> 4")
              (assert-eq (svref orig 0) :default "input vector untouched"))

            ;; Multi-identity pass-1 validation does not burn col1 when col2 fails 428C9.
            (pg-identity-register-column db "multi" "a" :always)
            (pg-identity-register-column db "multi" "b" :always)
            (assert-err (lambda () (pg-identity-apply-defaults db "multi" '("a" "b") '(:default 99) nil))
                        "428C9" "multi-col pass-1 fails")
            (assert-eq (pg-identity-def-next-value (pg-identity-lookup db "multi" "a")) 1
                       "col a counter not burned on col b 428C9")

            ;; Length mismatch
            (assert-err (lambda () (pg-identity-apply-defaults db "ta" '("i" "v") '(1) nil))
                        "22023" "length mismatch")
            """
        )
        self.assertIn("OK", out)

    def test_sequence_options_cycle_and_exhaustion(self) -> None:
        out = _run_test(
            r"""
            ;; Ascending NO CYCLE exhaustion
            (pg-identity-register-column db "ts_asc" "i" :always
                                         '(:start 1 :maxvalue 3 :increment 1 :cycle nil))
            (assert-eq (pg-identity-next-value db "ts_asc" "i") 1 "asc 1")
            (assert-eq (pg-identity-next-value db "ts_asc" "i") 2 "asc 2")
            (assert-eq (pg-identity-next-value db "ts_asc" "i") 3 "asc 3")
            (assert-eq (pg-identity-def-next-value (pg-identity-lookup db "ts_asc" "i")) nil
                       "exhausted next-value nil")
            (assert-err (lambda () (pg-identity-next-value db "ts_asc" "i"))
                        "2200H" "asc exhausted"
                        "nextval: reached maximum value of sequence \"ts_asc_i_seq\" (3)")

            ;; Ascending CYCLE wrap
            (pg-identity-register-column db "ts_cyc" "i" :by-default
                                         '(:start 2 :minvalue 1 :maxvalue 3 :increment 1 :cycle t))
            (assert-eq (list (pg-identity-next-value db "ts_cyc" "i")
                             (pg-identity-next-value db "ts_cyc" "i")
                             (pg-identity-next-value db "ts_cyc" "i")
                             (pg-identity-next-value db "ts_cyc" "i"))
                       '(2 3 1 2) "asc cycle wraps")

            ;; Descending NO CYCLE exhaustion
            (pg-identity-register-column db "ts_desc" "i" :always
                                         '(:start 10 :minvalue 4 :maxvalue 10 :increment -3 :cycle nil))
            (assert-eq (list (pg-identity-next-value db "ts_desc" "i")
                             (pg-identity-next-value db "ts_desc" "i")
                             (pg-identity-next-value db "ts_desc" "i"))
                       '(10 7 4) "desc 10,7,4")
            (assert-err (lambda () (pg-identity-next-value db "ts_desc" "i"))
                        "2200H" "desc exhausted"
                        "nextval: reached minimum value of sequence \"ts_desc_i_seq\" (4)")

            ;; Descending CYCLE wrap
            (pg-identity-register-column db "ts_dcyc" "i" :always
                                         '(:minvalue -2 :maxvalue 0 :increment -1 :cycle t))
            (assert-eq (list (pg-identity-next-value db "ts_dcyc" "i")
                             (pg-identity-next-value db "ts_dcyc" "i")
                             (pg-identity-next-value db "ts_dcyc" "i")
                             (pg-identity-next-value db "ts_dcyc" "i"))
                       '(0 -1 -2 0) "desc cycle wraps")

            ;; Descending defaults with only (:increment -2)
            (let ((dd (pg-identity-register-column db "ts_dflt_desc" "i" :always '(:increment -2))))
              (assert-eq (pg-identity-def-start dd) -1 "desc default start -1")
              (assert-eq (pg-identity-def-maxvalue dd) -1 "desc default max -1")
              (assert-eq (pg-identity-def-minvalue dd) +pg-seq-int8-min+ "desc default min INT64_MIN")
              (assert-eq (list (pg-identity-next-value db "ts_dflt_desc" "i")
                               (pg-identity-next-value db "ts_dflt_desc" "i")
                               (pg-identity-next-value db "ts_dflt_desc" "i"))
                         '(-1 -3 -5) "desc default outputs -1,-3,-5"))

            ;; AS smallint bounds + plist/alist validation
            (let ((ds (pg-identity-register-column db "ts_sm" "i" :always '(:as "smallint"))))
              (assert-eq (pg-identity-def-maxvalue ds) +pg-seq-int2-max+ "smallint max"))
            (assert-err (lambda () (pg-identity-register-column db "bad" "i" :always '(:increment 0)))
                        "22023" "zero increment")
            (assert-err (lambda () (pg-identity-register-column db "bad" "i" :always
                                                                '((:start . 1) (:start . 2))))
                        "42601" "duplicate alist option")
            (assert-err (lambda () (pg-identity-register-column db "bad" "i" :invalid))
                        "22023" "invalid mode")
            (assert-err (lambda () (pg-identity-next-value db "ts_asc" "nope"))
                        "42703" "unregistered column")
            """
        )
        self.assertIn("OK", out)

    def test_tx_savepoint_ddl_rollback_vs_counter_non_rollback(self) -> None:
        out = _run_test(
            """
            (pg-identity-register-column db "base" "id" :always)
            (assert-eq (pg-identity-next-value db "base" "id") 1 "base pre-tx 1")

            ;; TX abort rolls back new table DDL, NOT pre-existing counter advance.
            (pg-identity-on-tx-begin db)
            (pg-identity-register-column db "tmp_tx" "id" :always)
            (assert-eq (pg-identity-next-value db "tmp_tx" "id") 1 "tmp_tx inside tx 1")
            (assert-eq (pg-identity-next-value db "base" "id") 2 "base inside tx 2")
            (pg-identity-drop-table db "base")
            (assert-eq (pg-identity-lookup db "base" "id") nil "base dropped in tx")
            (pg-identity-on-tx-rollback db)

            (assert-eq (pg-identity-lookup db "tmp_tx" "id") nil "tmp_tx rolled back")
            (assert-true (pg-identity-lookup db "base" "id") "base restored on rollback")
            (assert-eq (pg-identity-next-value db "base" "id") 3 "base counter NOT rolled back -> 3")

            ;; Re-registering rolled-back table starts fresh at 1.
            (pg-identity-register-column db "tmp_tx" "id" :always)
            (assert-eq (pg-identity-next-value db "tmp_tx" "id") 1 "re-created tmp_tx starts at 1")

            ;; Nested savepoints: rollback keeps savepoint on stack, release pops.
            (pg-identity-on-tx-begin db)
            (pg-identity-on-savepoint db "sp1")
            (pg-identity-register-column db "sp_t1" "id" :always)
            (assert-eq (pg-identity-next-value db "base" "id") 4 "base before sp2 -> 4")
            (pg-identity-on-savepoint db "sp2")
            (pg-identity-drop-column db "base" "id")
            (assert-eq (pg-identity-lookup db "base" "id") nil "base.id dropped after sp2")
            (pg-identity-register-column db "sp_t2" "id" :always)
            (pg-identity-on-savepoint-rollback db "sp2")
            (assert-eq (pg-identity-lookup db "sp_t2" "id") nil "sp_t2 undone by sp2 rollback")
            (assert-true (pg-identity-lookup db "sp_t1" "id") "sp_t1 survives sp2 rollback")
            (assert-true (pg-identity-lookup db "base" "id") "base.id restored by sp2 rollback")
            (assert-eq (pg-identity-next-value db "base" "id") 5 "base counter NOT rolled back by sp2 -> 5")

            ;; Repeat rollback to sp2 works.
            (pg-identity-register-column db "sp_t3" "id" :always)
            (pg-identity-on-savepoint-rollback db "sp2")
            (assert-eq (pg-identity-lookup db "sp_t3" "id") nil "sp_t3 undone by 2nd sp2 rollback")

            ;; Release sp1 pops both sp2 and sp1 from DB's savepoint stack.
            (pg-identity-on-release-savepoint db "sp1")
            (assert-eq (pg-identity-tx-state-savepoints (gethash db *db-pg-identity-tx-state*))
                       nil "release sp1 clears both sp2 and sp1")
            (assert-true (pg-identity-lookup db "sp_t1" "id") "sp_t1 kept after release")
            ;; Rolling back TX after releasing sp1 still undoes sp_t1, keeps base counter.
            (pg-identity-on-tx-rollback db)
            (assert-eq (pg-identity-lookup db "sp_t1" "id") nil "sp_t1 undone by tx rollback after release")
            (assert-eq (pg-identity-next-value db "base" "id") 6 "base continues -> 6")

            ;; Duplicate savepoint name shadowing: inner shadows outer until released.
            (pg-identity-on-tx-begin db)
            (pg-identity-on-savepoint db "dup")
            (pg-identity-register-column db "dup_outer" "id" :always)
            (pg-identity-on-savepoint db "dup")
            (pg-identity-register-column db "dup_inner" "id" :always)
            (pg-identity-on-savepoint-rollback db "dup")
            (assert-eq (pg-identity-lookup db "dup_inner" "id") nil "inner dup rolled back")
            (assert-true (pg-identity-lookup db "dup_outer" "id") "outer dup state kept on inner rollback")
            (pg-identity-on-release-savepoint db "dup")
            (assert-eq (length (pg-identity-tx-state-savepoints (gethash db *db-pg-identity-tx-state*)))
                       1 "release dup pops only inner dup")
            (pg-identity-on-savepoint-rollback db "dup")
            (assert-eq (pg-identity-lookup db "dup_outer" "id") nil "outer dup rolled back after inner release")
            (pg-identity-on-tx-commit db)
            """
        )
        self.assertIn("OK", out)

    def test_rename_drop_and_dual_db_isolation(self) -> None:
        out = _run_test(
            """
            (pg-identity-register-column db "orig" "id" :always)
            (pg-identity-register-column db "orig" "code" :by-default '(:start 100))
            (pg-identity-register-column db2 "orig" "id" :always '(:start 500))

            (assert-eq (pg-identity-next-value db "orig" "id") 1 "db1 1")
            (assert-eq (pg-identity-next-value db2 "orig" "id") 500 "db2 500")

            ;; Rename preserves seq-name and counter (PG 17.12).
            (assert-eq (pg-identity-rename-table db "orig" "renamed") t "rename moved")
            (assert-eq (pg-identity-rename-table db "orig" "renamed") nil "rename missing nil")
            (assert-eq (pg-identity-lookup db "orig" "id") nil "old name gone")
            (assert-eq (pg-identity-def-seq-name (pg-identity-lookup db "renamed" "id"))
                       "orig_id_seq" "seq-name preserved across rename")
            (assert-eq (pg-identity-next-value db "renamed" "id") 2 "counter preserved -> 2")

            ;; Rename collision rejected with 42P07 before mutation.
            (pg-identity-register-column db "target_exists" "id" :always '(:start 99))
            (assert-err (lambda () (pg-identity-rename-table db "renamed" "target_exists"))
                        "42P07" "rename onto existing identity table")
            (assert-true (pg-identity-lookup db "renamed" "id") "renamed intact after 42P07")
            (assert-eq (pg-identity-def-start (pg-identity-lookup db "target_exists" "id")) 99
                       "target_exists intact after 42P07")

            ;; Collision-aware sequence naming after rename + recreate in same schema.
            (pg-identity-register-column db "recreate_me" "i" :always)
            (assert-eq (pg-identity-def-seq-name (pg-identity-lookup db "recreate_me" "i"))
                       "recreate_me_i_seq" "initial seq-name")
            (pg-identity-rename-table db "recreate_me" "recreate_me_old")
            (let ((r2 (pg-identity-register-column db "recreate_me" "i" :always))
                  (r3-tmp (pg-identity-register-column db "temp.recreate_me" "i" :always)))
              (assert-eq (pg-identity-def-seq-name r2) "recreate_me_i_seq1"
                         "collision suffix seq1 in same schema")
              (assert-eq (pg-identity-def-seq-name r3-tmp) "recreate_me_i_seq"
                         "distinct schema does not collide"))
            (pg-identity-rename-table db "recreate_me" "recreate_me_old2")
            (let ((r4 (pg-identity-register-column db "recreate_me" "i" :always)))
              (assert-eq (pg-identity-def-seq-name r4) "recreate_me_i_seq2"
                         "collision suffix seq2 in same schema"))
            (pg-identity-drop-table db "recreate_me_old")
            (pg-identity-drop-table db "recreate_me_old2")
            (pg-identity-drop-table db "recreate_me")
            (pg-identity-drop-table db "temp.recreate_me")
            (pg-identity-drop-table db "target_exists")

            ;; db2 completely unaffected.
            (assert-true (pg-identity-lookup db2 "orig" "id") "db2 still has orig")
            (assert-eq (pg-identity-next-value db2 "orig" "id") 501 "db2 501")

            ;; Rename rollback restores orig and preserves counter.
            (pg-identity-on-tx-begin db)
            (pg-identity-rename-table db "renamed" "renamed2")
            (assert-eq (pg-identity-next-value db "renamed2" "id") 3 "renamed2 -> 3")
            (pg-identity-on-tx-rollback db)
            (assert-true (pg-identity-lookup db "renamed" "id") "renamed restored")
            (assert-eq (pg-identity-lookup db "renamed2" "id") nil "renamed2 gone")
            (assert-eq (pg-identity-next-value db "renamed" "id") 4 "counter after rename rollback -> 4")

            ;; Drop column leaves sibling column intact, dropping last cleans table.
            (assert-eq (pg-identity-drop-column db "renamed" "id") t "drop col id")
            (assert-eq (pg-identity-drop-column db "renamed" "id") nil "drop col id again nil")
            (assert-true (pg-identity-lookup db "renamed" "code") "sibling col intact")
            (assert-eq (pg-identity-drop-column db "renamed" "code") t "drop last col")
            (assert-eq (gethash db *db-pg-identities*) nil "empty db entry cleaned")
            (assert-eq (pg-identity-drop-table db2 "orig") t "drop db2 table")
            (assert-eq (pg-identity-drop-table db2 "orig") nil "drop db2 table again nil")
            """
        )
        self.assertIn("OK", out)

    def test_sqlite_dialect_guard(self) -> None:
        out = _run_test(
            """
            (assert-unsup (lambda () (pg-identity-register-column db "t" "i" :always)) "register")
            (assert-unsup (lambda () (pg-identity-drop-table db "t")) "drop-table")
            (assert-unsup (lambda () (pg-identity-rename-table db "t" "t2")) "rename-table")
            (assert-unsup (lambda () (pg-identity-drop-column db "t" "i")) "drop-column")
            (assert-unsup (lambda () (pg-identity-lookup db "t" "i")) "lookup")
            (assert-unsup (lambda () (pg-identity-next-value db "t" "i")) "next-value")
            (assert-unsup (lambda () (pg-identity-check-insert db "t" '("i") nil)) "check-insert")
            (assert-unsup (lambda () (pg-identity-apply-defaults db "t" '("i") '(:default) nil)) "apply-defaults")
            ;; All 6 TX/savepoint hooks are no-ops outside PostgreSQL dialect.
            (assert-eq (pg-identity-on-tx-begin db) nil "on-tx-begin noop")
            (assert-eq (gethash db *db-pg-identity-tx-state*) nil "no tx state immediately after begin")
            (assert-eq (pg-identity-on-savepoint db "sp1") nil "on-savepoint noop")
            (assert-eq (gethash db *db-pg-identity-tx-state*) nil "no tx state immediately after savepoint")
            (assert-eq (pg-identity-on-savepoint-rollback db "sp1") nil "on-savepoint-rollback noop")
            (assert-eq (pg-identity-on-release-savepoint db "sp1") nil "on-release-savepoint noop")
            (assert-eq (pg-identity-on-tx-rollback db) nil "on-tx-rollback noop")
            (assert-eq (pg-identity-on-tx-commit db) nil "on-tx-commit noop")
            """,
            dialect="sqlite",
        )
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
