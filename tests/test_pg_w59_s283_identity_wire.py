#!/usr/bin/env python3
"""Wave 59 S283 tests for wiring src/exec/pg-identity.lisp into engine-ddl-core.lisp.

Covers:
  - CREATE TABLE / CREATE TEMP TABLE with GENERATED ALWAYS / BY DEFAULT AS IDENTITY
    (including with.sql:1351,1353,1356,1362 shapes) without 0A000
  - Sequence options propagation (START WITH, INCREMENT BY) and rollback on invalid opts
  - DROP TABLE, RENAME TABLE, DROP COLUMN lifecycle updates to pg-identity-lookup
  - TX ROLLBACK / SAVEPOINT / ROLLBACK TO / RELEASE / AND CHAIN DDL rollback
    preserving non-transactional sequence counter advances
  - SQLite dialect still rejects GENERATED AS IDENTITY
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
        f'       (db (open-db ":memory:")))\n'
        f'(labels ((run-sql (sql)\n'
        f'           (exec-statement db (first (asql.sql:parse-sql-all sql)) nil))\n'
        f'         (assert-true (cond msg)\n'
        f'           (unless cond (error "ASSERT-TRUE failed: ~A" msg)))\n'
        f'         (assert-eq (a b msg)\n'
        f'           (unless (equal a b)\n'
        f'             (error "ASSERT-EQ failed (~A): got ~S, expected ~S" msg a b)))\n'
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
        f'  (declare (ignorable #\'run-sql #\'assert-true #\'assert-eq #\'assert-err #\'assert-unsup))\n'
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


class TestPgW59S283IdentityWire(unittest.TestCase):
    def test_create_table_always_and_with_sql_temp_tables(self) -> None:
        out = _run_test(
            """
            (run-sql "CREATE TABLE t (id INT GENERATED ALWAYS AS IDENTITY, v TEXT)")
            (let ((def (pg-identity-lookup db "t" "id"))
                  (tbl (find-table db "t")))
              (assert-true def "t.id registered")
              (assert-eq (pg-identity-def-mode def) :always "t.id mode :always")
              (assert-eq (pg-identity-def-start def) 1 "t.id start 1")
              (assert-eq (pg-identity-def-increment def) 1 "t.id inc 1")
              (assert-eq (pg-identity-def-seq-name def) "t_id_seq" "t.id seq name")
              (assert-true tbl "table t created")
              (let ((ci (aref (asql-table-columns tbl) 0)))
                (assert-eq (colinfo-generated-expr ci) nil "generated-expr cleared")
                (assert-eq (colinfo-generated-text ci) nil "generated-text cleared")))
            ;; with.sql:1351,1353,1356,1362 exact shapes (temp tables)
            (dolist (tn '("id_alw1" "id_alw2" "id_alw3" "id_alw4"))
              (run-sql (format nil "CREATE TEMP TABLE ~A (i int GENERATED ALWAYS AS IDENTITY)" tn))
              (let ((def (pg-identity-lookup db (concatenate 'string "pg_temp." tn) "i")))
                (assert-true def (format nil "temp ~A.i registered" tn))
                (assert-eq (pg-identity-def-mode def) :always (format nil "~A.i always" tn))
                (assert-eq (pg-identity-def-seq-name def)
                           (format nil "~A_i_seq" tn)
                           (format nil "~A.i seq name" tn))))
            """
        )
        self.assertIn("OK", out)

    def test_create_table_by_default_seq_opts_and_failure_cleanup(self) -> None:
        out = _run_test(
            """
            (run-sql "CREATE TABLE t2 (id INT GENERATED BY DEFAULT AS IDENTITY (START WITH 10 INCREMENT BY 2), v TEXT)")
            (let ((def (pg-identity-lookup db "t2" "id")))
              (assert-true def "t2.id registered")
              (assert-eq (pg-identity-def-mode def) :by-default "t2.id mode :by-default")
              (assert-eq (pg-identity-def-start def) 10 "t2.id start 10")
              (assert-eq (pg-identity-def-increment def) 2 "t2.id inc 2")
              (assert-eq (pg-identity-next-value db "t2" "id") 10 "t2.id first 10")
              (assert-eq (pg-identity-next-value db "t2" "id") 12 "t2.id second 12"))

            ;; Invalid sequence option on 2nd identity column rolls back both table and 1st column.
            (assert-err
             (lambda ()
               (run-sql "CREATE TABLE bad_id (a INT GENERATED ALWAYS AS IDENTITY, b INT GENERATED ALWAYS AS IDENTITY (INCREMENT BY 0))"))
             "22023" "invalid increment 0")
            (assert-eq (find-table db "bad_id") nil "bad_id table rolled back")
            (assert-eq (pg-identity-lookup db "bad_id" "a") nil "bad_id.a identity rolled back")
            (assert-eq (pg-identity-lookup db "bad_id" "b") nil "bad_id.b not registered")
            """
        )
        self.assertIn("OK", out)

    def test_drop_table_rename_table_and_drop_column(self) -> None:
        out = _run_test(
            """
            (run-sql "CREATE TABLE r1 (id INT GENERATED ALWAYS AS IDENTITY, code INT GENERATED BY DEFAULT AS IDENTITY (START WITH 100), v TEXT)")
            (assert-eq (pg-identity-next-value db "r1" "id") 1 "r1.id -> 1")

            ;; RENAME TABLE preserves seq-name and counter.
            (run-sql "ALTER TABLE r1 RENAME TO r2")
            (assert-eq (pg-identity-lookup db "r1" "id") nil "r1.id gone after rename")
            (let ((def (pg-identity-lookup db "r2" "id")))
              (assert-true def "r2.id present after rename")
              (assert-eq (pg-identity-def-seq-name def) "r1_id_seq" "seq-name preserved")
              (assert-eq (pg-identity-next-value db "r2" "id") 2 "counter preserved -> 2"))

            ;; DROP COLUMN removes only dropped column metadata.
            (run-sql "ALTER TABLE r2 DROP COLUMN code")
            (assert-eq (pg-identity-lookup db "r2" "code") nil "r2.code dropped")
            (assert-true (pg-identity-lookup db "r2" "id") "r2.id survives drop column")

            ;; DROP TABLE cleans up remaining identity entries.
            (run-sql "DROP TABLE r2")
            (assert-eq (pg-identity-lookup db "r2" "id") nil "r2.id removed on drop table")

            ;; Temp table rename & drop.
            (run-sql "CREATE TEMP TABLE tr1 (id INT GENERATED ALWAYS AS IDENTITY, v TEXT)")
            (assert-true (pg-identity-lookup db "pg_temp.tr1" "id") "temp tr1.id registered")
            (run-sql "ALTER TABLE tr1 RENAME TO tr2")
            (assert-eq (pg-identity-lookup db "pg_temp.tr1" "id") nil "temp tr1.id gone")
            (assert-true (pg-identity-lookup db "pg_temp.tr2" "id") "temp tr2.id moved")
            (run-sql "DROP TABLE tr2")
            (assert-eq (pg-identity-lookup db "pg_temp.tr2" "id") nil "temp tr2.id dropped")
            """
        )
        self.assertIn("OK", out)

    def test_tx_savepoint_and_chain_preserve_counters(self) -> None:
        out = _run_test(
            """
            (run-sql "CREATE TABLE base (id INT GENERATED ALWAYS AS IDENTITY, v TEXT)")
            (assert-eq (pg-identity-next-value db "base" "id") 1 "pre-tx 1")

            ;; TX ROLLBACK undoes CREATE TABLE identity registration, keeps counter advance.
            (run-sql "BEGIN")
            (run-sql "CREATE TABLE tx_tmp (id INT GENERATED ALWAYS AS IDENTITY, v TEXT)")
            (assert-true (pg-identity-lookup db "tx_tmp" "id") "tx_tmp visible in tx")
            (assert-eq (pg-identity-next-value db "base" "id") 2 "base in tx -> 2")
            (run-sql "ROLLBACK")
            (assert-eq (pg-identity-lookup db "tx_tmp" "id") nil "tx_tmp rolled back")
            (assert-true (pg-identity-lookup db "base" "id") "base intact")
            (assert-eq (pg-identity-next-value db "base" "id") 3 "base counter kept -> 3")

            ;; SAVEPOINT / ROLLBACK TO / RELEASE / COMMIT AND CHAIN / ROLLBACK AND CHAIN.
            (run-sql "BEGIN")
            (run-sql "SAVEPOINT sp1")
            (run-sql "CREATE TABLE sp_t (id INT GENERATED ALWAYS AS IDENTITY, v TEXT)")
            (assert-true (pg-identity-lookup db "sp_t" "id") "sp_t created after sp1")
            (assert-eq (pg-identity-next-value db "base" "id") 4 "base before rollback to sp1 -> 4")
            (run-sql "ROLLBACK TO SAVEPOINT sp1")
            (assert-eq (pg-identity-lookup db "sp_t" "id") nil "sp_t undone by rollback to sp1")
            (assert-eq (pg-identity-next-value db "base" "id") 5 "base counter kept after sp1 -> 5")
            (run-sql "CREATE TABLE sp_keep (id INT GENERATED ALWAYS AS IDENTITY, v TEXT)")
            (run-sql "RELEASE SAVEPOINT sp1")
            (run-sql "COMMIT AND CHAIN")
            (assert-true (pg-identity-lookup db "sp_keep" "id") "sp_keep committed")
            (run-sql "CREATE TABLE chain_rb (id INT GENERATED ALWAYS AS IDENTITY, v TEXT)")
            (assert-true (pg-identity-lookup db "chain_rb" "id") "chain_rb visible in chained tx")
            (assert-eq (pg-identity-next-value db "base" "id") 6 "base in chained tx -> 6")
            (run-sql "ROLLBACK AND CHAIN")
            (assert-eq (pg-identity-lookup db "chain_rb" "id") nil "chain_rb rolled back by ROLLBACK AND CHAIN")
            (assert-eq (pg-identity-next-value db "base" "id") 7 "base counter kept -> 7")
            (run-sql "CREATE TABLE chain_rb2 (id INT GENERATED ALWAYS AS IDENTITY, v TEXT)")
            (run-sql "ROLLBACK")
            (assert-eq (pg-identity-lookup db "chain_rb2" "id") nil "chain_rb2 rolled back by final ROLLBACK")
            (assert-eq (pg-identity-next-value db "base" "id") 8 "base counter kept -> 8")
            """
        )
        self.assertIn("OK", out)

    def test_sqlite_dialect_still_rejects_identity(self) -> None:
        out = _run_test(
            """
            ;; Bypass parser flag to verify engine-ddl-core.lisp itself still rejects in SQLite dialect.
            (let* ((cd (asql.sql::make-col-def :name "id"
                                               :type "INT"
                                               :generated-expr '(:identity :always nil)))
                   (st (asql.sql::make-stmt-create-table :name "sq_t"
                                                         :columns (list cd))))
              (assert-unsup (lambda () (exec-create-table db st))
                            "exec-create-table rejects :identity in SQLite dialect"))
            """,
            dialect="sqlite",
        )
        self.assertIn("OK", out)


if __name__ == "__main__":
    unittest.main()
