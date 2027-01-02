#!/usr/bin/env python3
"""Wave 62 S291 tests: chain-tx 25P01 & side-hook guards, *db-unique-deferrable*
list-buckets for overlapping PK/UNIQUE constraints, and FK type/PK parity.

Covers:
1. COMMIT AND CHAIN / ROLLBACK AND CHAIN outside TX raise SQLSTATE 25P01 with
   exact PG 17.12 messages; TX-end side hooks (cursors, identity, DDL side maps,
   etc.) are guarded by was-tx-active; in-TX chaining still works.
2. *db-unique-deferrable* list-bucket per sorted column-set:
   - Overlapping named PK + UNIQUE coexist with independent deferrable flags.
   - Lookup prefers an :INITIALLY-DEFERRED entry and preserves exact plist shape.
   - Dropping one overlapping constraint (PK or UNIQUE, named or unnamed) keeps
     the sibling intact; dropping a non-deferrable sibling keeps the deferrable one.
   - Re-registering the same :name replaces in place; :deferrable nil with :name
     unregisters only that entry.
   - In-place :name string mutation is isolated across lookups, savepoint
     snapshots, and DROP TABLE take/put undo.
   - Savepoint rollback, TEMP table RENAME, and DROP COLUMN shift preserve buckets.
3. FK type compatibility & omitted parent PK SQLSTATE:
   - Scalar inet->cidr and cidr->inet both allowed (CREATE TABLE & ALTER TABLE).
   - Mismatched array element types (int4[]->int8[], int8[]->int4[], int2[]->int4[],
     varchar[]->text[], char(5)[]->text[], float8[]->float4[], inet[]->cidr[],
     cidr[]->inet[]) rejected with 42804 (CREATE TABLE & ALTER TABLE).
   - Matching array aliases (int4[]/integer[]/int[], text[]/text[], int4[][]/int4[])
     allowed.
   - ALTER TABLE ADD CONSTRAINT ... FOREIGN KEY (a) REFERENCES p_no_pk raises 42704
     in PG mode (and keeps 42830 in SQLite mode).
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg", package: str = "asql.exec") -> str:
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
        f'(in-package #:{package})\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym}))\n'
        f'{expr}\n'
        f')\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False, dir="/fast/tmp") as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        res = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


class TestW62S291DdlCore(unittest.TestCase):
    def test_chain_tx_outside_tx_raises_25p01_and_guards_hooks(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (unwind-protect
      (labels ((assert-true (c msg) (unless c (error "ASSERT-FAIL: ~A" msg)))
               (assert-equal (a b msg)
                 (unless (equal a b)
                   (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
               (catch-err (fn)
                 (handler-case (progn (funcall fn) (values nil nil))
                   (asql.util:asql-error (e)
                     (values (asql.util:asql-error-code e)
                             (asql.util:asql-error-message e))))))
        ;; COMMIT AND CHAIN outside TX -> 25P01 exact PG 17.12 message
        (multiple-value-bind (code msg)
            (catch-err (lambda () (exec-statement-1 db '(:commit-chain) nil)))
          (assert-equal code "25P01" "commit-chain outside tx code")
          (assert-equal msg "COMMIT AND CHAIN can only be used in transaction blocks"
                        "commit-chain outside tx msg"))
        ;; ROLLBACK AND CHAIN outside TX -> 25P01 exact PG 17.12 message
        (multiple-value-bind (code msg)
            (catch-err (lambda () (exec-statement-1 db '(:rollback-chain) nil)))
          (assert-equal code "25P01" "rollback-chain outside tx code")
          (assert-equal msg "ROLLBACK AND CHAIN can only be used in transaction blocks"
                        "rollback-chain outside tx msg"))
        ;; Verify TX-end hooks are NOT called when was-tx-active is NIL (simulating S290 no-op COMMIT/ROLLBACK)
        (let ((orig-commit #'exec-commit)
              (orig-rollback #'exec-rollback)
              (orig-cur-c (symbol-function 'pg-cursor-on-tx-commit))
              (orig-cur-r (symbol-function 'pg-cursor-on-tx-rollback))
              (orig-id-c (symbol-function 'pg-identity-on-tx-commit))
              (orig-id-r (symbol-function 'pg-identity-on-tx-rollback))
              (orig-ddl-c #'%pg-ddl-side-tx-commit)
              (orig-ddl-r #'%pg-ddl-side-tx-rollback)
              (hook-calls nil))
          (unwind-protect
               (progn
                 (setf (symbol-function 'exec-commit) (lambda (d) (declare (ignore d)) :noop))
                 (setf (symbol-function 'exec-rollback) (lambda (d) (declare (ignore d)) :noop))
                 (setf (symbol-function 'pg-cursor-on-tx-commit) (lambda (d) (declare (ignore d)) (push :cur-c hook-calls)))
                 (setf (symbol-function 'pg-cursor-on-tx-rollback) (lambda (d) (declare (ignore d)) (push :cur-r hook-calls)))
                 (setf (symbol-function 'pg-identity-on-tx-commit) (lambda (d) (declare (ignore d)) (push :id-c hook-calls)))
                 (setf (symbol-function 'pg-identity-on-tx-rollback) (lambda (d) (declare (ignore d)) (push :id-r hook-calls)))
                 (setf (symbol-function '%pg-ddl-side-tx-commit) (lambda (d) (declare (ignore d)) (push :ddl-c hook-calls)))
                 (setf (symbol-function '%pg-ddl-side-tx-rollback) (lambda (d) (declare (ignore d)) (push :ddl-r hook-calls)))
                 (assert-true (not (asql-db-tx-active db)) "not in tx")
                 (execute-sql db "COMMIT")
                 (execute-sql db "ROLLBACK")
                 (assert-equal hook-calls nil "no-op COMMIT/ROLLBACK outside TX must not call TX-end hooks"))
            (setf (symbol-function 'exec-commit) orig-commit
                  (symbol-function 'exec-rollback) orig-rollback
                  (symbol-function 'pg-cursor-on-tx-commit) orig-cur-c
                  (symbol-function 'pg-cursor-on-tx-rollback) orig-cur-r
                  (symbol-function 'pg-identity-on-tx-commit) orig-id-c
                  (symbol-function 'pg-identity-on-tx-rollback) orig-id-r
                  (symbol-function '%pg-ddl-side-tx-commit) orig-ddl-c
                  (symbol-function '%pg-ddl-side-tx-rollback) orig-ddl-r)))
        ;; In-TX COMMIT AND CHAIN / ROLLBACK AND CHAIN still succeed and keep TX active
        (execute-sql db "CREATE TABLE ch_t (a int)")
        (execute-sql db "BEGIN")
        (execute-sql db "INSERT INTO ch_t VALUES (1)")
        (exec-statement-1 db '(:commit-chain) nil)
        (assert-true (asql-db-tx-active db) "tx active after commit-chain")
        (execute-sql db "INSERT INTO ch_t VALUES (2)")
        (exec-statement-1 db '(:rollback-chain) nil)
        (assert-true (asql-db-tx-active db) "tx active after rollback-chain")
        (execute-sql db "ROLLBACK")
        (assert-true (not (asql-db-tx-active db)) "tx closed after rollback")
        (assert-equal (exec-result-rows (execute-sql db "SELECT a FROM ch_t")) '((1)) "chained rows")
        (format t "CHAIN_TX_GUARD_OK~%"))
    (close-db db)))
'''
        self.assertIn("CHAIN_TX_GUARD_OK", _run_lisp(expr))

    def test_unique_deferrable_list_buckets(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (unwind-protect
      (labels ((assert-true (c msg) (unless c (error "ASSERT-FAIL: ~A" msg)))
               (assert-equal (a b msg)
                 (unless (equal a b)
                   (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
               (tbl-of (name) (find-table-for-query db name))
               (info-of (name idxs) (pg-unique-constraint-deferrable-info db (tbl-of name) idxs))
               (bucket-of (canon idxs)
                 (let* ((ht (gethash db *db-unique-deferrable*))
                        (inner (and ht (gethash canon ht))))
                   (and inner (gethash idxs inner)))))
        ;; 1. Overlapping named PK (initially immediate) + named UNIQUE (initially deferred)
        (execute-sql db "CREATE TABLE ov (pad int, a int)")
        (execute-sql db "ALTER TABLE ov ADD CONSTRAINT ov_pk PRIMARY KEY (a) DEFERRABLE")
        (execute-sql db "ALTER TABLE ov ADD CONSTRAINT ov_uq UNIQUE (a) DEFERRABLE INITIALLY DEFERRED")
        (assert-equal (length (bucket-of "ov" '(1))) 2 "two entries in bucket")
        (assert-equal (info-of "ov" '(1)) '(:name "ov_uq" :deferrable t :initially-deferred t)
                      "lookup prefers initially-deferred")
        ;; Re-registering same name replaces in place (still length 2)
        (%unique-deferrable-register db (tbl-of "ov") '(1)
                                     :name "ov_pk" :deferrable t :initially-deferred nil)
        (assert-equal (length (bucket-of "ov" '(1))) 2 "re-register same name no dup")
        ;; Drop initially-deferred UNIQUE -> PK survives!
        (execute-sql db "ALTER TABLE ov DROP CONSTRAINT ov_uq")
        (assert-equal (length (bucket-of "ov" '(1))) 1 "one entry remains")
        (assert-equal (info-of "ov" '(1)) '(:name "ov_pk" :deferrable t :initially-deferred nil)
                      "PK survives UNIQUE drop")

        ;; 2. Reverse order: PK initially deferred, UNIQUE initially immediate; drop PK -> UNIQUE survives!
        (execute-sql db "ALTER TABLE ov ADD CONSTRAINT ov_uq2 UNIQUE (a) DEFERRABLE")
        (assert-equal (info-of "ov" '(1)) '(:name "ov_uq2" :deferrable t :initially-deferred nil)
                      "bucket head before replace")
        (%unique-deferrable-register db (tbl-of "ov") '(1)
                                     :name "ov_pk" :deferrable t :initially-deferred t)
        (assert-equal (info-of "ov" '(1)) '(:name "ov_pk" :deferrable t :initially-deferred t)
                      "updated PK preferred")
        (execute-sql db "ALTER TABLE ov DROP CONSTRAINT ov_pk")
        (assert-equal (info-of "ov" '(1)) '(:name "ov_uq2" :deferrable t :initially-deferred nil)
                      "UNIQUE survives PK drop")

        ;; 3. Dropping a non-deferrable named PK does NOT remove sibling deferrable UNIQUE
        (execute-sql db "ALTER TABLE ov ADD CONSTRAINT ov_pk_nd PRIMARY KEY (a)")
        (execute-sql db "ALTER TABLE ov DROP CONSTRAINT ov_pk_nd")
        (assert-equal (info-of "ov" '(1)) '(:name "ov_uq2" :deferrable t :initially-deferred nil)
                      "non-deferrable PK drop keeps deferrable UNIQUE")

        ;; 4. Unnamed PK (DEFERRABLE) + named UNIQUE (DEFERRABLE INITIALLY DEFERRED)
        (execute-sql db "CREATE TABLE ov_un (a int)")
        (execute-sql db "ALTER TABLE ov_un ADD PRIMARY KEY (a) DEFERRABLE")
        (execute-sql db "ALTER TABLE ov_un ADD CONSTRAINT ov_un_uq UNIQUE (a) DEFERRABLE INITIALLY DEFERRED")
        (assert-equal (length (bucket-of "ov_un" '(0))) 2 "unnamed PK + named UNIQUE coexist")
        (execute-sql db "ALTER TABLE ov_un DROP CONSTRAINT ov_un_pkey")
        (assert-equal (info-of "ov_un" '(0)) '(:name "ov_un_uq" :deferrable t :initially-deferred t)
                      "named UNIQUE survives unnamed PK drop")
        (execute-sql db "ALTER TABLE ov_un ADD PRIMARY KEY (a) DEFERRABLE")
        (execute-sql db "ALTER TABLE ov_un DROP CONSTRAINT ov_un_uq")
        (assert-equal (info-of "ov_un" '(0)) '(:name nil :deferrable t :initially-deferred nil)
                      "unnamed PK survives named UNIQUE drop")

        ;; 5. :deferrable nil with :name removes only that named entry
        (execute-sql db "ALTER TABLE ov_un ADD CONSTRAINT ov_un_uq2 UNIQUE (a) DEFERRABLE INITIALLY DEFERRED")
        (%unique-deferrable-register db (tbl-of "ov_un") '(0) :name "ov_un_uq2" :deferrable nil)
        (assert-equal (info-of "ov_un" '(0)) '(:name nil :deferrable t :initially-deferred nil)
                      "deferrable=nil with name removes only named entry")

        ;; 6. In-place :name string mutation isolation across lookup, snapshot copy, and take/put
        (execute-sql db "CREATE TABLE mut (a int)")
        (execute-sql db "ALTER TABLE mut ADD CONSTRAINT mut_pk PRIMARY KEY (a) DEFERRABLE")
        (let ((info (info-of "mut" '(0))))
          (setf (aref (getf info :name) 0) #\Z)
          (assert-equal (getf (info-of "mut" '(0)) :name) "mut_pk"
                        "in-place mutation of returned :name isolated"))
        (let ((snap (%snapshot-unique-deferrable db)))
          (let* ((ht (gethash db *db-unique-deferrable*))
                 (inner (gethash "mut" ht))
                 (first-p (first (gethash '(0) inner))))
            (setf (aref (getf first-p :name) 0) #\Q))
          (%restore-unique-deferrable db snap)
          (assert-equal (getf (info-of "mut" '(0)) :name) "mut_pk"
                        "in-place mutation isolated by snapshot/restore"))
        (multiple-value-bind (taken found) (%unique-deferrable-take-table db "mut")
          (assert-true found "take found mut")
          (let ((first-p (first (gethash '(0) taken))))
            (%unique-deferrable-put-table db "mut" taken)
            (setf (aref (getf first-p :name) 0) #\W)
            (assert-equal (getf (info-of "mut" '(0)) :name) "mut_pk"
                          "in-place mutation isolated by take/put")))

        ;; 7. Savepoint rollback & DROP COLUMN shift preserve overlapping buckets
        (execute-sql db "BEGIN")
        (execute-sql db "ALTER TABLE ov ADD CONSTRAINT ov_pk_sp PRIMARY KEY (a) DEFERRABLE INITIALLY DEFERRED")
        (execute-sql db "SAVEPOINT sp1")
        (execute-sql db "ALTER TABLE ov DROP CONSTRAINT ov_uq2")
        (assert-equal (length (bucket-of "ov" '(1))) 1 "dropped inside sp1")
        (execute-sql db "ROLLBACK TO SAVEPOINT sp1")
        (assert-equal (length (bucket-of "ov" '(1))) 2 "sp1 restores sibling in bucket")
        (execute-sql db "COMMIT")
        (execute-sql db "ALTER TABLE ov DROP COLUMN pad")
        (assert-equal (length (bucket-of "ov" '(0))) 2 "DROP COLUMN shifts whole bucket")
        (assert-equal (bucket-of "ov" '(1)) nil "old bucket key cleared after DROP COLUMN")

        ;; 8. TEMP table RENAME moves whole overlapping bucket
        (execute-sql db "CREATE TEMP TABLE tmp_ov (a int)")
        (execute-sql db "ALTER TABLE tmp_ov ADD CONSTRAINT tmp_pk PRIMARY KEY (a) DEFERRABLE")
        (execute-sql db "ALTER TABLE tmp_ov ADD CONSTRAINT tmp_uq UNIQUE (a) DEFERRABLE INITIALLY DEFERRED")
        (execute-sql db "ALTER TABLE tmp_ov RENAME TO tmp_ov2")
        (assert-equal (length (bucket-of "pg_temp.tmp_ov2" '(0))) 2 "TEMP rename moves bucket")
        (assert-equal (bucket-of "pg_temp.tmp_ov" '(0)) nil "TEMP rename clears old key")

        ;; 9. Astra r1: pg-unique-constraint-deferrable-entries exported & returns both copied entries
        (multiple-value-bind (sym status)
            (find-symbol "PG-UNIQUE-CONSTRAINT-DEFERRABLE-ENTRIES" "ASQL.EXEC")
          (assert-true sym "entries helper symbol exists")
          (assert-equal status :external "entries helper is exported"))
        (let ((entries (pg-unique-constraint-deferrable-entries db (tbl-of "tmp_ov2") '(0))))
          (assert-equal (length entries) 2 "entries returns both overlapping entries")
          (assert-true (find "tmp_pk" entries :key (lambda (p) (getf p :name)) :test #'equal)
                       "entries includes tmp_pk")
          (assert-true (find "tmp_uq" entries :key (lambda (p) (getf p :name)) :test #'equal)
                       "entries includes tmp_uq")
          (assert-equal (getf (find "tmp_pk" entries :key (lambda (p) (getf p :name)) :test #'equal) :kind)
                        :pk "tmp_pk has :kind :pk")
          (assert-equal (getf (find "tmp_uq" entries :key (lambda (p) (getf p :name)) :test #'equal) :kind)
                        :unique "tmp_uq has :kind :unique")
          ;; In-place mutation on returned entries list does not corrupt catalog
          (setf (aref (getf (first entries) :name) 0) #\X)
          (assert-true (not (some (lambda (p) (char= (aref (getf p :name) 0) #\X))
                                  (pg-unique-constraint-deferrable-entries db (tbl-of "tmp_ov2") '(0))))
                       "entries returns fresh :name copies"))

        ;; 10. Astra r1: Dropping a named non-deferrable sibling preserves an unnamed deferrable sibling
        (execute-sql db "CREATE TABLE astra_nnd (a int)")
        (execute-sql db "ALTER TABLE astra_nnd ADD UNIQUE (a) DEFERRABLE")
        (execute-sql db "ALTER TABLE astra_nnd ADD CONSTRAINT astra_pk_nd PRIMARY KEY (a)")
        (execute-sql db "ALTER TABLE astra_nnd DROP CONSTRAINT astra_pk_nd")
        (assert-equal (info-of "astra_nnd" '(0)) '(:name nil :deferrable t :initially-deferred nil)
                      "named non-deferrable PK drop keeps unnamed deferrable UNIQUE")
        ;; Also reverse: unnamed deferrable PK survives named non-deferrable UNIQUE drop
        (execute-sql db "CREATE TABLE astra_nnd2 (a int)")
        (execute-sql db "ALTER TABLE astra_nnd2 ADD PRIMARY KEY (a) DEFERRABLE INITIALLY DEFERRED")
        (execute-sql db "ALTER TABLE astra_nnd2 ADD CONSTRAINT astra_uq_nd UNIQUE (a)")
        (execute-sql db "ALTER TABLE astra_nnd2 DROP CONSTRAINT astra_uq_nd")
        (assert-equal (info-of "astra_nnd2" '(0)) '(:name nil :deferrable t :initially-deferred t)
                      "named non-deferrable UNIQUE drop keeps unnamed deferrable PK")

        ;; 11. Astra r1: Dropping an unnamed non-deferrable PK preserves an unnamed deferrable UNIQUE
        (execute-sql db "CREATE TABLE astra_un_pk (a int PRIMARY KEY)")
        (execute-sql db "ALTER TABLE astra_un_pk ADD UNIQUE (a) DEFERRABLE")
        (execute-sql db "ALTER TABLE astra_un_pk DROP CONSTRAINT astra_un_pk_pkey")
        (assert-equal (info-of "astra_un_pk" '(0)) '(:name nil :deferrable t :initially-deferred nil)
                      "unnamed PK drop keeps unnamed deferrable UNIQUE via :kind")
        ;; Reverse: dropping an unnamed non-deferrable UNIQUE preserves an unnamed deferrable PK
        (execute-sql db "CREATE TABLE astra_un_uq (a int)")
        (execute-sql db "ALTER TABLE astra_un_uq ADD UNIQUE (a)")
        (execute-sql db "ALTER TABLE astra_un_uq ADD PRIMARY KEY (a) DEFERRABLE INITIALLY DEFERRED")
        (execute-sql db "ALTER TABLE astra_un_uq DROP CONSTRAINT astra_un_uq_a_key")
        (assert-equal (info-of "astra_un_uq" '(0)) '(:name nil :deferrable t :initially-deferred t)
                      "unnamed UNIQUE drop keeps unnamed deferrable PK via :kind")

        (format t "UNIQUE_DEFERRABLE_BUCKETS_OK~%"))
    (close-db db)))
'''
        self.assertIn("UNIQUE_DEFERRABLE_BUCKETS_OK", _run_lisp(expr))

    def test_fk_type_compat_and_alter_no_pk_42704(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (unwind-protect
      (labels ((assert-true (c msg) (unless c (error "ASSERT-FAIL: ~A" msg)))
               (assert-equal (a b msg)
                 (unless (equal a b)
                   (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
               (catch-err (sql)
                 (handler-case (progn (execute-sql db sql) (values nil nil))
                   (asql.util:asql-error (e)
                     (values (asql.util:asql-error-code e)
                             (asql.util:asql-error-message e))))))
        ;; Scalar inet <-> cidr allowed both directions (CREATE TABLE and ALTER TABLE)
        (execute-sql db "CREATE TABLE p_inet (a inet PRIMARY KEY)")
        (execute-sql db "CREATE TABLE c_cidr (a cidr REFERENCES p_inet(a))")
        (execute-sql db "CREATE TABLE p_cidr (a cidr PRIMARY KEY)")
        (execute-sql db "CREATE TABLE c_inet (a inet REFERENCES p_cidr(a))")
        (execute-sql db "CREATE TABLE c_inet_alt (a inet)")
        (execute-sql db "ALTER TABLE c_inet_alt ADD CONSTRAINT fk_ic FOREIGN KEY (a) REFERENCES p_cidr(a)")
        (execute-sql db "CREATE TABLE c_cidr_alt (a cidr)")
        (execute-sql db "ALTER TABLE c_cidr_alt ADD CONSTRAINT fk_ci FOREIGN KEY (a) REFERENCES p_inet(a)")

        ;; Matching array aliases allowed
        (execute-sql db "CREATE TABLE p_i4a (a int4[] PRIMARY KEY)")
        (execute-sql db "CREATE TABLE c_i4a (a int4[] REFERENCES p_i4a(a))")
        (execute-sql db "CREATE TABLE c_inta (a integer[] REFERENCES p_i4a(a))")
        (execute-sql db "CREATE TABLE c_int_a (a int[] REFERENCES p_i4a(a))")
        (execute-sql db "CREATE TABLE c_i4aa (a int4[][] REFERENCES p_i4a(a))")
        (execute-sql db "CREATE TABLE p_texta (a text[] PRIMARY KEY)")
        (execute-sql db "CREATE TABLE c_texta (a text[] REFERENCES p_texta(a))")
        (execute-sql db "CREATE TABLE p_ineta (a inet[] PRIMARY KEY)")
        (execute-sql db "CREATE TABLE p_cidra (a cidr[] PRIMARY KEY)")
        (execute-sql db "CREATE TABLE p_f4a (a float4[] PRIMARY KEY)")

        ;; Mismatched array element types rejected with 42804 (CREATE TABLE & ALTER TABLE)
        (dolist (sql '("CREATE TABLE bad_i8_i4 (a int8[] REFERENCES p_i4a(a))"
                       "CREATE TABLE bad_i2_i4 (a int2[] REFERENCES p_i4a(a))"
                       "CREATE TABLE bad_vc_tx (a varchar[] REFERENCES p_texta(a))"
                       "CREATE TABLE bad_ch_tx (a char(5)[] REFERENCES p_texta(a))"
                       "CREATE TABLE bad_f8_f4 (a float8[] REFERENCES p_f4a(a))"
                       "CREATE TABLE bad_cd_in (a cidr[] REFERENCES p_ineta(a))"
                       "CREATE TABLE bad_in_cd (a inet[] REFERENCES p_cidra(a))"))
          (multiple-value-bind (code msg) (catch-err sql)
            (declare (ignore msg))
            (assert-equal code "42804" (format nil "CREATE mismatch: ~A" sql))))

        (execute-sql db "CREATE TABLE bad_alt (a int8[])")
        (multiple-value-bind (code msg)
            (catch-err "ALTER TABLE bad_alt ADD CONSTRAINT fk_bad FOREIGN KEY (a) REFERENCES p_i4a(a)")
          (declare (ignore msg))
          (assert-equal code "42804" "ALTER TABLE int8[] -> int4[]"))

        ;; Unrecognized array element types fail closed (oid[] vs integer[] -> 42804; oid[] vs oid[] -> OK)
        (execute-sql db "CREATE TABLE p_oida (a oid[] PRIMARY KEY)")
        (execute-sql db "CREATE TABLE c_oida (a oid[] REFERENCES p_oida(a))")
        (execute-sql db "CREATE TABLE c_oida_pgcat (a pg_catalog.oid[] REFERENCES p_oida(a))")
        (execute-sql db "CREATE TABLE p_int_sc (a integer PRIMARY KEY)")
        (dolist (sql '("CREATE TABLE bad_oid_i4 (a oid[] REFERENCES p_i4a(a))"
                       "CREATE TABLE bad_i4_oid (a integer[] REFERENCES p_oida(a))"
                       "CREATE TABLE bad_oid_sc (a oid[] REFERENCES p_int_sc(a))"
                       "CREATE TABLE bad_rg_i4 (a int4range[] REFERENCES p_i4a(a))"))
          (multiple-value-bind (code msg) (catch-err sql)
            (declare (ignore msg))
            (assert-equal code "42804" (format nil "unknown array CREATE mismatch: ~A" sql))))
        (execute-sql db "CREATE TABLE bad_oid_alt (a oid[])")
        (multiple-value-bind (code msg)
            (catch-err "ALTER TABLE bad_oid_alt ADD CONSTRAINT fk_oid_i4 FOREIGN KEY (a) REFERENCES p_i4a(a)")
          (declare (ignore msg))
          (assert-equal code "42804" "ALTER TABLE oid[] -> int4[]"))

        ;; Omitted parent cols lacking PK -> 42704 in PG mode
        (execute-sql db "CREATE TABLE p_no_pk (a int)")
        (execute-sql db "CREATE TABLE c_no_pk (a int)")
        (multiple-value-bind (code msg)
            (catch-err "ALTER TABLE c_no_pk ADD CONSTRAINT fk_nopk FOREIGN KEY (a) REFERENCES p_no_pk")
          (assert-equal code "42704" "ALTER TABLE omitted parent cols no PK code")
          (assert-equal msg "there is no primary key for referenced table \"p_no_pk\""
                        "ALTER TABLE omitted parent cols no PK msg"))

        (format t "FK_COMPAT_AND_NOPK_OK~%"))
    (close-db db)))
'''
        self.assertIn("FK_COMPAT_AND_NOPK_OK", _run_lisp(expr))

    def test_sqlite_alter_no_pk_keeps_42830(self) -> None:
        expr = r'''
(let ((db (open-db ":memory:")))
  (unwind-protect
      (progn
        (execute-sql db "CREATE TABLE p_no_pk (a INTEGER)")
        (execute-sql db "CREATE TABLE c_no_pk (a INTEGER)")
        (let ((code nil))
          (handler-case
              (exec-alter-add-constraint
               db
               (asql.sql:make-stmt-alter-add-constraint
                :table "c_no_pk"
                :cname "fk_nopk"
                :kind :foreign-key
                :columns '("a")
                :fk-def (asql.sql:make-fk-def :parent "p_no_pk" :cols nil)))
            (asql.util:asql-error (e) (setq code (asql.util:asql-error-code e))))
          (unless (equal code "42830")
            (error "Expected 42830 in SQLite mode, got ~S" code))
          (format t "SQLITE_NOPK_42830_OK~%")))
    (close-db db)))
'''
        self.assertIn("SQLITE_NOPK_42830_OK", _run_lisp(expr, dialect="sqlite"))


if __name__ == "__main__":
    unittest.main()
