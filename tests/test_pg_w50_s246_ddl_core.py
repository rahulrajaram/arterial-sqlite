#!/usr/bin/env python3
"""Wave 50 S246 tests: CREATE [TEMP] SEQUENCE + index key-colls/key-opclasses.

Tests `src/exec/engine-ddl-core.lisp` both:
  1. Standalone before S249 merges (verifying fboundp guards do not error when
     stmt-create-sequence / stmt-create-index-key-opclasses are absent).
  2. With S249-compatible AST structs and S245's exact PLIST `:options` contract:
     `(:as <type-str> :increment <int> :minvalue <int|:none> :maxvalue <int|:none>
       :start <int> :cache <int> :cycle <t|nil> :owned-by <str|:none>)`
     covering:
       - Non-PG dialect rejection (sql-unsupported-error)
       - stmt-schema-mutating-p / tx-replayable-p / stmt-declares-temp-p
       - CREATE SEQUENCE defaults, tag, nextval/currval/lastval end-to-end
       - DEFAULT nextval('default_seq') on INSERT (omitted col, DEFAULT, DEFAULT VALUES)
       - IF NOT EXISTS (42P07 without it; no reset & no dirty bump with it)
       - START, INCREMENT (pos/neg), MINVALUE/MAXVALUE/:none, CYCLE/NO CYCLE,
         CACHE, AS smallint/integer/bigint, OWNED BY <str>/:none
       - 22023 / 2200H / 42601 / 42P16 / 3F000 / 55000 / 42P01 / 42883 errors
       - Odd-length, duplicate-key, circular plist rejection
       - TEMP / pg_temp sequence isolation & shadowing
       - Structured (schema . base) key non-collision (`a.b` vs `"a.b"`)
       - Transactional CREATE SEQUENCE rollback & savepoints vs non-transactional nextval
       - Rolled-back sequence session invalidation (`lastval()` -> 55000, `currvals` pruned)
       - Isolated session view (asql-db-shared) canonical sequence identity reconciliation
         on COMMIT (single shared counter, session-local currval preserved)
       - exec-create-index populating deep-copied :key-colls / :key-opclasses
         (string mutation safe), length/type/proper-list/circular-error validation (22023),
         preservation across REINDEX and TEMP ALTER TABLE RENAME TO, and S240 matching.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")

# Define S249-matching AST symbols only if not already loaded (for standalone pre-merge runs).
S249_SHIM = r'''
(in-package #:asql.sql)
(unless (fboundp 'stmt-create-sequence-p)
  (defstruct stmt-create-sequence name temp if-not-exists options)
  (export '(stmt-create-sequence make-stmt-create-sequence
            stmt-create-sequence-p stmt-create-sequence-name
            stmt-create-sequence-temp stmt-create-sequence-if-not-exists
            stmt-create-sequence-options)))
(defvar *test-idx-opclasses* (make-hash-table :test 'eq))
(unless (fboundp 'stmt-create-index-key-opclasses)
  (defun stmt-create-index-key-opclasses (stmt)
    (gethash stmt *test-idx-opclasses*))
  (export '(stmt-create-index-key-opclasses)))
(defun %test-set-idx-opclasses (stmt val)
  (if (fboundp '(setf stmt-create-index-key-opclasses))
      (setf (stmt-create-index-key-opclasses stmt) val)
      (setf (gethash stmt *test-idx-opclasses*) val)))
(in-package #:asql.exec)
'''


def _run_lisp(expr: str, dialect: str = "pg", with_shim: bool = True) -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    shim = S249_SHIM if with_shim else ""
    driver = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f'{shim}\n'
        f'(in-package #:asql.exec)\n'
        f'(let* ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'       (db (open-db ":memory:")))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (ex (sql) (exec-statement-1 db (p1 sql) nil))\n'
        f'         (capture (label fn)\n'
        f'           (handler-case\n'
        f'               (let ((res (funcall fn)))\n'
        f'                 (if (exec-result-p res)\n'
        f'                     (format t "KV:~A:OK:~A:~A:~S~%" label\n'
        f'                             (exec-result-command-p res)\n'
        f'                             (exec-result-tag res)\n'
        f'                             (exec-result-rows res))\n'
        f'                     (format t "KV:~A:VAL:~S~%" label res)))\n'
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


class TestPgW50S246DdlCore(unittest.TestCase):
    def test_fboundp_guards_without_s249(self):
        out = _run_lisp(
            '''
(let ((dummy (asql.sql:make-stmt-create-table :name "g_t")))
  (format t "KV:mut:~A~%" (stmt-schema-mutating-p dummy))
  (format t "KV:rep:~A~%" (tx-replayable-p dummy))
  (format t "KV:tmp:~A~%" (stmt-declares-temp-p dummy))
  (format t "KV:seqp:~A~%" (%stmt-create-sequence-p dummy)))
(capture "idx" (lambda ()
                 (ex "CREATE TABLE g_t (a text, b int)")
                 (ex "CREATE INDEX g_idx ON g_t (a, b)")))
(format t "KV:kcolls:~S~%" (asql-index-key-colls (gethash "g_idx" (asql-db-indexes db))))
(format t "KV:kops:~S~%" (asql-index-key-opclasses (gethash "g_idx" (asql-db-indexes db))))
''',
            with_shim=False,
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["mut"], "T")
        self.assertEqual(kv["rep"], "T")
        self.assertEqual(kv["tmp"], "NIL")
        self.assertEqual(kv["seqp"], "NIL")
        self.assertTrue(kv["idx"].startswith("OK:T:CREATE INDEX:"), kv["idx"])
        self.assertEqual(kv["kcolls"], "NIL")
        self.assertEqual(kv["kops"], "NIL")

    def test_create_sequence_predicates_and_non_pg(self):
        out_pg = _run_lisp(
            '''
(let ((s-perm (asql.sql:make-stmt-create-sequence :name "s1"))
      (s-temp (asql.sql:make-stmt-create-sequence :name "ts1" :temp t))
      (s-pgtemp (asql.sql:make-stmt-create-sequence :name "pg_temp.ts2")))
  (format t "KV:perm_mut:~A~%" (stmt-schema-mutating-p s-perm))
  (format t "KV:perm_rep:~A~%" (tx-replayable-p s-perm))
  (format t "KV:perm_tmp:~A~%" (stmt-declares-temp-p s-perm))
  (format t "KV:temp_tmp:~A~%" (stmt-declares-temp-p s-temp))
  (format t "KV:pgtemp_tmp:~A~%" (stmt-declares-temp-p s-pgtemp)))
''',
            dialect="pg",
        )
        kv = _parse_kv(out_pg)
        self.assertEqual(kv["perm_mut"], "T")
        self.assertEqual(kv["perm_rep"], "T")
        self.assertEqual(kv["perm_tmp"], "NIL")
        self.assertEqual(kv["temp_tmp"], "T")
        self.assertEqual(kv["pgtemp_tmp"], "T")

        out_sq = _run_lisp(
            '''
(capture "sq" (lambda ()
                (exec-statement-1 db (asql.sql:make-stmt-create-sequence :name "s1") nil)))
''',
            dialect="sqlite",
        )
        kv_sq = _parse_kv(out_sq)
        self.assertTrue(kv_sq["sq"].startswith("UNSUPPORTED:"), kv_sq["sq"])

    def test_sequence_end_to_end_with_default_nextval(self):
        out = _run_lisp(
            '''
(flet ((cseq (name &key temp ine opts)
         (exec-statement-1 db
           (asql.sql:make-stmt-create-sequence
            :name name :temp temp :if-not-exists ine :options opts)
           nil)))
  (capture "mk_def" (lambda () (cseq "default_seq" :opts '(:start 100 :increment 10))))
  (capture "mk_ins" (lambda () (cseq "insert_seq")))
  (capture "mk_own" (lambda () (cseq "owned_seq" :opts '(:owned-by "seq_t.id"))))
  (capture "mk_own_none" (lambda () (cseq "owned_none" :opts '(:owned-by :none :minvalue :none :maxvalue :none :cycle nil))))
  (format t "KV:own_val:~S~%" (asql-pg-sequence-owned-by (%find-pg-sequence db "owned_seq")))
  (format t "KV:own_none:~S~%" (asql-pg-sequence-owned-by (%find-pg-sequence db "owned_none")))
  (capture "curr_before" (lambda () (ex "SELECT currval('insert_seq')")))
  (capture "last_before" (lambda () (ex "SELECT lastval()")))
  (capture "n1" (lambda () (ex "SELECT nextval('insert_seq')")))
  (capture "c1" (lambda () (ex "SELECT currval('insert_seq')")))
  (capture "l1" (lambda () (ex "SELECT lastval()")))
  (capture "n2" (lambda () (ex "SELECT nextval('public.insert_seq')")))
  (capture "nq" (lambda () (ex "SELECT nextval(' \\"Insert_Seq\\" ')")))
  (capture "n_null" (lambda () (ex "SELECT nextval(NULL)")))
  (capture "c_null" (lambda () (ex "SELECT currval(NULL)")))
  (capture "n_miss" (lambda () (ex "SELECT nextval('nope_seq')")))
  (capture "n_arity" (lambda () (ex "SELECT nextval('a', 'b')")))

  (ex "CREATE TABLE seq_t (id int DEFAULT nextval('default_seq'), label text)")
  (ex "INSERT INTO seq_t (label) VALUES ('a')")
  (ex "INSERT INTO seq_t VALUES (DEFAULT, 'b')")
  (ex "INSERT INTO seq_t DEFAULT VALUES")
  (capture "rows" (lambda () (ex "SELECT id, label FROM seq_t ORDER BY id")))

  ;; IF NOT EXISTS does not reset sequence or mark schema dirty.
  (setf (asql-db-schema-dirty db) nil)
  (capture "ine" (lambda () (cseq "default_seq" :ine t :opts '(:start 1))))
  (format t "KV:dirty_after_ine:~A~%" (asql-db-schema-dirty db))
  (capture "after_ine" (lambda () (ex "SELECT nextval('default_seq')")))
  ;; Duplicate without IF NOT EXISTS raises 42P07.
  (capture "dup" (lambda () (cseq "default_seq")))
  ;; Duplicate against table raises 42P07.
  (capture "dup_tbl" (lambda () (cseq "seq_t"))))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["mk_def"], "OK:T:CREATE SEQUENCE:NIL")
        self.assertEqual(kv["mk_ins"], "OK:T:CREATE SEQUENCE:NIL")
        self.assertEqual(kv["mk_own"], "OK:T:CREATE SEQUENCE:NIL")
        self.assertEqual(kv["mk_own_none"], "OK:T:CREATE SEQUENCE:NIL")
        self.assertEqual(kv["own_val"], '"seq_t.id"')
        self.assertEqual(kv["own_none"], "NIL")
        self.assertTrue(kv["curr_before"].startswith("ERR:55000:"), kv["curr_before"])
        self.assertTrue(kv["last_before"].startswith("ERR:55000:"), kv["last_before"])
        self.assertEqual(kv["n1"], "OK:NIL:SELECT 1:((1))")
        self.assertEqual(kv["c1"], "OK:NIL:SELECT 1:((1))")
        self.assertEqual(kv["l1"], "OK:NIL:SELECT 1:((1))")
        self.assertEqual(kv["n2"], "OK:NIL:SELECT 1:((2))")
        self.assertEqual(kv["nq"], "OK:NIL:SELECT 1:((3))")
        self.assertEqual(kv["n_null"], "OK:NIL:SELECT 1:((:SQL-NULL))")
        self.assertEqual(kv["c_null"], "OK:NIL:SELECT 1:((:SQL-NULL))")
        self.assertTrue(kv["n_miss"].startswith("ERR:42P01:"), kv["n_miss"])
        self.assertTrue(kv["n_arity"].startswith("ERR:42883:"), kv["n_arity"])
        self.assertEqual(kv["rows"], 'OK:NIL:SELECT 3:((100 "a") (110 "b") (120 :SQL-NULL))')
        self.assertEqual(kv["ine"], "OK:T:CREATE SEQUENCE:NIL")
        self.assertEqual(kv["dirty_after_ine"], "NIL")
        self.assertEqual(kv["after_ine"], "OK:NIL:SELECT 1:((130))")
        self.assertTrue(kv["dup"].startswith("ERR:42P07:"), kv["dup"])
        self.assertTrue(kv["dup_tbl"].startswith("ERR:42P07:"), kv["dup_tbl"])

    def test_sequence_plist_options_cycle_descending_and_validation(self):
        out = _run_lisp(
            '''
(flet ((cseq (name &key temp ine opts)
         (exec-statement-1 db
           (asql.sql:make-stmt-create-sequence
            :name name :temp temp :if-not-exists ine :options opts)
           nil)))
  ;; Ascending CYCLE
  (cseq "cyc_up" :opts '(:minvalue 10 :maxvalue 12 :increment 1 :cycle t))
  (capture "cu1" (lambda () (ex "SELECT nextval('cyc_up')")))
  (capture "cu2" (lambda () (ex "SELECT nextval('cyc_up')")))
  (capture "cu3" (lambda () (ex "SELECT nextval('cyc_up')")))
  (capture "cu4" (lambda () (ex "SELECT nextval('cyc_up')")))

  ;; Ascending NO CYCLE -> 2200H
  (cseq "nocyc_up" :opts '(:minvalue 1 :maxvalue 2 :cycle nil))
  (capture "nu1" (lambda () (ex "SELECT nextval('nocyc_up')")))
  (capture "nu2" (lambda () (ex "SELECT nextval('nocyc_up')")))
  (capture "nu3" (lambda () (ex "SELECT nextval('nocyc_up')")))

  ;; Descending with defaults (max=-1, start=-1) and CYCLE
  (cseq "cyc_dn" :opts '(:increment -1 :minvalue -3 :cycle t))
  (capture "cd1" (lambda () (ex "SELECT nextval('cyc_dn')")))
  (capture "cd2" (lambda () (ex "SELECT nextval('cyc_dn')")))
  (capture "cd3" (lambda () (ex "SELECT nextval('cyc_dn')")))
  (capture "cd4" (lambda () (ex "SELECT nextval('cyc_dn')")))

  ;; Descending NO CYCLE -> 2200H
  (cseq "nocyc_dn" :opts '(:increment -2 :minvalue -3 :maxvalue -1))
  (capture "nd1" (lambda () (ex "SELECT nextval('nocyc_dn')")))
  (capture "nd2" (lambda () (ex "SELECT nextval('nocyc_dn')")))
  (capture "nd3" (lambda () (ex "SELECT nextval('nocyc_dn')")))

  ;; Validation failures
  (capture "inc0" (lambda () (cseq "bad1" :opts '(:increment 0))))
  (capture "minmax" (lambda () (cseq "bad2" :opts '(:minvalue 5 :maxvalue 5))))
  (capture "min_gt_max" (lambda () (cseq "bad3" :opts '(:minvalue 10 :maxvalue 5))))
  (capture "start_lo" (lambda () (cseq "bad4" :opts '(:minvalue 10 :start 5))))
  (capture "start_hi" (lambda () (cseq "bad5" :opts '(:maxvalue 5 :start 6))))
  (capture "cache0" (lambda () (cseq "bad6" :opts '(:cache 0))))
  (capture "as_smallint_hi" (lambda () (cseq "bad7" :opts '(:as "smallint" :maxvalue 40000))))
  (capture "bad_cycle" (lambda () (cseq "bad_c" :opts '(:cycle :yes))))
  (capture "bad_owned" (lambda () (cseq "bad_o" :opts '(:owned-by ""))))
  (capture "dup_opt" (lambda () (cseq "bad8" :opts '(:start 1 :start 2))))
  (capture "dup_cycle" (lambda () (cseq "bad9" :opts '(:cycle t :cycle nil))))
  (capture "odd_plist" (lambda () (cseq "bad_odd" :opts '(:start))))
  (capture "bad_opt_list" (lambda () (cseq "bad10" :opts '(:start 1 . :oops))))
  (capture "cyc_plist"
           (lambda ()
             (let ((c (list :start 1)))
               (setf (cddr c) c)
               (cseq "bad_cyc" :opts c))))
  (capture "unknown_opt" (lambda () (cseq "bad11" :opts '(:bogus 1))))
  (capture "bad_name" (lambda () (cseq "a.b.c")))
  (capture "temp_in_pub" (lambda () (cseq "public.bad12" :temp t)))
  (capture "missing_schema" (lambda () (cseq "no_such_schema.s")))
  (capture "ine_still_validates" (lambda () (cseq "cyc_up" :ine t :opts '(:increment 0)))))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["cu1"], "OK:NIL:SELECT 1:((10))")
        self.assertEqual(kv["cu2"], "OK:NIL:SELECT 1:((11))")
        self.assertEqual(kv["cu3"], "OK:NIL:SELECT 1:((12))")
        self.assertEqual(kv["cu4"], "OK:NIL:SELECT 1:((10))")
        self.assertEqual(kv["nu1"], "OK:NIL:SELECT 1:((1))")
        self.assertEqual(kv["nu2"], "OK:NIL:SELECT 1:((2))")
        self.assertTrue(kv["nu3"].startswith("ERR:2200H:"), kv["nu3"])
        self.assertEqual(kv["cd1"], "OK:NIL:SELECT 1:((-1))")
        self.assertEqual(kv["cd2"], "OK:NIL:SELECT 1:((-2))")
        self.assertEqual(kv["cd3"], "OK:NIL:SELECT 1:((-3))")
        self.assertEqual(kv["cd4"], "OK:NIL:SELECT 1:((-1))")
        self.assertEqual(kv["nd1"], "OK:NIL:SELECT 1:((-1))")
        self.assertEqual(kv["nd2"], "OK:NIL:SELECT 1:((-3))")
        self.assertTrue(kv["nd3"].startswith("ERR:2200H:"), kv["nd3"])
        for k in ("inc0", "minmax", "min_gt_max", "start_lo", "start_hi", "cache0", "as_smallint_hi", "bad_cycle", "bad_owned", "ine_still_validates"):
            self.assertTrue(kv[k].startswith("ERR:22023:"), f"{k}: {kv[k]}")
        for k in ("dup_opt", "dup_cycle", "odd_plist", "bad_opt_list", "cyc_plist", "bad_name"):
            self.assertTrue(kv[k].startswith("ERR:42601:"), f"{k}: {kv[k]}")
        self.assertTrue(kv["unknown_opt"].startswith("UNSUPPORTED:"), kv["unknown_opt"])
        self.assertTrue(kv["temp_in_pub"].startswith("ERR:42P16:"), kv["temp_in_pub"])
        self.assertTrue(kv["missing_schema"].startswith("ERR:3F000:"), kv["missing_schema"])

    def test_sequence_temp_structured_keys_tx_invalidation_and_shared_commit(self):
        out = _run_lisp(
            '''
(flet ((cseq (target name &key temp ine opts)
         (exec-statement-1 target
           (asql.sql:make-stmt-create-sequence
            :name name :temp temp :if-not-exists ine :options opts)
           nil)))
  ;; 1. Structured keys prevent schema.base vs "schema.base" collision.
  (ex "CREATE SCHEMA a")
  (cseq db "a.b" :opts '(:start 10))
  (cseq db "\\"a.b\\"" :opts '(:start 200))
  (capture "key_ab" (lambda () (ex "SELECT nextval('a.b')")))
  (capture "key_qab" (lambda () (ex "SELECT nextval('\\"a.b\\"')")))

  ;; 2. TEMP shadowing
  (ex "CREATE SCHEMA s1")
  (cseq db "s1.sc_seq" :opts '(:start 50))
  (cseq db "sh" :opts '(:start 1))
  (cseq db "sh" :temp t :opts '(:start 100))
  (capture "unqual_tmp" (lambda () (ex "SELECT nextval('sh')")))
  (capture "qual_pub" (lambda () (ex "SELECT nextval('public.sh')")))
  (capture "qual_pgtmp" (lambda () (ex "SELECT nextval('pg_temp.sh')")))
  (capture "qual_s1" (lambda () (ex "SELECT nextval('s1.sc_seq')")))

  ;; 3. Rollback invalidates rolled-back sequence session refs (lastval -> 55000).
  (ex "BEGIN")
  (capture "pre_next" (lambda () (ex "SELECT nextval('public.sh')")))
  (cseq db "tx_seq" :opts '(:start 7))
  (capture "in_tx" (lambda () (ex "SELECT nextval('tx_seq')")))
  (ex "SAVEPOINT sp1")
  (cseq db "sp_seq" :opts '(:start 9))
  (capture "sp_next" (lambda () (ex "SELECT nextval('sp_seq')")))
  (ex "ROLLBACK TO SAVEPOINT sp1")
  (capture "sp_lastval_cleared" (lambda () (ex "SELECT lastval()")))
  (capture "sp_gone1" (lambda () (ex "SELECT nextval('sp_seq')")))
  (capture "sp_surv_curr" (lambda () (ex "SELECT currval('public.sh')")))
  ;; Second rollback to same savepoint proves snapshot was deep-copied.
  (cseq db "sp_seq" :opts '(:start 99))
  (ex "ROLLBACK TO SAVEPOINT sp1")
  (capture "sp_gone2" (lambda () (ex "SELECT nextval('sp_seq')")))
  (ex "ROLLBACK")
  (capture "tx_gone" (lambda () (ex "SELECT nextval('tx_seq')")))
  (capture "after_rb_next" (lambda () (ex "SELECT nextval('public.sh')")))

  ;; Explicit Astra regression: BEGIN; CREATE SEQUENCE s; SELECT nextval('s'); ROLLBACK; SELECT lastval();
  (let ((db2 (open-db ":memory:")))
    (exec-statement-1 db2 (p1 "BEGIN") nil)
    (cseq db2 "rb_s")
    (exec-statement-1 db2 (p1 "SELECT nextval('rb_s')") nil)
    (exec-statement-1 db2 (p1 "ROLLBACK") nil)
    (capture "rb_lastval" (lambda () (exec-statement-1 db2 (p1 "SELECT lastval()") nil))))

  ;; 4. Shared permanent sequence identity reconciliation across COMMIT.
  (let ((s1 (open-db ":memory:"))
        (s2 (open-db ":memory:")))
    (setf (asql-db-shared s1) db
          (asql-db-shared s2) db)
    (exec-statement-1 s1 (p1 "BEGIN") nil)
    (cseq s1 "shared_pub" :opts '(:start 1))
    (capture "s1_in_tx_n1" (lambda () (exec-statement-1 s1 (p1 "SELECT nextval('shared_pub')") nil)))
    (exec-statement-1 s1 (p1 "COMMIT") nil)
    ;; Canonical identity: s1, s2, and db all resolve to the exact same struct.
    (format t "KV:same_id_1:~A~%" (eq (%find-pg-sequence s1 "shared_pub") (%find-pg-sequence db "shared_pub")))
    (format t "KV:same_id_2:~A~%" (eq (%find-pg-sequence s2 "shared_pub") (%find-pg-sequence db "shared_pub")))
    ;; Session 1 currval survived identity reconciliation.
    (capture "s1_curr_after_commit" (lambda () (exec-statement-1 s1 (p1 "SELECT currval('shared_pub')") nil)))
    ;; Session 2 never called nextval -> 55000; nextval continues at 2 (shared counter!).
    (capture "s2_curr_before" (lambda () (exec-statement-1 s2 (p1 "SELECT currval('shared_pub')") nil)))
    (capture "s2_n2" (lambda () (exec-statement-1 s2 (p1 "SELECT nextval('shared_pub')") nil)))
    (capture "s1_n3" (lambda () (exec-statement-1 s1 (p1 "SELECT nextval('shared_pub')") nil)))
    (capture "s1_dup" (lambda () (cseq s1 "shared_pub"))))

  ;; 5. Failed COMMIT on session A removes only A's replayed sequence,
  ;; never discarding session B's sequence committed concurrently.
  ;; Exercises the real `exec-statement-1` COMMIT unwind-protect path.
  (let ((sa (open-db ":memory:"))
        (sb (open-db ":memory:"))
        (orig-replay (symbol-function 'tx-replay-into-shared)))
    (setf (asql-db-shared sa) db
          (asql-db-shared sb) db)
    (exec-statement-1 sa (p1 "BEGIN") nil)
    (setf (asql-db-txlog sa)
          (list (list (asql.sql:make-stmt-create-sequence :name "seq_a_fail" :options '(:start 1)) nil nil)))
    (unwind-protect
         (progn
           (setf (symbol-function 'tx-replay-into-shared)
                 (lambda (sess sh &optional snap)
                   (declare (ignore sess snap))
                   ;; A's replay inserts seq_a_fail into shared.
                   (cseq sh "seq_a_fail" :opts '(:start 1))
                   ;; Concurrently, B commits seq_b_ok (outside A's collector).
                   (let ((*pg-seq-commit-added* nil))
                     (cseq sb "seq_b_ok" :opts '(:start 77)))
                   ;; Now A's replay fails.
                   (error 'sql-runtime-error :code "23503" :message "simulated replay failure")))
           (capture "sa_fail_commit"
                    (lambda () (exec-statement-1 sa (p1 "COMMIT") nil))))
      (setf (symbol-function 'tx-replay-into-shared) orig-replay))
    (format t "KV:a_removed:~A~%" (null (%find-pg-sequence db "seq_a_fail")))
    (format t "KV:b_survived:~A~%" (not (null (%find-pg-sequence db "seq_b_ok"))))
    (capture "b_val" (lambda () (exec-statement-1 sb (p1 "SELECT nextval('seq_b_ok')") nil)))))
'''
        )
        kv = _parse_kv(out)
        self.assertEqual(kv["key_ab"], "OK:NIL:SELECT 1:((10))")
        self.assertEqual(kv["key_qab"], "OK:NIL:SELECT 1:((200))")
        self.assertEqual(kv["unqual_tmp"], "OK:NIL:SELECT 1:((100))")
        self.assertEqual(kv["qual_pub"], "OK:NIL:SELECT 1:((1))")
        self.assertEqual(kv["qual_pgtmp"], "OK:NIL:SELECT 1:((101))")
        self.assertEqual(kv["qual_s1"], "OK:NIL:SELECT 1:((50))")
        self.assertEqual(kv["pre_next"], "OK:NIL:SELECT 1:((2))")
        self.assertEqual(kv["in_tx"], "OK:NIL:SELECT 1:((7))")
        self.assertEqual(kv["sp_next"], "OK:NIL:SELECT 1:((9))")
        self.assertTrue(kv["sp_lastval_cleared"].startswith("ERR:55000:"), kv["sp_lastval_cleared"])
        self.assertTrue(kv["sp_gone1"].startswith("ERR:42P01:"), kv["sp_gone1"])
        self.assertEqual(kv["sp_surv_curr"], "OK:NIL:SELECT 1:((2))")
        self.assertTrue(kv["sp_gone2"].startswith("ERR:42P01:"), kv["sp_gone2"])
        self.assertTrue(kv["tx_gone"].startswith("ERR:42P01:"), kv["tx_gone"])
        self.assertEqual(kv["after_rb_next"], "OK:NIL:SELECT 1:((3))")
        self.assertTrue(kv["rb_lastval"].startswith("ERR:55000:"), kv["rb_lastval"])
        self.assertEqual(kv["s1_in_tx_n1"], "OK:NIL:SELECT 1:((1))")
        self.assertEqual(kv["same_id_1"], "T")
        self.assertEqual(kv["same_id_2"], "T")
        self.assertEqual(kv["s1_curr_after_commit"], "OK:NIL:SELECT 1:((1))")
        self.assertTrue(kv["s2_curr_before"].startswith("ERR:55000:"), kv["s2_curr_before"])
        self.assertEqual(kv["s2_n2"], "OK:NIL:SELECT 1:((2))")
        self.assertEqual(kv["s1_n3"], "OK:NIL:SELECT 1:((3))")
        self.assertTrue(kv["s1_dup"].startswith("ERR:42P07:"), kv["s1_dup"])
        self.assertTrue(kv["sa_fail_commit"].startswith("ERR:23503:"), kv["sa_fail_commit"])
        self.assertEqual(kv["a_removed"], "T")
        self.assertEqual(kv["b_survived"], "T")
        self.assertEqual(kv["b_val"], "OK:NIL:SELECT 1:((77))")

    def test_create_index_key_colls_opclasses_deep_copy_and_s240_matching(self):
        out = _run_lisp(
            r'''
(ex "CREATE TABLE idx_t (a text, b text)")
(ex "CREATE TEMP TABLE tidx_t (a text, b text)")

(flet ((mk-idx (name tbl cols colls ops &key unique ine)
         (let ((s (asql.sql:make-stmt-create-index
                   :name name :table tbl :columns cols
                   :unique unique :if-not-exists ine :key-colls colls)))
           (asql.sql::%test-set-idx-opclasses s ops)
           s)))
  ;; 1. Validation failures (22023), including circular invalid entry.
  (capture "bad_coll_len"
           (lambda () (exec-statement-1 db (mk-idx "i1" "idx_t" '("a" "b") '("C") nil) nil)))
  (capture "bad_op_len"
           (lambda () (exec-statement-1 db (mk-idx "i2" "idx_t" '("a" "b") nil '("text_pattern_ops")) nil)))
  (capture "bad_coll_type"
           (lambda () (exec-statement-1 db (mk-idx "i3" "idx_t" '("a" "b") '(123 nil) nil) nil)))
  (capture "bad_coll_circ_elem"
           (lambda ()
             (let ((circ (list 1)))
               (setf (cdr circ) circ)
               (exec-statement-1 db (mk-idx "i3c" "idx_t" '("a" "b") (list circ nil) nil) nil))))
  (capture "bad_op_empty"
           (lambda () (exec-statement-1 db (mk-idx "i4" "idx_t" '("a" "b") nil '("" nil)) nil)))
  (capture "bad_coll_improper"
           (lambda () (exec-statement-1 db (mk-idx "i5" "idx_t" '("a" "b") '("C" . "x") nil) nil)))
  (capture "bad_op_cycle"
           (lambda ()
             (let ((c (list "text_ops")))
               (setf (cdr c) c)
               (exec-statement-1 db (mk-idx "i6" "idx_t" '("a" "b") nil c) nil))))

  ;; 2. Valid index populates deep-copied :key-colls and :key-opclasses.
  (let* ((s-coll (copy-seq "C"))
         (s-op (copy-seq "text_pattern_ops"))
         (colls (list s-coll nil))
         (ops (list nil s-op))
         (st (mk-idx "i_ok" "idx_t" '("a" "b") colls ops :unique t)))
    (capture "ok_idx" (lambda () (exec-statement-1 db st nil)))
    ;; Mutate both source list spines and string characters in place.
    (setf (char s-coll 0) #\X
          (char s-op 0) #\X
          (car colls) "MUTATED"
          (cadr ops) "MUTATED")
    (let ((ix (gethash "i_ok" (asql-db-indexes db))))
      (format t "KV:stored_colls:~S~%" (asql-index-key-colls ix))
      (format t "KV:stored_ops:~S~%" (asql-index-key-opclasses ix))
      (let ((ek (%pg-index-effective-keys ix (find-table db "idx_t"))))
        (format t "KV:eff_coll0:~A~%" (getf (first ek) :collation))
        (format t "KV:eff_op1:~A~%" (getf (second ek) :opclass)))))

  ;; 3. REINDEX preserves deep-copied :key-colls and :key-opclasses.
  (ex "REINDEX i_ok")
  (let ((ix (gethash "i_ok" (asql-db-indexes db))))
    (format t "KV:reindex_colls:~S~%" (asql-index-key-colls ix))
    (format t "KV:reindex_ops:~S~%" (asql-index-key-opclasses ix)))

  ;; 4. TEMP ALTER TABLE RENAME TO preserves deep-copied :key-colls and :key-opclasses.
  (let ((tst (mk-idx "ti_ok" "tidx_t" '("a" "b") '("NOCASE" nil) '(nil "text_pattern_ops"))))
    (exec-statement-1 db tst nil))
  (ex "ALTER TABLE tidx_t RENAME TO tidx_t2")
  (let ((tix (gethash "ti_ok" (db-temp-indexes db))))
    (format t "KV:tren_tbl:~A~%" (asql-index-table tix))
    (format t "KV:tren_colls:~S~%" (asql-index-key-colls tix))
    (format t "KV:tren_ops:~S~%" (asql-index-key-opclasses tix))))
'''
        )
        kv = _parse_kv(out)
        for k in ("bad_coll_len", "bad_op_len", "bad_coll_type", "bad_coll_circ_elem", "bad_op_empty", "bad_coll_improper", "bad_op_cycle"):
            self.assertTrue(kv[k].startswith("ERR:22023:"), f"{k}: {kv[k]}")
        self.assertEqual(kv["ok_idx"], "OK:T:CREATE INDEX:NIL")
        self.assertEqual(kv["stored_colls"], '("C" NIL)')
        self.assertEqual(kv["stored_ops"], '(NIL "text_pattern_ops")')
        self.assertEqual(kv["eff_coll0"], "C")
        self.assertEqual(kv["eff_op1"], "text_pattern_ops")
        self.assertEqual(kv["reindex_colls"], '("C" NIL)')
        self.assertEqual(kv["reindex_ops"], '(NIL "text_pattern_ops")')
        self.assertEqual(kv["tren_tbl"], "tidx_t2")
        self.assertEqual(kv["tren_colls"], '("NOCASE" NIL)')
        self.assertEqual(kv["tren_ops"], '(NIL "text_pattern_ops")')


if __name__ == "__main__":
    unittest.main()
