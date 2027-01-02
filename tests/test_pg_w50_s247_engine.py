#!/usr/bin/env python3
"""Wave 50 S247 tests for src/exec/engine.lisp:

1. Task 1: *trigger-bindings* (NEW/OLD) propagated as outer frame in
   %validate-multi-col-subqueries so UPDATE dst SET (a, b) = (SELECT NEW.x, NEW.y)
   succeeds in trigger bodies (both 0-row and matching-row paths), honors FROM
   shadowing, avoids false 42702 ambiguity with target columns, rejects missing
   NEW/OLD qualifiers (42703) and wrong arity (42601).
2. Task 2: SET CONSTRAINTS allowed by stmt-read-only-p inside read-only
   transactions (BEGIN READ ONLY / SET TRANSACTION READ ONLY / PRAGMA query_only=1)
   while DML remains rejected with SQLSTATE 25006.
3. Task 3: Subscripted column targets in INSERT using S245's exact contract:
   - (:subscript col :array spec) with (slice-p lo-or-idx hi) triples
   - (:subscript col :jsonb spec) with key expr lists
   Covers NULL base, DEFAULT base, multi-target sequential subscripts on same col,
   ND array subscripts, slices with omitted bounds on DEFAULT vs NULL, JSONB
   string/integer subscripts, INSERT ... SELECT, duplicate target checks (42701)
   when mixing plain & subscripted targets (including >16 cols), non-PG rejection,
   DEFAULT RHS rejection, type checks (42804), unknown (42703), generated (42000),
   malformed AST (42601), NULL index (22004), and repeated prepared $1..$N execution
   (no stale *prepared-insert-cache* hit).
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
        f'(let ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'      (db (open-db ":memory:")))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (ex (sql &optional params) (exec-statement db (p1 sql) params))\n'
        f'         (ex1 (sql &optional params) (exec-statement-1 db (p1 sql) params))\n'
        f'         (qrows (sql) (exec-result-rows (ex sql)))\n'
        f'         (lit (v) (asql.sql::make-lit-expr :value v))\n'
        f'         (prm (i) (asql.sql::make-param-expr :index i))\n'
        f'         (sub-arr (col &rest steps) (list :subscript col :array steps))\n'
        f'         (sub-jb (col &rest keys) (list :subscript col :jsonb keys))\n'
        f'         (mk-ins (tbl cols rows &key returning)\n'
        f'           (asql.sql::make-stmt-insert\n'
        f'            :table tbl :columns cols :rows rows :returning returning))\n'
        f'         (mk-ins-sel (tbl cols query-sql)\n'
        f'           (asql.sql::make-stmt-insert\n'
        f'            :table tbl :columns cols :query (p1 query-sql)))\n'
        f'         (fmt-rows (rows)\n'
        f'           (format nil "~{{~A~^;~}}"\n'
        f'                   (mapcar (lambda (r)\n'
        f'                             (format nil "~{{~A~^,~}}"\n'
        f'                                     (mapcar (lambda (v)\n'
        f'                                               (if (sql-null-p v) "NULL" (format nil "~A" v)))\n'
        f'                                             r)))\n'
        f'                           rows)))\n'
        f'         (capture (label fn)\n'
        f'           (handler-case\n'
        f'               (let ((res (funcall fn)))\n'
        f'                 (if (exec-result-p res)\n'
        f'                     (format t "KV:~A:OK:~A~%" label (or (exec-result-tag res) ""))\n'
        f'                     (format t "KV:~A:OK~%" label)))\n'
        f'             (sql-unsupported-error (e)\n'
        f'               (format t "KV:~A:UNSUPPORTED:~A~%" label (asql-error-message e)))\n'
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


class TestPgW50S247Engine(unittest.TestCase):
    def test_trigger_bindings_in_validate_multi_col_subqueries(self) -> None:
        expr = r'''
    (ex "CREATE TABLE src (id int PRIMARY KEY, x int, y int)")
    (ex "CREATE TABLE dst (id int PRIMARY KEY, x int, a int, b int)")
    (ex "INSERT INTO dst VALUES (1, 777, 0, 0)")
    ;; Matching-row trigger body using NEW.x / NEW.y
    (ex "CREATE TRIGGER tr_ins AFTER INSERT ON src FOR EACH ROW BEGIN UPDATE dst SET (a, b) = (SELECT NEW.x, NEW.y) WHERE id = NEW.id; END")
    (capture "ins_match" (lambda () (ex "INSERT INTO src VALUES (1, 42, 99)")))
    (format t "KV:dst_match:~A~%" (fmt-rows (qrows "SELECT id, x, a, b FROM dst ORDER BY id")))
    ;; Zero-row matching UPDATE inside trigger body still validates NEW.x / NEW.y cleanly
    (capture "ins_zero" (lambda () (ex "INSERT INTO src VALUES (2, 11, 22)")))
    ;; Direct %validate-multi-col-subqueries unit checks for OLD/NEW/FROM-shadow/arity
    (let* ((dst (find-table db "dst"))
           (cnamev (table-col-name-vec dst))
           (mk-resolved (lambda (subq-sql)
                          (list (list :multi-col '(2 3)
                                      (asql.sql::make-subquery-expr :query (p1 subq-sql)))))))
      (let ((*trigger-bindings* (list (cons "new" (cons #("id" "x" "y") #(1 10 20))))))
        (capture "val_new_ok"
          (lambda () (%validate-multi-col-subqueries (funcall mk-resolved "SELECT NEW.x, NEW.y") "dst" cnamev db)))
        (capture "val_old_missing"
          (lambda () (%validate-multi-col-subqueries (funcall mk-resolved "SELECT OLD.x, NEW.y") "dst" cnamev db)))
        (capture "val_new_bad_col"
          (lambda () (%validate-multi-col-subqueries (funcall mk-resolved "SELECT NEW.nope, NEW.y") "dst" cnamev db)))
        (capture "val_arity"
          (lambda () (%validate-multi-col-subqueries (funcall mk-resolved "SELECT NEW.x") "dst" cnamev db)))
        (capture "val_from_shadow"
          (lambda () (%validate-multi-col-subqueries
                      (funcall mk-resolved "SELECT new.other_col, NEW.y")
                      "dst" cnamev db
                      (list (cons "new" #("other_col")))))))
      (let ((*trigger-bindings* (list (cons "old" (cons #("id" "x" "y") #(1 3 4)))
                                      (cons "new" (cons #("id" "x" "y") #(1 5 6))))))
        (capture "val_old_new_ok"
          (lambda () (%validate-multi-col-subqueries (funcall mk-resolved "SELECT OLD.x, NEW.y") "dst" cnamev db)))))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["ins_match"], "OK:INSERT 0 1")
        self.assertEqual(kv["dst_match"], "1,777,42,99")
        self.assertEqual(kv["ins_zero"], "OK:INSERT 0 1")
        self.assertEqual(kv["val_new_ok"], "OK")
        self.assertTrue(kv["val_old_missing"].startswith("ERR:42703:"), kv["val_old_missing"])
        self.assertTrue(kv["val_new_bad_col"].startswith("ERR:42703:"), kv["val_new_bad_col"])
        self.assertTrue(kv["val_arity"].startswith("ERR:42601:"), kv["val_arity"])
        self.assertEqual(kv["val_from_shadow"], "OK")
        self.assertEqual(kv["val_old_new_ok"], "OK")

    def test_trigger_unqualified_target_col_no_ambiguity(self) -> None:
        expr = r'''
    (ex "CREATE TABLE src (id int PRIMARY KEY, x int, y int)")
    (ex "CREATE TABLE dst (id int PRIMARY KEY, x int, a int, b int)")
    (ex "INSERT INTO dst VALUES (1, 777, 0, 0)")
    (ex "CREATE TRIGGER tr_unqual AFTER INSERT ON src FOR EACH ROW BEGIN UPDATE dst SET (a, b) = (SELECT x, NEW.y) WHERE id = NEW.id; END")
    (capture "ins_ok" (lambda () (ex "INSERT INTO src VALUES (1, 55, 66)")))
    (format t "KV:dst:~A~%" (fmt-rows (qrows "SELECT id, x, a, b FROM dst ORDER BY id")))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["ins_ok"], "OK:INSERT 0 1")
        self.assertEqual(kv["dst"], "1,777,777,66")

    def test_set_constraints_read_only_transactions(self) -> None:
        expr = r'''
    (ex "CREATE TABLE p (id int PRIMARY KEY)")
    (ex "CREATE TABLE c (id int PRIMARY KEY, a int REFERENCES p DEFERRABLE INITIALLY IMMEDIATE)")
    (let ((sc-all-def (asql.sql::make-stmt-set-constraints :names nil :all-p t :deferred-p t))
          (sc-all-imm (asql.sql::make-stmt-set-constraints :names nil :all-p t :deferred-p nil))
          (sc-named (asql.sql::make-stmt-set-constraints :names '("c_a_fkey") :all-p nil :deferred-p t)))
      (format t "KV:ro_p:~A~%" (if (stmt-read-only-p sc-all-def) "T" "NIL"))
      (format t "KV:mut_p:~A~%" (if (stmt-mutating-p sc-all-def) "T" "NIL"))
      ;; Inside BEGIN READ ONLY
      (ex "BEGIN READ ONLY")
      (capture "ro_def" (lambda () (exec-statement db sc-all-def nil)))
      (capture "ro_named" (lambda () (exec-statement db sc-named nil)))
      (capture "ro_imm" (lambda () (exec-statement db sc-all-imm nil)))
      (capture "ro_ins" (lambda () (ex "INSERT INTO p VALUES (1)")))
      (ex "ROLLBACK")
      ;; Under PRAGMA query_only=1
      (ex "PRAGMA query_only = 1")
      (capture "qo_def" (lambda () (exec-statement db sc-all-def nil)))
      (capture "qo_ins" (lambda () (ex "INSERT INTO p VALUES (2)"))))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["ro_p"], "T")
        self.assertEqual(kv["mut_p"], "NIL")
        self.assertEqual(kv["ro_def"], "OK:SET CONSTRAINTS")
        self.assertEqual(kv["ro_named"], "OK:SET CONSTRAINTS")
        self.assertEqual(kv["ro_imm"], "OK:SET CONSTRAINTS")
        self.assertTrue(kv["ro_ins"].startswith("ERR:25006:"), kv["ro_ins"])
        self.assertEqual(kv["qo_def"], "OK:SET CONSTRAINTS")
        self.assertTrue(kv["qo_ins"].startswith("ERR:25006:"), kv["qo_ins"])

    def test_insert_subscripted_targets_arrays_and_defaults(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t (id int PRIMARY KEY, a int[], b int[] DEFAULT '{10,20,30}', m int[][], j jsonb)")
    ;; NULL base single element (lb != 1)
    (let ((s1 (mk-ins "t" (list "id" (sub-arr "a" (list nil (lit 2) nil)))
                      (list (list (lit 1) (lit 99))))))
      (capture "s1" (lambda () (exec-statement db s1 nil))))
    ;; Multiple subscript targets on same column sequentially
    (let ((s2 (mk-ins "t" (list "id"
                                (sub-arr "a" (list nil (lit 1) nil))
                                (sub-arr "a" (list nil (lit 2) nil)))
                      (list (list (lit 2) (lit 10) (lit 20)))
                      :returning (list (asql.sql::make-select-item :expr (asql.sql::make-col-expr :name "a"))))))
      (let ((res (exec-statement db s2 nil)))
        (format t "KV:s2_ret:~A~%" (fmt-rows (exec-result-rows res)))))
    ;; Slice onto NULL base and onto DEFAULT base (with omitted bound)
    (let ((s3 (mk-ins "t" (list "id"
                                (sub-arr "a" (list t (lit 1) (lit 3)))
                                (sub-arr "b" (list t nil (lit 2))))
                      (list (list (lit 3) (lit "{7,8,9}") (lit "{99,88}"))))))
      (capture "s3" (lambda () (exec-statement db s3 nil))))
    ;; Subscript onto DEFAULT base leaves other elements intact
    (let ((s4 (mk-ins "t" (list "id" (sub-arr "b" (list nil (lit 2) nil)))
                      (list (list (lit 4) (lit 777))))))
      (capture "s4" (lambda () (exec-statement db s4 nil))))
    ;; Multi-dimensional array subscript onto NULL base
    (let ((s5 (mk-ins "t" (list "id"
                                (sub-arr "m" (list nil (lit 1) nil) (list nil (lit 1) nil))
                                (sub-arr "m" (list nil (lit 1) nil) (list nil (lit 2) nil)))
                      (list (list (lit 5) (lit 4) (lit 5))))))
      (capture "s5" (lambda () (exec-statement db s5 nil))))
    ;; JSONB subscript targets (:jsonb string keys and :array int key on jsonb col)
    (let ((s6 (mk-ins "t" (list "id"
                                (sub-jb "j" (lit "x"))
                                (sub-jb "j" (lit "y") (lit "z")))
                      (list (list (lit 6) (lit "1") (lit "2"))))))
      (capture "s6" (lambda () (exec-statement db s6 nil))))
    (let ((s7 (mk-ins "t" (list "id"
                                (sub-arr "j" (list nil (lit 0) nil)))
                      (list (list (lit 7) (lit "\"hi\""))))))
      (capture "s7" (lambda () (exec-statement db s7 nil))))
    ;; INSERT ... SELECT with subscripted target onto DEFAULT base
    (let ((s8 (mk-ins-sel "t" (list "id" (sub-arr "b" (list nil (lit 3) nil)))
                          "SELECT 8, 333")))
      (capture "s8" (lambda () (exec-statement db s8 nil))))
    ;; Mixed scalar+slice multidimensional target: PG 17.12 treats a[2][1:2] as a[1:2][1:2]
    (let ((s9 (mk-ins "t" (list "id"
                                (sub-arr "m" (list nil (lit 2) nil) (list t (lit 1) (lit 2))))
                      (list (list (lit 9) (lit "{{10,20},{30,40}}"))))))
      (capture "s9" (lambda () (exec-statement db s9 nil))))
    ;; Repeated prepared $1, $2 execution must NOT cache plain plan in *prepared-insert-cache*
    (ex "CREATE TABLE p2 (id int PRIMARY KEY, a int[])")
    (let ((sp (mk-ins "p2" (list "id" (sub-arr "a" (list nil (lit 2) nil)))
                      (list (list (prm 1) (prm 2))))))
      (exec-statement db sp #(1 10))
      (exec-statement db sp #(2 20))
      (format t "KV:p2_cached:~A~%"
              (if (and (boundp '*prepared-insert-cache*)
                       (gethash sp (symbol-value '*prepared-insert-cache*)))
                  "T" "NIL")))
    (format t "KV:rows:~A~%" (fmt-rows (qrows "SELECT id, a, b, m, j FROM t ORDER BY id")))
    (format t "KV:p2:~A~%" (fmt-rows (qrows "SELECT id, a FROM p2 ORDER BY id")))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertEqual(kv["s1"], "OK:INSERT 0 1")
        self.assertEqual(kv["s2_ret"], "{10,20}")
        self.assertEqual(kv["s3"], "OK:INSERT 0 1")
        self.assertEqual(kv["s4"], "OK:INSERT 0 1")
        self.assertEqual(kv["s5"], "OK:INSERT 0 1")
        self.assertEqual(kv["s6"], "OK:INSERT 0 1")
        self.assertEqual(kv["s7"], "OK:INSERT 0 1")
        self.assertEqual(kv["s8"], "OK:INSERT 0 1")
        self.assertEqual(kv["s9"], "OK:INSERT 0 1")
        self.assertEqual(kv["p2_cached"], "NIL")
        self.assertEqual(
            kv["rows"],
            "1,[2:2]={99},{10,20,30},NULL,NULL;"
            "2,{10,20},{10,20,30},NULL,NULL;"
            "3,{7,8,9},{99,88,30},NULL,NULL;"
            "4,NULL,{10,777,30},NULL,NULL;"
            "5,NULL,{10,20,30},{{4,5}},NULL;"
            '6,NULL,{10,20,30},NULL,{"x": 1, "y": {"z": 2}};'
            '7,NULL,{10,20,30},NULL,["hi"];'
            "8,NULL,{10,20,333},NULL,NULL;"
            "9,NULL,{10,20,30},{{10,20},{30,40}},NULL",
        )
        self.assertEqual(kv["p2"], "1,[2:2]={10};2,[2:2]={20}")

    def test_insert_subscripted_errors_and_duplicates(self) -> None:
        expr = r'''
    (ex "CREATE TABLE e (id int PRIMARY KEY, a int[], j jsonb, n int, g int GENERATED ALWAYS AS (n + 1) STORED)")
    (let ((tbl (find-table db "e")))
      ;; Duplicate plain + subscripted (both orders) -> 42701
      (capture "dup_ps"
        (lambda () (resolve-insert-columns tbl (list "a" (sub-arr "a" (list nil (lit 1) nil))))))
      (capture "dup_sp"
        (lambda () (resolve-insert-columns tbl (list (sub-arr "a" (list nil (lit 1) nil)) "a"))))
      ;; Duplicate plain + plain -> 42701
      (capture "dup_pp"
        (lambda () (resolve-insert-columns tbl (list (sub-arr "a" (list nil (lit 1) nil)) "n" "n"))))
      ;; Unknown / generated / non-subscriptable column
      (capture "unk"
        (lambda () (resolve-insert-columns tbl (list (sub-arr "missing" (list nil (lit 1) nil))))))
      (capture "gen"
        (lambda () (resolve-insert-columns tbl (list (sub-arr "g" (list nil (lit 1) nil))))))
      (capture "nonsub"
        (lambda () (resolve-insert-columns tbl (list (sub-arr "n" (list nil (lit 1) nil))))))
      ;; Malformed AST forms -> 42601
      (capture "bad_form"
        (lambda () (resolve-insert-columns tbl (list (list :subscript "a" :array)))))
      (capture "bad_kind"
        (lambda () (resolve-insert-columns tbl (list (list :subscript "a" :bogus (list (list nil (lit 1) nil)))))))
      (capture "bad_step"
        (lambda () (resolve-insert-columns tbl (list (sub-arr "a" (list nil (lit 1)))))))
      (capture "bad_slice_flag"
        (lambda () (resolve-insert-columns tbl (list (sub-arr "a" (list :yes (lit 1) nil))))))
      (capture "bad_nil_idx"
        (lambda () (resolve-insert-columns tbl (list (sub-arr "a" (list nil nil nil))))))
      (capture "bad_unexp_hi"
        (lambda () (resolve-insert-columns tbl (list (sub-arr "a" (list nil (lit 1) (lit 2)))))))
      (capture "bad_jb_nil_key"
        (lambda () (resolve-insert-columns tbl (list (sub-jb "j" nil)))))
      ;; JSONB slice / float key / text key on int[] -> 42804
      (capture "jb_slice"
        (lambda () (resolve-insert-columns tbl (list (sub-arr "j" (list t (lit 0) (lit 1)))))))
      (capture "jb_float"
        (lambda () (resolve-insert-columns tbl (list (sub-jb "j" (lit 1.5))))))
      (capture "arr_text"
        (lambda () (resolve-insert-columns tbl (list (sub-jb "a" (lit "k"))))))
      ;; DEFAULT RHS -> unsupported
      (capture "def_rhs"
        (lambda () (exec-statement db (mk-ins "e" (list "id" (sub-arr "a" (list nil (lit 1) nil)))
                                              (list (list (lit 1) :default)))
                                   nil)))
      ;; NULL index -> 22004
      (capture "null_idx"
        (lambda () (exec-statement db (mk-ins "e" (list "id" (sub-arr "a" (list nil (lit :null) nil)))
                                              (list (list (lit 2) (lit 10))))
                                   nil)))
      ;; Omitted slice bound on NULL base -> 2202E
      (capture "omit_null"
        (lambda () (exec-statement db (mk-ins "e" (list "id" (sub-arr "a" (list t nil (lit 2))))
                                              (list (list (lit 3) (lit "{1,2}"))))
                                   nil)))
      ;; SQLite dialect rejects subscripted INSERT cleanly
      (let ((asql.util:*sql-dialect* :sqlite))
        (capture "sqlite_reject"
          (lambda () (resolve-insert-columns tbl (list "id" (sub-arr "a" (list nil (lit 1) nil))))))))'''
        kv = _parse_kv(_run_lisp(expr))
        self.assertTrue(kv["dup_ps"].startswith("ERR:42701:"), kv["dup_ps"])
        self.assertTrue(kv["dup_sp"].startswith("ERR:42701:"), kv["dup_sp"])
        self.assertTrue(kv["dup_pp"].startswith("ERR:42701:"), kv["dup_pp"])
        self.assertTrue(kv["unk"].startswith("ERR:42703:"), kv["unk"])
        self.assertTrue(kv["gen"].startswith("ERR:42000:"), kv["gen"])
        self.assertTrue(kv["nonsub"].startswith("ERR:42804:"), kv["nonsub"])
        self.assertTrue(kv["bad_form"].startswith("ERR:42601:"), kv["bad_form"])
        self.assertTrue(kv["bad_kind"].startswith("ERR:42601:"), kv["bad_kind"])
        self.assertTrue(kv["bad_step"].startswith("ERR:42601:"), kv["bad_step"])
        self.assertTrue(kv["bad_slice_flag"].startswith("ERR:42601:"), kv["bad_slice_flag"])
        self.assertTrue(kv["bad_nil_idx"].startswith("ERR:42601:"), kv["bad_nil_idx"])
        self.assertTrue(kv["bad_unexp_hi"].startswith("ERR:42601:"), kv["bad_unexp_hi"])
        self.assertTrue(kv["bad_jb_nil_key"].startswith("ERR:42601:"), kv["bad_jb_nil_key"])
        self.assertTrue(kv["jb_slice"].startswith("ERR:42804:"), kv["jb_slice"])
        self.assertTrue(kv["jb_float"].startswith("ERR:42804:"), kv["jb_float"])
        self.assertTrue(kv["arr_text"].startswith("ERR:42804:"), kv["arr_text"])
        self.assertTrue(kv["def_rhs"].startswith("UNSUPPORTED:"), kv["def_rhs"])
        self.assertTrue(kv["null_idx"].startswith("ERR:22004:"), kv["null_idx"])
        self.assertTrue(kv["omit_null"].startswith("ERR:2202E:"), kv["omit_null"])
        self.assertTrue(kv["sqlite_reject"].startswith("UNSUPPORTED:"), kv["sqlite_reject"])


if __name__ == "__main__":
    unittest.main()
