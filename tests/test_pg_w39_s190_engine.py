"""Wave 39 Slice S190: Declarative partition DML routing on INSERT.

Covers:
1. RANGE partitioning INSERT routing (half-open [from, to), multi-row INSERT,
   DEFAULT partition fallback, no-match -> SQLSTATE 23514, atomic statement).
2. LIST partitioning INSERT routing (including NULL key, DEFAULT, no-match -> 23514).
3. HASH partitioning INSERT routing (routes to matching leaf, parent stays empty).
4. Multi-level sub-partition routing to leaf partition (and 23514 when sub-level
   has no matching leaf).
5. Attached partition with reordered columns maps values by column name.
6. INSERT ... RETURNING on partitioned tables.
7. Leaf constraint error (UNIQUE) rolls back all touched leaves atomically.
8. Non-partitioned tables and SQLite dialect stay on the existing fast path
   (%pg-partition-insert-p returns NIL).
"""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = "/fast/tmp/arterial-c56/arterial"


def _find_arterial() -> str:
    bin_path = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial")
    if not bin_path and os.path.exists(DEFAULT_ARTERIAL):
        bin_path = DEFAULT_ARTERIAL
    if not bin_path:
        raise unittest.SkipTest("ARTERIAL_BIN not set and arterial not on PATH")
    return bin_path


def _run_lisp(body: str, dialect: str = "pg") -> str:
    arterial = _find_arterial()
    load_lisp = str(REPO_ROOT / "load.lisp")
    escaped_load = load_lisp.replace("\\", "\\\\").replace('"', '\\"')
    script = f'(load "{escaped_load}" :verbose nil :print nil)\n{body}\n'
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(script)
        script_path = tf.name
    try:
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        env["ASQL_DIALECT"] = dialect
        proc = subprocess.run(
            [arterial, "run", script_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
            )
        return proc.stdout
    finally:
        try:
            os.unlink(script_path)
        except OSError:
            pass


def _parse_kv_lines(out: str) -> dict[str, str]:
    res: dict[str, str] = {}
    for line in out.splitlines():
        if line.startswith("KV\t"):
            _, key, val = line.split("\t", 2)
            res[key] = val
    return res


class TestPgW39S190PartitionInsertRouting(unittest.TestCase):
    def test_range_list_hash_routing_and_23514(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :postgres)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-err (sql)
             (handler-case
                 (progn (execute-sql db sql) "OK")
               (sql-runtime-error (e)
                 (asql.util:asql-error-code e))))
           (rows (sql) (exec-result-rows (execute-sql db sql)))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    ;; --- RANGE ---
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE rng (id int, label text)") :range '("id"))
    (exec-pg-create-partition-of
     db "rng_p1" "rng" (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (exec-pg-create-partition-of
     db "rng_p2" "rng" (make-asql-partition-bound :kind :range :from '(10) :to '(20)))
    (q "INSERT INTO rng VALUES (0, 'zero'), (9, 'nine'), (10, 'ten'), (19, 'nineteen')")
    (kv "rng_parent" (rows "SELECT id, label FROM rng ORDER BY id"))
    (kv "rng_p1" (rows "SELECT id, label FROM rng_p1 ORDER BY id"))
    (kv "rng_p2" (rows "SELECT id, label FROM rng_p2 ORDER BY id"))
    ;; No partition matches -> 23514, and multi-row INSERT is atomic (5 untouched)
    (kv "rng_miss_err" (q-err "INSERT INTO rng VALUES (5, 'five'), (20, 'twenty')"))
    (kv "rng_p1_after_miss" (rows "SELECT id, label FROM rng_p1 ORDER BY id"))
    ;; RETURNING works on partitioned INSERT
    (let ((r (q "INSERT INTO rng (id, label) VALUES (15, 'fifteen') RETURNING id, label")))
      (kv "rng_ret_tag" (exec-result-tag r))
      (kv "rng_ret_rows" (exec-result-rows r)))
    ;; Add DEFAULT partition and route unmatched row there
    (exec-pg-create-partition-of
     db "rng_def" "rng" (make-asql-partition-bound :kind :default))
    (q "INSERT INTO rng VALUES (99, 'other')")
    (kv "rng_def" (rows "SELECT id, label FROM rng_def ORDER BY id"))

    ;; --- LIST (including NULL) ---
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE lst (region text, val int)") :list '("region"))
    (exec-pg-create-partition-of
     db "lst_east" "lst" (make-asql-partition-bound :kind :values :values '("east" "ne")))
    (exec-pg-create-partition-of
     db "lst_null" "lst" (make-asql-partition-bound :kind :values :values (list +sql-null+)))
    (q "INSERT INTO lst VALUES ('east', 1), ('ne', 2), (NULL, 3)")
    (kv "lst_parent" (rows "SELECT region, val FROM lst ORDER BY val"))
    (kv "lst_east" (rows "SELECT region, val FROM lst_east ORDER BY val"))
    (kv "lst_null" (rows "SELECT region, val FROM lst_null ORDER BY val"))
    (kv "lst_miss_err" (q-err "INSERT INTO lst VALUES ('west', 4)"))

    ;; --- HASH ---
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE hsh (k int, v text)") :hash '("k"))
    (exec-pg-create-partition-of
     db "hsh_0" "hsh" (make-asql-partition-bound :kind :hash :modulus 2 :remainder 0))
    (exec-pg-create-partition-of
     db "hsh_1" "hsh" (make-asql-partition-bound :kind :hash :modulus 2 :remainder 1))
    (q "INSERT INTO hsh VALUES (1, 'a'), (2, 'b'), (3, 'c'), (4, 'd')")
    (kv "hsh_parent" (rows "SELECT k FROM hsh"))
    (let* ((r0 (rows "SELECT k FROM hsh_0 ORDER BY k"))
           (r1 (rows "SELECT k FROM hsh_1 ORDER BY k"))
           (total (+ (length r0) (length r1)))
           (all-match
             (and (every (lambda (r)
                           (string= (find-partition-for-row db "hsh" (list (car r))) "hsh_0"))
                         r0)
                  (every (lambda (r)
                           (string= (find-partition-for-row db "hsh" (list (car r))) "hsh_1"))
                         r1))))
      (kv "hsh_total" total)
      (kv "hsh_match" all-match))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["rng_parent"], "NIL")
        self.assertEqual(kv["rng_p1"], '((0 "zero") (9 "nine"))')
        self.assertEqual(kv["rng_p2"], '((10 "ten") (19 "nineteen"))')
        self.assertEqual(kv["rng_miss_err"], '"23514"')
        self.assertEqual(kv["rng_p1_after_miss"], '((0 "zero") (9 "nine"))')
        self.assertEqual(kv["rng_ret_tag"], '"INSERT 0 1"')
        self.assertEqual(kv["rng_ret_rows"], '((15 "fifteen"))')
        self.assertEqual(kv["rng_def"], '((99 "other"))')
        self.assertEqual(kv["lst_parent"], "NIL")
        self.assertEqual(kv["lst_east"], '(("east" 1) ("ne" 2))')
        self.assertEqual(kv["lst_null"], "((:SQL-NULL 3))")
        self.assertEqual(kv["lst_miss_err"], '"23514"')
        self.assertEqual(kv["hsh_parent"], "NIL")
        self.assertEqual(kv["hsh_total"], "4")
        self.assertEqual(kv["hsh_match"], "T")

    def test_subpartition_leaf_routing_and_reordered_attach(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :postgres)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-err (sql)
             (handler-case
                 (progn (execute-sql db sql) "OK")
               (sql-runtime-error (e)
                 (asql.util:asql-error-code e))))
           (rows (sql) (exec-result-rows (execute-sql db sql)))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    ;; 2-level sub-partitioning: top RANGE(a) -> mid LIST(b) -> leaf
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE top (a int, b text)") :range '("a"))
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE mid (a int, b text)") :list '("b"))
    (exec-pg-attach-partition
     db "top" "mid" (make-asql-partition-bound :kind :range :from '(0) :to '(100)))
    (exec-pg-create-partition-of
     db "leaf_x" "mid" (make-asql-partition-bound :kind :values :values '("x")))
    (q "INSERT INTO top VALUES (42, 'x')")
    (kv "top_rows" (rows "SELECT a, b FROM top"))
    (kv "mid_rows" (rows "SELECT a, b FROM mid"))
    (kv "leaf_x_rows" (rows "SELECT a, b FROM leaf_x"))
    (kv "sub_miss_err" (q-err "INSERT INTO top VALUES (42, 'y')"))

    ;; ATTACH PARTITION with reordered columns maps by column name
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE reord (id int, name text)") :range '("id"))
    (q "CREATE TABLE reord_p1 (name text, id int)")
    (exec-pg-attach-partition
     db "reord" "reord_p1" (make-asql-partition-bound :kind :range :from '(1) :to '(10)))
    (q "INSERT INTO reord (id, name) VALUES (5, 'alice')")
    (kv "reord_p1" (rows "SELECT id, name FROM reord_p1"))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["top_rows"], "NIL")
        self.assertEqual(kv["mid_rows"], "NIL")
        self.assertEqual(kv["leaf_x_rows"], '((42 "x"))')
        self.assertEqual(kv["sub_miss_err"], '"23514"')
        self.assertEqual(kv["reord_p1"], '((5 "alice"))')

    def test_leaf_constraint_rollback_and_non_partitioned_fast_path(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :postgres)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-err (sql)
             (handler-case
                 (progn (execute-sql db sql) "OK")
               (sql-runtime-error (e)
                 (asql.util:asql-error-code e))))
           (rows (sql) (exec-result-rows (execute-sql db sql)))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    ;; Non-partitioned table stays off partition routing
    (q "CREATE TABLE plain (id int PRIMARY KEY, v text)")
    (let ((ins-plain (asql.sql:parse-sql "INSERT INTO plain VALUES (1, 'ok')")))
      (kv "plain_part_p" (%pg-partition-insert-p db ins-plain)))
    (q "INSERT INTO plain VALUES (1, 'ok')")
    (kv "plain_rows" (rows "SELECT id, v FROM plain"))

    ;; Leaf UNIQUE violation rolls back earlier rows in the same multi-row INSERT
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE uq_p (id int, v text)") :range '("id"))
    (q "CREATE TABLE uq_p1 (id int PRIMARY KEY, v text)")
    (q "CREATE TABLE uq_p2 (id int PRIMARY KEY, v text)")
    (exec-pg-attach-partition
     db "uq_p" "uq_p1" (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (exec-pg-attach-partition
     db "uq_p" "uq_p2" (make-asql-partition-bound :kind :range :from '(10) :to '(20)))
    (q "INSERT INTO uq_p VALUES (10, 'existing')")
    (kv "uq_err" (q-err "INSERT INTO uq_p VALUES (1, 'new'), (10, 'dup')"))
    (kv "uq_p1_after" (rows "SELECT id, v FROM uq_p1"))
    (kv "uq_p2_after" (rows "SELECT id, v FROM uq_p2"))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["plain_part_p"], "NIL")
        self.assertEqual(kv["plain_rows"], '((1 "ok"))')
        self.assertEqual(kv["uq_err"], '"23505"')
        self.assertEqual(kv["uq_p1_after"], "NIL")
        self.assertEqual(kv["uq_p2_after"], '((10 "existing"))')

    def test_sqlite_dialect_skips_partition_routing(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :sqlite)
       (db (open-db ":memory:")))
  (execute-sql db "CREATE TABLE s (id int, v text)")
  (let ((stmt (asql.sql:parse-sql "INSERT INTO s VALUES (1, 'a')")))
    (format t "KV~Csqlite_part_p~C~S~%" #\Tab #\Tab (%pg-partition-insert-p db stmt)))
  (execute-sql db "INSERT INTO s VALUES (1, 'a')")
  (format t "KV~Csqlite_rows~C~S~%" #\Tab #\Tab
          (exec-result-rows (execute-sql db "SELECT id, v FROM s"))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="sqlite"))
        self.assertEqual(kv["sqlite_part_p"], "NIL")
        self.assertEqual(kv["sqlite_rows"], '((1 "a"))')

    def test_reordered_subpartition_returning_rollback_and_trigger_guard(self) -> None:
        body = r'''(in-package #:asql.exec)
(let* ((asql.util:*sql-dialect* :postgres)
       (db (open-db ":memory:")))
  (labels ((q (sql) (execute-sql db sql))
           (q-err (sql)
             (handler-case
                 (progn (execute-sql db sql) "OK")
               (sql-runtime-error (e)
                 (asql.util:asql-error-code e))))
           (rows (sql) (exec-result-rows (execute-sql db sql)))
           (kv (k v) (format t "KV~C~A~C~S~%" #\Tab k #\Tab v)))
    ;; 1. Reordered intermediate sub-partition table routes on mid's own layout
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE rtop (a int, b text)") :range '("a"))
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE rmid (b text, a int)") :list '("b"))
    (exec-pg-attach-partition
     db "rtop" "rmid" (make-asql-partition-bound :kind :range :from '(0) :to '(100)))
    (q "CREATE TABLE rleaf_x (a int, b text)")
    (exec-pg-attach-partition
     db "rmid" "rleaf_x" (make-asql-partition-bound :kind :values :values '("x")))
    (q "INSERT INTO rtop VALUES (42, 'x')")
    (kv "rleaf_x" (rows "SELECT a, b FROM rleaf_x"))

    ;; 2. RETURNING error rolls back all touched leaf partitions (independent copy)
    (exec-pg-create-partitioned-table
     db (asql.sql:parse-sql "CREATE TABLE retp (id int, label text)") :range '("id"))
    (exec-pg-create-partition-of
     db "retp_1" "retp" (make-asql-partition-bound :kind :range :from '(0) :to '(10)))
    (exec-pg-create-partition-of
     db "retp_2" "retp" (make-asql-partition-bound :kind :range :from '(10) :to '(20)))
    (q "INSERT INTO retp VALUES (1, 'seed1'), (11, 'seed2')")
    (kv "retp_err" (q-err "INSERT INTO retp VALUES (2, 'bad1'), (12, 'bad2') RETURNING 1 / 0"))
    (kv "retp_1_after" (rows "SELECT id, label FROM retp_1 ORDER BY id"))
    (kv "retp_2_after" (rows "SELECT id, label FROM retp_2 ORDER BY id"))
    ;; Also ensure unique-cache / append still works cleanly after rollback
    (q "INSERT INTO retp VALUES (3, 'ok3')")
    (kv "retp_1_post_ok" (rows "SELECT id, label FROM retp_1 ORDER BY id"))

    ;; 3. Trigger on leaf partition is explicitly rejected (0A000), never skipped
    (q "CREATE TABLE trg_log (msg text)")
    (q "CREATE TRIGGER retp_1_bi BEFORE INSERT ON retp_1 BEGIN INSERT INTO trg_log VALUES ('hi'); END")
    (kv "trg_leaf_err" (q-err "INSERT INTO retp VALUES (4, 'blocked')"))
    (kv "trg_log_rows" (rows "SELECT msg FROM trg_log"))))'''
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["rleaf_x"], '((42 "x"))')
        self.assertEqual(kv["retp_err"], '"22012"')
        self.assertEqual(kv["retp_1_after"], '((1 "seed1"))')
        self.assertEqual(kv["retp_2_after"], '((11 "seed2"))')
        self.assertEqual(kv["retp_1_post_ok"], '((1 "seed1") (3 "ok3"))')
        self.assertEqual(kv["trg_leaf_err"], '"0A000"')
        self.assertEqual(kv["trg_log_rows"], "NIL")


if __name__ == "__main__":
    unittest.main()
