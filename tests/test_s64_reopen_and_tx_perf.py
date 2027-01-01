#!/usr/bin/env python3
"""Regression & durability tests for S64 (Wave 22):
1. Catalog reopen bug fix (p1-catalog-decode nchk/nfk ordering on column CHECKs).
2. PR #25 CTE shadowing note: schema-qualified public.t is never CTE-shadowed.
3. Sound delete-free :overflow fast path via sticky dirty-structural-p taint.
4. Multi-connection pgwire isolation, rollback, savepoint, and PK-IN update atomicity.
5. PG SERIAL / BIGSERIAL sequence durability across reopen, detached session rollback,
   and DROP COLUMN / COMMIT pruning (Heretic PR #26 Notes #2 & #3).
"""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
BIN_PATH = REPO_ROOT / "bin" / "arterial-sql"
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import bench_ecommerce as be  # noqa: E402
import pg_oracle  # noqa: E402


def _run_lisp(code: str, dialect: str = "pg", timeout: int = 30) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    env["ASQL_DIALECT"] = dialect
    with tempfile.NamedTemporaryFile(
        mode="w", suffix=".lisp", prefix="s64_", dir="/fast/tmp", delete=False
    ) as tf:
        tf.write('(load "load.lisp")\n')
        if dialect == "pg":
            tf.write("(let ((asql.util::*sql-dialect* :postgres))\n")
            tf.write(code)
            tf.write("\n)\n")
        else:
            tf.write(code)
        script = tf.name
    try:
        return subprocess.run(
            [DEFAULT_ARTERIAL, script],
            text=True,
            capture_output=True,
            cwd=str(REPO_ROOT),
            env=env,
            timeout=timeout,
        )
    finally:
        try:
            os.unlink(script)
        except OSError:
            pass


def _run_cli_file(
    db_path: str, sql: str, dialect: str = "pg", timeout: int = 30
) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = DEFAULT_ARTERIAL
    env["ASQL_DIALECT"] = dialect
    return subprocess.run(
        [str(BIN_PATH), db_path, "-c", sql],
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )


def _q(client: pg_oracle.PgWireClient, sql: str) -> tuple[list[str], list[list[str | None]], str | None]:
    res = client.simple_query(sql)
    if res["sqlstate"]:
        return [], [], res["sqlstate"]
    return res["columns"], res["rows"], None


class TestS64ReopenAndTxPerf(unittest.TestCase):
    def _start_server(self, db_path: str) -> tuple[subprocess.Popen[bytes], int]:
        return pg_oracle._start_arterial_server(str(REPO_ROOT), DEFAULT_ARTERIAL, db_path)

    def _stop_server(self, proc: subprocess.Popen[bytes]) -> None:
        proc.terminate()
        try:
            proc.wait(timeout=5)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=5)
        if proc.stdout is not None:
            proc.stdout.close()
        if proc.stderr is not None:
            proc.stderr.close()

    # ------------------------------------------------------------------
    # Objective 1: ecommerce_schema.sql + seed + close + reopen + parity
    # ------------------------------------------------------------------
    def test_ecommerce_schema_seed_close_reopen_parity(self) -> None:
        schema_stmts = be._load_schema_statements()
        seed_stmts, expected_counts, _ = be.generate_seed_data(2)
        queries = (
            ("revenue_rollup", be.SQL_REVENUE_ROLLUP),
            ("cohort_funnel", be.SQL_COHORT_FUNNEL),
            ("unpaid_invoice_reconcile", be.SQL_UNPAID_INVOICE_RECONCILE),
            ("double_entry_ledger_check", be.SQL_DOUBLE_ENTRY_LEDGER_CHECK),
        )
        with tempfile.TemporaryDirectory(prefix="s64_reopen_", dir="/fast/tmp") as td:
            db_path = os.path.join(td, "ecom.db")
            pre_counts: dict[str, int] = {}
            pre_results: dict[str, list[list[str | None]]] = {}

            proc, port = self._start_server(db_path)
            try:
                c = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port)
                try:
                    for s in schema_stmts:
                        _, _, err = _q(c, s)
                        self.assertIsNone(err, s)
                    _, _, err = _q(c, "BEGIN")
                    self.assertIsNone(err)
                    for s in seed_stmts:
                        _, _, err = _q(c, s)
                        self.assertIsNone(err, s[:80])
                    _, _, err = _q(c, "COMMIT")
                    self.assertIsNone(err)
                    pre_counts = be._parse_row_counts(be._exec_pg(c, be.SQL_ROW_COUNTS, label="art")["rows"])
                    self.assertEqual(pre_counts, expected_counts)
                    for name, qsql in queries:
                        _, rows, err = _q(c, qsql)
                        self.assertIsNone(err, name)
                        pre_results[name] = rows
                finally:
                    c.close()
            finally:
                self._stop_server(proc)

            # Reopen fresh server process against the same DB file.
            proc2, port2 = self._start_server(db_path)
            try:
                c2 = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port2)
                try:
                    post_counts = be._parse_row_counts(be._exec_pg(c2, be.SQL_ROW_COUNTS, label="art")["rows"])
                    self.assertEqual(post_counts, pre_counts)
                    for name, qsql in queries:
                        _, rows, err = _q(c2, qsql)
                        self.assertIsNone(err, f"reopen {name}")
                        self.assertEqual(rows, pre_results[name], f"parity mismatch after reopen: {name}")
                    # Column CHECK constraints must still be enforced after reopen.
                    _, _, err = _q(
                        c2,
                        "INSERT INTO tenants (id, slug, name, plan, is_active, created_at) "
                        "VALUES (99999, 'bad-plan', 'Bad', 'invalid_plan', true, '2026-01-01T00:00:00Z');",
                    )
                    self.assertIsNotNone(err, "CHECK constraint lost after reopen")
                finally:
                    c2.close()
            finally:
                self._stop_server(proc2)

    # ------------------------------------------------------------------
    # Objective 2: schema-qualified public.t never CTE-shadowed
    # ------------------------------------------------------------------
    def test_cte_shadow_ignores_schema_qualified_public_table(self) -> None:
        code = """
(let ((db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE t (f DOUBLE PRECISION);")
  (asql.exec:execute-sql db "INSERT INTO t VALUES (-0.0);")
  (let* ((st-qual (asql.sql:parse-sql "WITH t AS (SELECT 1 AS f) SELECT SUM(f) FROM public.t;"))
         (st-unqual (asql.sql:parse-sql "WITH t AS (SELECT 1 AS f) SELECT SUM(f) FROM t;"))
         (mask-qual (asql.exec::%pg-top-level-float-agg-mask st-qual 1 db))
         (mask-unqual (asql.exec::%pg-top-level-float-agg-mask st-unqual 1 db)))
    (unless (and mask-qual (aref mask-qual 0))
      (error "expected float-agg mask T for schema-qualified public.t, got ~S" mask-qual))
    (when (and mask-unqual (aref mask-unqual 0))
      (error "expected unqualified t to be CTE-shadowed, got ~S" mask-unqual))
    ;; Also check aliased schema-qualified public.t AS pt.
    (let* ((st-alias (asql.sql:parse-sql "WITH t AS (SELECT 1 AS f) SELECT SUM(pt.f) FROM public.t AS pt;"))
           (mask-alias (asql.exec::%pg-top-level-float-agg-mask st-alias 1 db)))
      (unless (and mask-alias (aref mask-alias 0))
        (error "expected float-agg mask T for public.t AS pt, got ~S" mask-alias)))
    (format t "OK~%")))
"""
        r = _run_lisp(code, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("OK", r.stdout)

    # ------------------------------------------------------------------
    # Objective 3: sound delete-free overflow fast path + negative controls
    # ------------------------------------------------------------------
    def test_heretic_attack_delete_69_insert_2_overflow_reopen(self) -> None:
        with tempfile.TemporaryDirectory(prefix="s64_neg1_", dir="/fast/tmp") as td:
            db_path = os.path.join(td, "attack.db")
            ins_70 = ", ".join(f"({i}, 1, 'v{i}')" for i in range(1, 71))
            sql = (
                "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v TEXT); "
                "CREATE INDEX idx_t_k ON t (k); "
                f"INSERT INTO t VALUES {ins_70}; "
                "DELETE FROM t WHERE id <= 69; "
                "INSERT INTO t VALUES (71, 1, 'v71'), (72, 1, 'v72');"
            )
            r = _run_cli_file(db_path, sql, dialect="sqlite")
            self.assertEqual(r.returncode, 0, r.stderr)

            r2 = _run_cli_file(db_path, "SELECT id FROM t WHERE k = 1 ORDER BY id;", dialect="sqlite")
            self.assertEqual(r2.returncode, 0, r2.stderr)
            self.assertEqual(r2.stdout.strip().splitlines(), ["70", "71", "72"])

    def test_delete_in_tx_then_overflow_reopen_structural_taint(self) -> None:
        with tempfile.TemporaryDirectory(prefix="s64_neg2_", dir="/fast/tmp") as td:
            db_path = os.path.join(td, "tx_del.db")
            ins_70 = ", ".join(f"({i}, 1, 'row-{i:03d}')" for i in range(1, 71))
            sql = (
                "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v TEXT); "
                "CREATE INDEX idx_t_k ON t (k); "
                f"INSERT INTO t VALUES {ins_70};"
            )
            r = _run_cli_file(db_path, sql, dialect="sqlite")
            self.assertEqual(r.returncode, 0, r.stderr)

            # In one tx: delete 69 rows, then insert 71..140 (forcing :overflow).
            ins_more = ", ".join(f"({i}, 1, 'row-{i:03d}')" for i in range(71, 141))
            tx_sql = (
                "BEGIN; "
                "DELETE FROM t WHERE id <= 69; "
                f"INSERT INTO t VALUES {ins_more}; "
                "COMMIT;"
            )
            r2 = _run_cli_file(db_path, tx_sql, dialect="sqlite")
            self.assertEqual(r2.returncode, 0, r2.stderr)

            r3 = _run_cli_file(db_path, "SELECT id FROM t WHERE k = 1 ORDER BY id;", dialect="sqlite")
            self.assertEqual(r3.returncode, 0, r3.stderr)
            self.assertEqual(r3.stdout.strip().splitlines(), [str(i) for i in range(70, 141)])

    def test_or_replace_fk_cascade_rollback_to_taint_structural(self) -> None:
        with tempfile.TemporaryDirectory(prefix="s64_neg3_", dir="/fast/tmp") as td:
            # 1. INSERT OR REPLACE + overflow
            db1 = os.path.join(td, "or_replace.db")
            ins_70 = ", ".join(f"({i}, 1, 'orig-{i:03d}')" for i in range(1, 71))
            r = _run_cli_file(
                db1,
                "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v TEXT); "
                "CREATE INDEX idx_t_k ON t (k); "
                f"INSERT INTO t VALUES {ins_70};",
                dialect="sqlite",
            )
            self.assertEqual(r.returncode, 0, r.stderr)
            ins_more = ", ".join(f"({i}, 1, 'new-{i:03d}')" for i in range(71, 140))
            r2 = _run_cli_file(
                db1,
                "BEGIN; "
                "INSERT OR REPLACE INTO t VALUES (10, 1, 'replaced-010'); "
                f"INSERT INTO t VALUES {ins_more}; "
                "COMMIT;",
                dialect="sqlite",
            )
            self.assertEqual(r2.returncode, 0, r2.stderr)
            r3 = _run_cli_file(db1, "SELECT id, v FROM t WHERE id = 10;", dialect="sqlite")
            self.assertEqual(r3.returncode, 0, r3.stderr)
            self.assertIn("replaced-010", r3.stdout)
            r4 = _run_cli_file(db1, "SELECT count(*) FROM t WHERE k = 1;", dialect="sqlite")
            self.assertEqual(r4.stdout.strip(), "139")

            # 2. FK ON DELETE CASCADE + overflow
            db2 = os.path.join(td, "fk_cascade.db")
            pins = ", ".join(f"({i})" for i in range(1, 71))
            cins = ", ".join(f"({i}, {i}, 1)" for i in range(1, 71))
            r = _run_cli_file(
                db2,
                "PRAGMA foreign_keys = ON; "
                "CREATE TABLE p (id INTEGER PRIMARY KEY); "
                "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p(id) ON DELETE CASCADE, k INTEGER); "
                "CREATE INDEX idx_c_k ON c (k); "
                f"INSERT INTO p VALUES {pins}; "
                f"INSERT INTO c VALUES {cins};",
                dialect="sqlite",
            )
            self.assertEqual(r.returncode, 0, r.stderr)
            more_p = ", ".join(f"({i})" for i in range(71, 140))
            more_c = ", ".join(f"({i}, {i}, 1)" for i in range(71, 140))
            r2 = _run_cli_file(
                db2,
                "PRAGMA foreign_keys = ON; "
                "BEGIN; "
                "DELETE FROM p WHERE id <= 69; "
                f"INSERT INTO p VALUES {more_p}; "
                f"INSERT INTO c VALUES {more_c}; "
                "COMMIT;",
                dialect="sqlite",
            )
            self.assertEqual(r2.returncode, 0, r2.stderr)
            r3 = _run_cli_file(db2, "SELECT id FROM c WHERE k = 1 ORDER BY id;", dialect="sqlite")
            self.assertEqual(r3.returncode, 0, r3.stderr)
            self.assertEqual(r3.stdout.strip().splitlines(), [str(i) for i in range(70, 140)])

            # 3. ROLLBACK TO SAVEPOINT after DELETE + overflow
            db3 = os.path.join(td, "rb_sp.db")
            r = _run_cli_file(
                db3,
                "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v TEXT); "
                "CREATE INDEX idx_t_k ON t (k); "
                f"INSERT INTO t VALUES {ins_70};",
                dialect="sqlite",
            )
            self.assertEqual(r.returncode, 0, r.stderr)
            r2 = _run_cli_file(
                db3,
                "BEGIN; SAVEPOINT s1; DELETE FROM t WHERE id <= 69; ROLLBACK TO s1; "
                f"INSERT INTO t VALUES {ins_more}; COMMIT;",
                dialect="sqlite",
            )
            self.assertEqual(r2.returncode, 0, r2.stderr)
            r3 = _run_cli_file(db3, "SELECT count(*) FROM t WHERE k = 1;", dialect="sqlite")
            self.assertEqual(r3.stdout.strip(), "139")

    def test_pure_insert_update_overflow_hits_incr_append_fast(self) -> None:
        with tempfile.TemporaryDirectory(prefix="s64_pos_", dir="/fast/tmp") as td:
            db_path = os.path.join(td, "pos.db")
            code = f"""
(let ((db (asql.exec:open-db "{db_path}")))
  (asql.exec:execute-sql db "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, v TEXT);")
  (asql.exec:execute-sql db "CREATE INDEX idx_t_k ON t (k);")
  (dotimes (i 20)
    (asql.exec:execute-sql db (format nil "INSERT INTO t VALUES (~D, ~D, 'init-~4,'0D');" (1+ i) (mod i 3) (1+ i))))
  ;; Wrap %persist-try-incr-append-fast to observe whether pure INSERT+UPDATE overflow hits it.
  (let ((hit nil)
        (orig (symbol-function 'asql.exec::%persist-try-incr-append-fast)))
    (setf (symbol-function 'asql.exec::%persist-try-incr-append-fast)
          (lambda (&rest args)
            (let ((res (apply orig args)))
              (when res (setq hit t))
              res)))
    (asql.exec:execute-sql db "BEGIN;")
    (dotimes (i 70)
      (asql.exec:execute-sql db (format nil "INSERT INTO t VALUES (~D, ~D, 'more-~4,'0D');" (+ 21 i) (mod i 3) (+ 21 i))))
    (asql.exec:execute-sql db "UPDATE t SET v = 'upd--0001' WHERE id IN (1, 2);")
    (when (asql.exec::asql-db-dirty-structural-p db)
      (error "unexpected dirty-structural-p T on pure INSERT+UPDATE"))
    (unless (eq (asql.exec::asql-db-dirty-rows db) :overflow)
      (error "expected dirty-rows = :OVERFLOW, got ~S" (asql.exec::asql-db-dirty-rows db)))
    (asql.exec:execute-sql db "COMMIT;")
    (unless hit
      (error "expected %persist-try-incr-append-fast to handle pure INSERT+UPDATE overflow"))
    (asql.exec:close-db db))
  ;; Reopen and verify exact rowids and updated values.
  (let ((db2 (asql.exec:open-db "{db_path}")))
    (let* ((r1 (asql.exec:execute-sql db2 "SELECT count(*) FROM t;"))
           (r2 (asql.exec:execute-sql db2 "SELECT id, v FROM t WHERE id IN (1, 2) ORDER BY id;"))
           (r3 (asql.exec:execute-sql db2 "SELECT id FROM t WHERE k = 0 ORDER BY id;")))
      (unless (= (caar (asql.exec:result-rows r1)) 90)
        (error "expected 90 rows, got ~S" (asql.exec:result-rows r1)))
      (unless (equal (asql.exec:result-rows r2) '((1 "upd--0001") (2 "upd--0001")))
        (error "unexpected updated rows: ~S" (asql.exec:result-rows r2)))
      (unless (= (length (asql.exec:result-rows r3)) 31)
        (error "unexpected k=0 index count: ~D" (length (asql.exec:result-rows r3)))))
    (asql.exec:close-db db2)
    (format t "OK~%")))
"""
            r = _run_lisp(code, dialect="sqlite")
            self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
            self.assertIn("OK", r.stdout)

    # ------------------------------------------------------------------
    # Objective 4: multi-connection isolation, rollback, savepoints, PK-IN
    # ------------------------------------------------------------------
    def test_pgwire_isolation_rollback_savepoint_and_pk_in_atomicity(self) -> None:
        with tempfile.TemporaryDirectory(prefix="s64_iso_", dir="/fast/tmp") as td:
            db_path = os.path.join(td, "iso.db")
            proc, port = self._start_server(db_path)
            try:
                c1 = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port)
                c2 = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port)
                try:
                    for stmt in (
                        "CREATE TABLE p (id INTEGER PRIMARY KEY, stock INTEGER NOT NULL CHECK (stock >= 0));",
                        "CREATE TABLE o (id INTEGER PRIMARY KEY, pid INTEGER NOT NULL REFERENCES p(id));",
                        "INSERT INTO p VALUES (1, 10), (2, 10), (3, 1);",
                    ):
                        _, _, err = _q(c1, stmt)
                        self.assertIsNone(err, stmt)

                    # Uncommitted writes invisible to c2.
                    _q(c1, "BEGIN;")
                    _q(c1, "INSERT INTO o VALUES (100, 1);")
                    _q(c1, "UPDATE p SET stock = stock - 1 WHERE id IN (1, 2);")
                    _, rows_c2, _ = _q(c2, "SELECT id, stock FROM p ORDER BY id;")
                    self.assertEqual(rows_c2, [["1", "10"], ["2", "10"], ["3", "1"]])
                    _, rows_c2o, _ = _q(c2, "SELECT count(*) FROM o;")
                    self.assertEqual(rows_c2o, [["0"]])

                    # Disjoint concurrent commit on c2 succeeds and is preserved when c1 commits.
                    _q(c2, "BEGIN;")
                    _q(c2, "INSERT INTO o VALUES (200, 2);")
                    _, _, err = _q(c2, "COMMIT;")
                    self.assertIsNone(err)
                    _, _, err = _q(c1, "COMMIT;")
                    self.assertIsNone(err)

                    _, rows_p, _ = _q(c2, "SELECT id, stock FROM p ORDER BY id;")
                    self.assertEqual(rows_p, [["1", "9"], ["2", "9"], ["3", "1"]])
                    _, rows_o, _ = _q(c2, "SELECT id FROM o ORDER BY id;")
                    self.assertEqual(rows_o, [["100"], ["200"]])

                    # Savepoint rollback inside detached session preserves earlier write.
                    _q(c1, "BEGIN;")
                    _q(c1, "INSERT INTO o VALUES (300, 1);")
                    _q(c1, "SAVEPOINT sp1;")
                    _q(c1, "INSERT INTO o VALUES (301, 1);")
                    _q(c1, "ROLLBACK TO sp1;")
                    _q(c1, "COMMIT;")
                    _, rows_o, _ = _q(c2, "SELECT id FROM o ORDER BY id;")
                    self.assertEqual(rows_o, [["100"], ["200"], ["300"]])

                    # Full rollback discards writes.
                    _q(c1, "BEGIN;")
                    _q(c1, "INSERT INTO o VALUES (400, 1);")
                    _q(c1, "UPDATE p SET stock = stock - 5 WHERE id IN (1, 2);")
                    _q(c1, "ROLLBACK;")
                    _, rows_p, _ = _q(c2, "SELECT id, stock FROM p ORDER BY id;")
                    self.assertEqual(rows_p, [["1", "9"], ["2", "9"], ["3", "1"]])
                    _, rows_o, _ = _q(c2, "SELECT id FROM o ORDER BY id;")
                    self.assertEqual(rows_o, [["100"], ["200"], ["300"]])

                    # PK-IN update CHECK violation must be atomic (row 1 unchanged when row 3 fails).
                    _, _, err = _q(c1, "UPDATE p SET stock = stock - 5 WHERE id IN (1, 3);")
                    self.assertIsNotNone(err)
                    _, rows_p, _ = _q(c1, "SELECT id, stock FROM p ORDER BY id;")
                    self.assertEqual(rows_p, [["1", "9"], ["2", "9"], ["3", "1"]])

                    # Updating parent FK-referenced column must still fail with 23503.
                    _, _, err = _q(c1, "UPDATE p SET id = 999 WHERE id = 1;")
                    self.assertEqual(err, "23503")
                finally:
                    c1.close()
                    c2.close()
            finally:
                self._stop_server(proc)

    # ------------------------------------------------------------------
    # Objective 5: SERIAL / BIGSERIAL durability + detached rollback + DROP COLUMN
    # ------------------------------------------------------------------
    def test_serial_seqs_persist_and_detached_rollback_advances_shared(self) -> None:
        with tempfile.TemporaryDirectory(prefix="s64_ser_", dir="/fast/tmp") as td:
            db_path = os.path.join(td, "ser.db")
            proc, port = self._start_server(db_path)
            try:
                c1 = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port)
                c2 = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port)
                try:
                    _, _, err = _q(c1, "CREATE TABLE s (id SERIAL PRIMARY KEY, v TEXT);")
                    self.assertIsNone(err)
                    _, _, err = _q(c1, "INSERT INTO s (v) VALUES ('a'), ('b');")
                    self.assertIsNone(err)

                    # Detached pgwire session rollback must advance shared's sequence.
                    _q(c1, "BEGIN;")
                    _, _, err = _q(c1, "INSERT INTO s (v) VALUES ('rolled');")
                    self.assertIsNone(err)
                    _, _, err = _q(c1, "ROLLBACK;")
                    self.assertIsNone(err)

                    _, _, err = _q(c2, "INSERT INTO s (v) VALUES ('after-rb');")
                    self.assertIsNone(err)
                    _, rows, _ = _q(c2, "SELECT id, v FROM s ORDER BY id;")
                    self.assertEqual(rows, [["1", "a"], ["2", "b"], ["4", "after-rb"]])

                    # BIGSERIAL > 32-bit persists across reopen.
                    _, _, err = _q(c1, "CREATE TABLE bs (id BIGSERIAL PRIMARY KEY, v TEXT);")
                    self.assertIsNone(err)
                    _, _, err = _q(c1, "INSERT INTO bs (v) VALUES ('x');")
                    self.assertIsNone(err)
                finally:
                    c1.close()
                    c2.close()
            finally:
                self._stop_server(proc)

            # Reopen and verify SERIAL resumes at 5 (no PK collision) and BIGSERIAL at 2.
            proc2, port2 = self._start_server(db_path)
            try:
                c = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port2)
                try:
                    _, _, err = _q(c, "INSERT INTO s (v) VALUES ('reopened');")
                    self.assertIsNone(err)
                    _, rows, _ = _q(c, "SELECT id, v FROM s ORDER BY id;")
                    self.assertEqual(rows, [["1", "a"], ["2", "b"], ["4", "after-rb"], ["5", "reopened"]])

                    _, _, err = _q(c, "INSERT INTO bs (v) VALUES ('y');")
                    self.assertIsNone(err)
                    _, bs_rows, _ = _q(c, "SELECT id, v FROM bs ORDER BY id;")
                    self.assertEqual(bs_rows, [["1", "x"], ["2", "y"]])
                finally:
                    c.close()
            finally:
                self._stop_server(proc2)

    def test_serial_drop_column_pruned_on_commit_and_preserved_on_rollback(self) -> None:
        code = """
(let ((db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE dc (pk INT PRIMARY KEY, id SERIAL, v TEXT);")
  (asql.exec:execute-sql db "INSERT INTO dc (pk, v) VALUES (1, 'one');")
  ;; DROP COLUMN inside rolled-back tx preserves consumed sequence value.
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "INSERT INTO dc (pk, v) VALUES (2, 'two');")
  (asql.exec:execute-sql db "ALTER TABLE dc DROP COLUMN id;")
  (asql.exec:execute-sql db "ROLLBACK;")
  (asql.exec:execute-sql db "INSERT INTO dc (pk, v) VALUES (3, 'three');")
  (let* ((r (asql.exec:execute-sql db "SELECT id, v FROM dc ORDER BY id;"))
         (rows (asql.exec:result-rows r)))
    (unless (equal rows '((1 "one") (3 "three")))
      (error "unexpected rows after DROP+ROLLBACK: ~S" rows)))
  ;; Committed DROP COLUMN prunes stale serial-seqs entry on COMMIT.
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "ALTER TABLE dc DROP COLUMN id;")
  (asql.exec:execute-sql db "COMMIT;")
  (let ((tbl (asql.exec::find-table db "dc")))
    (when (assoc "id" (asql.exec::asql-table-serial-seqs tbl) :test #'string=)
      (error "stale serial-seqs entry survived committed DROP COLUMN: ~S"
             (asql.exec::asql-table-serial-seqs tbl))))
  (format t "OK~%"))
"""
        r = _run_lisp(code, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("OK", r.stdout)

    # ------------------------------------------------------------------
    # Astra Wave 22 P1 regression tests (#1-#4)
    # ------------------------------------------------------------------
    def test_astra_p1_empty_db_rollback_and_savepoint_drop_ddl(self) -> None:
        code = """
(let ((db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "CREATE TABLE t (x INTEGER);")
  (asql.exec:execute-sql db "ROLLBACK;")
  (when (asql.exec::find-table db "t")
    (error "empty DB ROLLBACK leaked table t"))
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "SAVEPOINT sp0;")
  (asql.exec:execute-sql db "CREATE TABLE u (x INTEGER);")
  (asql.exec:execute-sql db "ROLLBACK TO sp0;")
  (asql.exec:execute-sql db "COMMIT;")
  (when (asql.exec::find-table db "u")
    (error "empty savepoint ROLLBACK TO leaked table u"))
  (format t "OK~%"))
"""
        r = _run_lisp(code, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("OK", r.stdout)

    def test_astra_p1_serial_replay_preserves_id_after_savepoint_rollback(self) -> None:
        with tempfile.TemporaryDirectory(prefix="s64_a2_", dir="/fast/tmp") as td:
            db_path = os.path.join(td, "a2.db")
            proc, port = self._start_server(db_path)
            try:
                c = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port)
                try:
                    _, _, err = _q(c, "CREATE TABLE sr (id SERIAL PRIMARY KEY, v TEXT);")
                    self.assertIsNone(err)
                    for stmt in (
                        "BEGIN;",
                        "SAVEPOINT s;",
                        "INSERT INTO sr (v) VALUES ('rolled');",
                        "ROLLBACK TO s;",
                        "INSERT INTO sr (v) VALUES ('kept');",
                        "UPDATE sr SET v = 'updated' WHERE id = 2;",
                        "COMMIT;",
                    ):
                        _, _, err = _q(c, stmt)
                        self.assertIsNone(err, stmt)
                    _, rows, err = _q(c, "SELECT id, v FROM sr ORDER BY id;")
                    self.assertIsNone(err)
                    self.assertEqual(rows, [["2", "updated"]])

                    # Also test SAVEPOINT before rolled-back INSERT followed by dependent UPDATE.
                    for stmt in (
                        "BEGIN;",
                        "SAVEPOINT s1;",
                        "INSERT INTO sr (v) VALUES ('rolled2');",
                        "ROLLBACK TO s1;",
                        "INSERT INTO sr (v) VALUES ('kept2');",
                        "UPDATE sr SET v = 'updated2' WHERE id = 4;",
                        "COMMIT;",
                    ):
                        _, _, err = _q(c, stmt)
                        self.assertIsNone(err, stmt)
                    _, rows, err = _q(c, "SELECT id, v FROM sr ORDER BY id;")
                    self.assertIsNone(err)
                    self.assertEqual(rows, [["2", "updated"], ["4", "updated2"]])
                finally:
                    c.close()
            finally:
                self._stop_server(proc)

    def test_astra_p1_drop_add_same_serial_col_preserves_rollback_seq(self) -> None:
        code = """
(let ((db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE da (pk INT PRIMARY KEY, id SERIAL, v TEXT);")
  (asql.exec:execute-sql db "INSERT INTO da (pk, v) VALUES (1, 'first');")
  ;; Savepoint at counter 1; consume 2, DROP id, ADD id (nullable), ROLLBACK TO.
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "SAVEPOINT sp;")
  (asql.exec:execute-sql db "INSERT INTO da (pk, v) VALUES (2, 'second');")
  (asql.exec:execute-sql db "ALTER TABLE da DROP COLUMN id;")
  (asql.exec:execute-sql db "ALTER TABLE da ADD COLUMN id INTEGER;")
  (asql.exec:execute-sql db "ROLLBACK TO sp;")
  (asql.exec:execute-sql db "INSERT INTO da (pk, v) VALUES (3, 'after-rb');")
  (asql.exec:execute-sql db "COMMIT;")
  (let* ((r (asql.exec:execute-sql db "SELECT pk, id, v FROM da ORDER BY pk;"))
         (rows (asql.exec:result-rows r)))
    (unless (equal rows '((1 1 "first") (3 3 "after-rb")))
      (error "DROP+ADD+ROLLBACK TO reissued consumed serial id: ~S" rows)))
  ;; Committed DROP + ADD clears retired/old serial counter (no stale entry survives).
  (asql.exec:execute-sql db "DELETE FROM da;")
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "ALTER TABLE da DROP COLUMN id;")
  (asql.exec:execute-sql db "ALTER TABLE da ADD COLUMN id INTEGER;")
  (asql.exec:execute-sql db "COMMIT;")
  (let ((tbl (asql.exec::find-table db "da")))
    (when (or (asql.exec::asql-table-serial-seqs tbl)
              (asql.exec::asql-table-serial-seqs-retired tbl))
      (error "stale serial state survived committed DROP+ADD: seqs=~S retired=~S"
             (asql.exec::asql-table-serial-seqs tbl)
             (asql.exec::asql-table-serial-seqs-retired tbl))))
  (format t "OK~%"))
"""
        r = _run_lisp(code, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("OK", r.stdout)

    def test_astra_p1_truncated_and_malformed_catalog_fail_loudly(self) -> None:
        code = """
(let ((db (asql.exec:open-db ":memory:")))
  (asql.exec:execute-sql db "CREATE TABLE cs (id SERIAL PRIMARY KEY, v TEXT);")
  (asql.exec:execute-sql db "INSERT INTO cs (v) VALUES ('one');")
  (let* ((ht (make-hash-table :test 'equal))
         (cat (asql.exec::db->catalog db ht ht))
         (bytes (asql.storage::catalog-encode cat))
         (len (length bytes)))
    ;; 1-3 byte truncated trailing header must raise IO-ERROR (58030), not silently skip.
    (dolist (drop '(1 2 3))
      (let* ((short (subseq bytes 0 (- len drop)))
             (failed nil))
        (handler-case
            (asql.storage::catalog-decode short)
          (asql.util:io-error () (setq failed t)))
        (unless failed
          (error "expected IO-ERROR for ~D-byte truncated tail" drop))))
    ;; Corrupt the serial value string "1" -> "X" (last byte of encoded catalog).
    (let ((bad (copy-seq bytes))
          (failed nil))
      (setf (aref bad (1- len)) (char-code #\\X))
      (handler-case
          (asql.storage::catalog-decode bad)
        (asql.util:io-error () (setq failed t)))
      (unless failed
        (error "expected IO-ERROR for malformed serial sequence integer")))
    ;; Negative counter "-1" must be rejected loudly with IO-ERROR (58030).
    (let ((neg-tbl (gethash "cs" (asql.exec::asql-db-tables db))))
      (setf (asql.exec::asql-table-serial-seqs neg-tbl) (list (cons "id" -1)))
      (let* ((bad-bytes (asql.storage::catalog-encode (asql.exec::db->catalog db ht ht)))
             (failed nil))
        (handler-case
            (asql.storage::catalog-decode bad-bytes)
          (asql.util:io-error () (setq failed t)))
        (unless failed
          (error "expected IO-ERROR for negative serial sequence counter -1")))
      ;; Out-of-range counter (> 2147483647 for SERIAL) must be rejected loudly.
      (setf (asql.exec::asql-table-serial-seqs neg-tbl) (list (cons "id" 2147483648)))
      (let* ((oor-bytes (asql.storage::catalog-encode (asql.exec::db->catalog db ht ht)))
             (failed nil))
        (handler-case
            (asql.storage::catalog-decode oor-bytes)
          (asql.util:io-error () (setq failed t)))
        (unless failed
          (error "expected IO-ERROR for out-of-range SERIAL counter 2147483648"))))
    (format t "OK~%")))
"""
        r = _run_lisp(code, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("OK", r.stdout)

    def test_astra_r2_concurrent_detached_sessions_unique_serials(self) -> None:
        with tempfile.TemporaryDirectory(prefix="s64_conc_ser_", dir="/fast/tmp") as td:
            db_path = os.path.join(td, "conc.db")
            proc, port = self._start_server(db_path)
            try:
                c1 = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port)
                c2 = be._connect_pg_with_retry(pg_oracle.PG_DEFAULT_HOST, port)
                try:
                    _, _, err = _q(c1, "CREATE TABLE cs (id SERIAL PRIMARY KEY, v TEXT);")
                    self.assertIsNone(err)
                    _q(c1, "BEGIN;")
                    _q(c2, "BEGIN;")
                    _, _, err1 = _q(c1, "INSERT INTO cs (v) VALUES ('from-c1');")
                    _, _, err2 = _q(c2, "INSERT INTO cs (v) VALUES ('from-c2');")
                    self.assertIsNone(err1)
                    self.assertIsNone(err2)
                    _, _, err1 = _q(c1, "COMMIT;")
                    _, _, err2 = _q(c2, "COMMIT;")
                    self.assertIsNone(err1)
                    self.assertIsNone(err2)
                    _, rows, err = _q(c1, "SELECT id, v FROM cs ORDER BY id;")
                    self.assertIsNone(err)
                    self.assertEqual(rows, [["1", "from-c1"], ["2", "from-c2"]])
                finally:
                    c1.close()
                    c2.close()
            finally:
                self._stop_server(proc)

    def test_astra_r2_nested_drop_add_same_serial_col_across_savepoint(self) -> None:
        code = """
(let ((db (asql.exec:open-db ":memory:")))
  ;; col1 consumes 1, DROP+ADD col2, SAVEPOINT, col2 consumes 2, DROP+ADD col3,
  ;; ROLLBACK TO -> col2 must resume at 3 (not 2 or 1).
  (asql.exec:execute-sql db "CREATE TABLE gen (pk INT PRIMARY KEY, id SERIAL, v TEXT);")
  (asql.exec:execute-sql db "INSERT INTO gen (pk, v) VALUES (1, 'c1');")
  (asql.exec:execute-sql db "BEGIN;")
  (asql.exec:execute-sql db "ALTER TABLE gen DROP COLUMN id;")
  (asql.exec:execute-sql db "ALTER TABLE gen ADD COLUMN id INTEGER;")
  ;; Simulate col2 as a fresh SERIAL generation by setting its counter to 2 inside savepoint.
  (let ((tbl (asql.exec::find-table db "gen")))
    (setf (asql.exec::asql-table-serial-seqs tbl) (list (cons "id" 0))))
  (asql.exec:execute-sql db "SAVEPOINT sp;")
  (let ((tbl (asql.exec::find-table db "gen")))
    ;; Consume 1 and 2 on col2 (at colidx 2 after DROP+ADD moved id to the end).
    (asql.exec::%pg-next-serial-val tbl 2)
    (asql.exec::%pg-next-serial-val tbl 2))
  (asql.exec:execute-sql db "ALTER TABLE gen DROP COLUMN id;")
  (asql.exec:execute-sql db "ALTER TABLE gen ADD COLUMN id INTEGER;")
  ;; Simulate col3 consuming 99 on next generation (must NOT leak back into col2!).
  (let ((tbl (asql.exec::find-table db "gen")))
    (setf (asql.exec::asql-table-serial-seqs tbl) (list (cons "id" 99))))
  (asql.exec:execute-sql db "ROLLBACK TO sp;")
  (let* ((tbl (asql.exec::find-table db "gen"))
         (got (asql.exec::%pg-next-serial-val tbl 2)))
    (unless (= got 3)
      (error "expected col2 to resume at 3 after nested DROP+ADD+ROLLBACK TO, got ~S (seqs=~S retired=~S gens=~S)"
             got
             (asql.exec::asql-table-serial-seqs tbl)
             (asql.exec::asql-table-serial-seqs-retired tbl)
             (asql.exec::asql-table-serial-col-gens tbl))))
  (format t "OK~%"))
"""
        r = _run_lisp(code, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("OK", r.stdout)


if __name__ == "__main__":
    unittest.main()
