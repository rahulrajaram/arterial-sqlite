#!/usr/bin/env python3
"""Wave 31 (S119): Recursive nested ROW() comparison & PR #34 note."""
from __future__ import annotations

import os
import pathlib
import shutil
import signal
import subprocess
import tempfile
import unittest

from tests.pg_oracle import (
    PG_DEFAULT_DB,
    PG_DEFAULT_HOST,
    PG_DEFAULT_USER,
    PG_SERVER_STOP_TIMEOUT_S,
    PgWireClient,
    _start_arterial_server,
)
from tests.test_pg_w29_s107_ops import _start_pg_server

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL") or "arterial"
PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)

_LOAD_PREFIX_FILES = (
    "src/package.lisp",
    "src/util.lisp",
    "src/sql/lexer.lisp",
    "src/sql/ast.lisp",
    "src/sql/parser.lisp",
    "src/plan/logical.lisp",
    "src/plan/optimizer.lisp",
    "src/storage/os.lisp",
    "src/storage/pager.lisp",
    "src/storage/tuple.lisp",
    "src/storage/heap.lisp",
    "src/storage/btree.lisp",
    "src/wal/wal.lisp",
    "src/wal/tx.lisp",
    "src/exec/value.lisp",
    "src/exec/builtins-printf.lisp",
    "src/exec/builtins-date.lisp",
    "src/exec/builtins-json.lisp",
    "src/exec/builtins-jsonb.lisp",
    "src/exec/builtins-extra.lisp",
    "src/exec/windows.lisp",
    "src/exec/operators.lisp",
)


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW31S119Ops(unittest.TestCase):
    workdir: str = ""
    pgdata: str = ""
    pg_port: int = 0
    pg_env: dict[str, str] = {}
    art_proc: subprocess.Popen[bytes] | None = None
    art_port: int = 0
    pg_client: PgWireClient
    art_client: PgWireClient

    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
        if not os.path.isdir(base_tmp):
            base_tmp = tempfile.gettempdir()
        cls.workdir = tempfile.mkdtemp(prefix="asql_w31_s119_", dir=base_tmp)
        cls.pgdata = os.path.join(cls.workdir, "pgdata")
        cls.artdb = os.path.join(cls.workdir, "art.db")

        cls.pg_port, cls.pg_env = _start_pg_server(cls.pgdata)
        cls.art_proc, cls.art_port = _start_arterial_server(
            str(REPO_ROOT), ARTERIAL_BIN, cls.artdb
        )
        cls.pg_client = PgWireClient(
            PG_DEFAULT_HOST, cls.pg_port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
        )
        cls.art_client = PgWireClient(
            PG_DEFAULT_HOST, cls.art_port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
        )

    @classmethod
    def tearDownClass(cls) -> None:
        for attr in ("pg_client", "art_client"):
            client = getattr(cls, attr, None)
            if client is not None:
                try:
                    client.close()
                except Exception:
                    pass
        if cls.art_proc is not None:
            cls.art_proc.terminate()
            try:
                cls.art_proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
            except subprocess.TimeoutExpired:
                cls.art_proc.send_signal(signal.SIGKILL)
                cls.art_proc.wait(timeout=5)
        if cls.pgdata and os.path.isdir(cls.pgdata):
            subprocess.run(
                [os.path.join(PG_BIN, "pg_ctl"), "-D", cls.pgdata, "-m", "immediate", "stop"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if cls.workdir:
            shutil.rmtree(cls.workdir, ignore_errors=True)

    def assert_pgwire_parity(self, sql: str) -> None:
        pg_res = self.pg_client.simple_query(sql)
        art_res = self.art_client.simple_query(sql)
        self.assertEqual(
            art_res["sqlstate"],
            pg_res["sqlstate"],
            f"SQLSTATE mismatch for {sql!r}: PG={pg_res} ART={art_res}",
        )
        if pg_res["sqlstate"] is None:
            self.assertEqual(
                art_res["rows"],
                pg_res["rows"],
                f"Row mismatch for {sql!r}: PG={pg_res['rows']} ART={art_res['rows']}",
            )

    def test_01_nested_row_comparisons_pgwire_parity(self) -> None:
        queries = [
            # Basic numeric vs lexicographic regression (PR #34 note)
            "SELECT ROW(ROW(2)) < ROW(ROW(10))",
            "SELECT ROW(ROW(10)) < ROW(ROW(2))",
            "SELECT ROW(ROW(2)) <= ROW(ROW(10))",
            "SELECT ROW(ROW(2)) <= ROW(ROW(2))",
            "SELECT ROW(ROW(10)) > ROW(ROW(2))",
            "SELECT ROW(ROW(2)) >= ROW(ROW(10))",
            "SELECT ROW(ROW(2)) = ROW(ROW(2))",
            "SELECT ROW(ROW(2)) = ROW(ROW(10))",
            "SELECT ROW(ROW(2)) <> ROW(ROW(10))",
            "SELECT ROW(ROW(2)) <> ROW(ROW(2))",
            # 3-level nesting
            "SELECT ROW(ROW(ROW(2))) < ROW(ROW(ROW(10)))",
            "SELECT ROW(ROW(ROW(10))) < ROW(ROW(ROW(2)))",
            "SELECT ROW(ROW(ROW(2))) = ROW(ROW(ROW(2)))",
            "SELECT ROW(ROW(ROW(2))) <> ROW(ROW(ROW(10)))",
            # Multi-field nested rows
            "SELECT ROW(ROW(1, 2), 3) < ROW(ROW(1, 10), 0)",
            "SELECT ROW(ROW(1, 2), 1) < ROW(ROW(1, 2), 10)",
            "SELECT ROW(ROW(1, 10), 1) < ROW(ROW(1, 2), 10)",
            "SELECT ROW(ROW(1, 2), 3) = ROW(ROW(1, 2), 3)",
            "SELECT ROW(ROW(1, 2), 3) <> ROW(ROW(1, 2), 4)",
            # NULL fields inside nested rows (typed NULL::int; PG rejects untyped unknown in record compare)
            "SELECT ROW(ROW(1, NULL::int)) = ROW(ROW(1, NULL::int))",
            "SELECT ROW(ROW(1, NULL::int)) <> ROW(ROW(1, NULL::int))",
            "SELECT ROW(ROW(1, NULL::int)) = ROW(ROW(2, NULL::int))",
            "SELECT ROW(ROW(1, NULL::int)) <> ROW(ROW(2, NULL::int))",
            "SELECT ROW(ROW(1, NULL::int), 2) = ROW(ROW(1, NULL::int), 3)",
            "SELECT ROW(ROW(1, NULL::int), 2) <> ROW(ROW(1, NULL::int), 3)",
            "SELECT ROW(ROW(1, NULL::int), 2) = ROW(ROW(1, NULL::int), 2)",
            "SELECT ROW(ROW(1, NULL::int), 2) < ROW(ROW(1, NULL::int), 3)",
            "SELECT ROW(ROW(1, NULL::int), 2) < ROW(ROW(2, NULL::int), 3)",
            "SELECT ROW(ROW(2, NULL::int)) < ROW(ROW(10, NULL::int))",
            # IS DISTINCT FROM / IS NOT DISTINCT FROM on nested rows
            "SELECT ROW(ROW(1, NULL::int)) IS DISTINCT FROM ROW(ROW(1, NULL::int))",
            "SELECT ROW(ROW(1, NULL::int)) IS NOT DISTINCT FROM ROW(ROW(1, NULL::int))",
            "SELECT ROW(ROW(1, NULL::int)) IS DISTINCT FROM ROW(ROW(1, 2))",
            "SELECT ROW(ROW(1, NULL::int)) IS NOT DISTINCT FROM ROW(ROW(1, 2))",
            "SELECT ROW(ROW(ROW(1, NULL::int))) IS DISTINCT FROM ROW(ROW(ROW(1, NULL::int)))",
            "SELECT ROW(ROW(ROW(1, NULL::int))) IS DISTINCT FROM ROW(ROW(ROW(1, 2)))",
            # BETWEEN / NOT BETWEEN on nested rows
            "SELECT ROW(ROW(2)) BETWEEN ROW(ROW(1)) AND ROW(ROW(10))",
            "SELECT ROW(ROW(10)) BETWEEN ROW(ROW(1)) AND ROW(ROW(2))",
            "SELECT ROW(ROW(2)) NOT BETWEEN ROW(ROW(1)) AND ROW(ROW(10))",
            "SELECT ROW(ROW(1, 2)) BETWEEN ROW(ROW(1, 1)) AND ROW(ROW(1, 3))",
            "SELECT ROW(ROW(1, NULL::int)) BETWEEN ROW(ROW(1, 1)) AND ROW(ROW(1, 3))",
            # IN on nested rows
            "SELECT ROW(ROW(2)) IN (ROW(ROW(1)), ROW(ROW(2)))",
            "SELECT ROW(ROW(3)) IN (ROW(ROW(1)), ROW(ROW(2)))",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)

    def test_02_direct_ast_and_sqlite_preservation(self) -> None:
        files_lisp = " ".join(f'"{rel}"' for rel in _LOAD_PREFIX_FILES)
        script = f"""
(dolist (rel '({files_lisp}))
  (load (concatenate 'string "{REPO_ROOT}/" rel)))

(in-package #:asql.exec)

(let ((ec (make-ectx)))
  (let ((*sql-dialect* :postgres))
    (flet ((ev-sql (sql)
             (let ((st (asql.sql:parse-sql sql)))
               (eval-expr (asql.sql:select-item-expr (first (asql.sql:stmt-select-columns st))) ec)))
           (ev-err (sql)
             (handler-case
                 (progn
                   (let ((st (asql.sql:parse-sql sql)))
                     (eval-expr (asql.sql:select-item-expr (first (asql.sql:stmt-select-columns st))) ec))
                   :no-error)
               (sql-runtime-error (c) (asql-error-code c)))))
      (assert (eql (ev-sql "SELECT ROW(ROW(2)) < ROW(ROW(10))") 1))
      (assert (eql (ev-sql "SELECT ROW(ROW(10)) < ROW(ROW(2))") 0))
      (assert (eql (ev-sql "SELECT ROW(ROW(ROW(2))) < ROW(ROW(ROW(10)))") 1))
      ;; Nested composite fields use PG record_cmp (NULL = NULL, NULLS LAST).
      (assert (eql (ev-sql "SELECT ROW(ROW(1, NULL::int)) = ROW(ROW(1, NULL::int))") 1))
      (assert (eql (ev-sql "SELECT ROW(ROW(1, NULL::int)) = ROW(ROW(2, NULL::int))") 0))
      (assert (eql (ev-sql "SELECT ROW(ROW(1, NULL::int), 2) = ROW(ROW(1, NULL::int), 3)") 0))
      (assert (eql (ev-sql "SELECT ROW(ROW(1, NULL::int), 2) <> ROW(ROW(1, NULL::int), 3)") 1))
      (assert (eql (ev-sql "SELECT ROW(ROW(1, NULL::int), 2) = ROW(ROW(1, NULL::int), 2)") 1))
      (assert (eql (ev-sql "SELECT ROW(ROW(1, NULL::int), 2) < ROW(ROW(1, NULL::int), 3)") 1))
      (assert (eql (ev-sql "SELECT ROW(ROW(1, NULL::int)) BETWEEN ROW(ROW(1, 1)) AND ROW(ROW(1, 3))") 0))
      ;; Top-level NULL fields still propagate SQL 3VL.
      (assert (sql-null-p (ev-sql "SELECT ROW(ROW(1, NULL::int), NULL::int) = ROW(ROW(1, NULL::int), 2)")))
      (assert (sql-null-p (ev-sql "SELECT ROW(ROW(1, NULL::int), NULL::int) < ROW(ROW(1, NULL::int), 3)")))
      (assert (eql (ev-sql "SELECT ROW(ROW(1, NULL::int)) IS DISTINCT FROM ROW(ROW(1, NULL::int))") 0))
      (assert (eql (ev-sql "SELECT ROW(ROW(1, NULL::int)) IS DISTINCT FROM ROW(ROW(1, 2))") 1))
      (assert (eql (ev-sql "SELECT ROW(ROW(2)) BETWEEN ROW(ROW(1)) AND ROW(ROW(10))") 1))
      (assert (string= (ev-err "SELECT ROW(ROW(1)) = ROW(1)") "21000"))
      (assert (string= (ev-err "SELECT ROW(ROW(1, 2)) = ROW(ROW(1))") "21000"))))
  ;; SQLite dialect preservation: ROW(...) is not treated as a row constructor
  ;; and flat SQLite row-value comparisons still work.
  (let ((*sql-dialect* :sqlite))
    (let ((row-call (asql.sql:make-func-expr
                     :name "row"
                     :args (list (asql.sql:make-lit-expr :value 1)))))
      (assert (null (%pg-row-constructor-p row-call)))
      (assert (null (%row-like-p row-call))))
    (let ((st (asql.sql:parse-sql "SELECT (1, 2) < (1, 10)")))
      (assert (eql (eval-expr (asql.sql:select-item-expr (first (asql.sql:stmt-select-columns st))) ec) 1)))
    (let ((st (asql.sql:parse-sql "SELECT (1, NULL) IS DISTINCT FROM (1, NULL)")))
      (assert (eql (eval-expr (asql.sql:select-item-expr (first (asql.sql:stmt-select-columns st))) ec) 0))))
  (format t "ALL_AST_ASSERTIONS_PASSED~%"))
"""
        res = subprocess.run(
            [ARTERIAL_BIN, "run", "-"],
            input=script,
            text=True,
            capture_output=True,
            timeout=30,
        )
        self.assertEqual(res.returncode, 0, f"stderr={res.stderr}\nstdout={res.stdout}")
        self.assertIn("ALL_AST_ASSERTIONS_PASSED", res.stdout)


if __name__ == "__main__":
    unittest.main()
