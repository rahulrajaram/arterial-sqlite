#!/usr/bin/env python3
"""Wave 30 (S113): JSONB::json canonicalization, binary :pow (^), and unary :abs (@)."""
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
class TestPgW30S113Ops(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w30_s113_", dir=base_tmp)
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

    def test_01_jsonb_to_json_and_s10_09_parity(self) -> None:
        ddl = (
            "CREATE TABLE s113_tz_events "
            "(id INT PRIMARY KEY, label TEXT, ts TIMESTAMPTZ, arr INT[], meta JSONB)"
        )
        ins = (
            "INSERT INTO s113_tz_events VALUES "
            "(1, 'boot', '2026-06-15 12:30:00+00', '[2:3]={10,20}'::int[], "
            "'{\"k1\":1,\"k2\":\"v2\",\"arr\":[100,200]}'), "
            "(2, 'sync', '2026-12-20 23:45:00+00', '{{1,2},{3,4}}'::int[][], "
            "'{\"k1\":2,\"k3\":null,\"arr\":[\"x\"]}'), "
            "(3, 'dup', '2026-12-21 00:00:00+00', '{1}', "
            "'{\"bb\":1,\"a\":2,\"a\":3,\"n\":1.00}')"
        )
        for client in (self.pg_client, self.art_client):
            self.assertIsNone(client.simple_query(ddl)["sqlstate"])
            self.assertIsNone(client.simple_query(ins)["sqlstate"])

        queries = [
            # Exact S10 s10_09_json_jsonb_each query
            "SELECT e.id, jb.key, jb.value, j.key AS jkey, j.value AS jval "
            "FROM s113_tz_events e, "
            "jsonb_each(e.meta) AS jb(key, value), "
            "json_each(e.meta::json) AS j(key, value) "
            "WHERE jb.key = j.key ORDER BY e.id, jb.key",
            # Exact S10 s10_10_json_jsonb_array_elements query
            "SELECT e.id, ae.elem AS j_elem, aeb.elem AS jb_elem, ae.ord "
            "FROM s113_tz_events e, "
            "json_array_elements((e.meta->'arr')::json) WITH ORDINALITY AS ae(elem, ord), "
            "jsonb_array_elements(e.meta->'arr') WITH ORDINALITY AS aeb(elem, ord2) "
            "WHERE ae.ord = aeb.ord2 ORDER BY e.id, ae.ord",
            # Direct column jsonb::json canonical rendering
            "SELECT id, meta::json, CAST(meta AS json) FROM s113_tz_events ORDER BY id",
            # NULL jsonb::json
            "SELECT (NULL::jsonb)::json, (meta->'missing')::json FROM s113_tz_events WHERE id = 1",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pgwire_parity(sql)

    def test_02_direct_ast_pow_and_abs(self) -> None:
        files_lisp = " ".join(f'"{rel}"' for rel in _LOAD_PREFIX_FILES)
        script = f"""
(dolist (rel '({files_lisp}))
  (load (concatenate 'string "{REPO_ROOT}/" rel)))

(in-package #:asql.exec)

(let ((ec (make-ectx)))
  (let ((*sql-dialect* :postgres))
    (flet ((ev (e) (eval-expr e ec))
           (ev-err (e)
             (handler-case (progn (eval-expr e ec) :no-error)
               (sql-runtime-error (c) (list (asql-error-code c) (asql-error-message c))))))
      (assert (eql (ev (make-binary-expr :op :pow :left (make-lit-expr :value 2) :right (make-lit-expr :value 10))) 1024))
      (assert (eql (ev (make-binary-expr :op :pow :left (make-lit-expr :value -2) :right (make-lit-expr :value 3))) -8))
      (assert (eql (ev (make-binary-expr :op :pow :left (make-lit-expr :value 2) :right (make-lit-expr :value 0))) 1))
      (assert (< (abs (- (ev (make-binary-expr :op :pow :left (make-lit-expr :value 2) :right (make-lit-expr :value 0.5d0)))
                         (sqrt 2.0d0)))
                 1.0d-12))
      (assert (string= (first (ev-err (make-binary-expr :op :pow :left (make-lit-expr :value 0) :right (make-lit-expr :value -1)))) "2201F"))
      (assert (string= (first (ev-err (make-binary-expr :op :pow :left (make-lit-expr :value -2) :right (make-lit-expr :value 0.5d0)))) "2201F"))
      (assert (string= (first (ev-err (make-binary-expr :op :pow :left (make-lit-expr :value 1.0d308) :right (make-lit-expr :value 2)))) "22003"))
      (assert (sql-null-p (ev (make-binary-expr :op :pow :left (make-lit-expr :value +sql-null+) :right (make-lit-expr :value 2)))))
      (assert (sql-null-p (ev (make-binary-expr :op :pow :left (make-lit-expr :value 2) :right (make-lit-expr :value +sql-null+)))))
      (assert (string= (ev (make-binary-expr :op :pow :left (make-lit-expr :value "NaN") :right (make-lit-expr :value 2))) "NaN"))
      (assert (eql (ev (make-binary-expr :op :pow :left (make-lit-expr :value "NaN") :right (make-lit-expr :value 0))) 1))

      (assert (eql (ev (make-unary-expr :op :abs :arg (make-lit-expr :value -42))) 42))
      (assert (eql (ev (make-unary-expr :op :abs :arg (make-lit-expr :value 42))) 42))
      (assert (eql (ev (make-unary-expr :op :abs :arg (make-lit-expr :value -3.5d0))) 3.5d0))
      (assert (eql (ev (make-unary-expr :op :abs :arg (make-lit-expr :value -0.0d0))) 0.0d0))
      (assert (string= (ev (make-unary-expr :op :abs :arg (make-lit-expr :value "NaN"))) "NaN"))
      (assert (string= (ev (make-unary-expr :op :abs :arg (make-lit-expr :value "-Infinity"))) "Infinity"))
      (assert (string= (ev (make-unary-expr :op :abs :arg (make-lit-expr :value "Infinity"))) "Infinity"))
      (assert (string= (ev (make-unary-expr :op :abs :arg (make-lit-expr :value "-123.450"))) "123.450"))
      (assert (string= (ev (make-unary-expr :op :abs :arg (make-lit-expr :value "-1.5e2"))) "150"))
      (assert (string= (ev (make-unary-expr :op :abs :arg (make-lit-expr :value "-0.00"))) "0.00"))
      (assert (string= (first (ev-err (make-unary-expr :op :abs :arg (make-lit-expr :value -9223372036854775808)))) "22003"))
      (assert (string= (first (ev-err (make-unary-expr :op :abs :arg (make-cast-expr :arg (make-lit-expr :value -2147483648) :type "int4")))) "22003"))
      (assert (string= (first (ev-err (make-unary-expr :op :abs :arg (make-cast-expr :arg (make-lit-expr :value -32768) :type "int2")))) "22003"))
      (assert (sql-null-p (ev (make-unary-expr :op :abs :arg (make-lit-expr :value +sql-null+)))))))
  (let ((*sql-dialect* :sqlite))
    (flet ((ev-err (e)
             (handler-case (progn (eval-expr e ec) :no-error)
               (sql-runtime-error (c) (asql-error-message c)))))
      (assert (string= (ev-err (make-binary-expr :op :pow :left (make-lit-expr :value 2) :right (make-lit-expr :value 3)))
                       "unknown operator :POW"))
      (assert (string= (ev-err (make-unary-expr :op :abs :arg (make-lit-expr :value -1)))
                       "unknown unary operator :ABS"))))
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
