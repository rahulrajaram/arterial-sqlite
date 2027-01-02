#!/usr/bin/env python3
"""Wave 54 (S265): PostgreSQL BIT / VARBIT / BIT VARYING cast semantics."""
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


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW54S265Operators(unittest.TestCase):
    workdir: str = ""
    pgdata: str = ""
    artdb: str = ""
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w54_s265_", dir=base_tmp)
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
                capture_output=True,
                timeout=PG_SERVER_STOP_TIMEOUT_S,
            )
        if cls.workdir and os.path.isdir(cls.workdir):
            shutil.rmtree(cls.workdir, ignore_errors=True)

    def _assert_pg_parity(self, sql: str) -> None:
        pg = self.pg_client.simple_query(sql)
        art = self.art_client.simple_query(sql)
        self.assertEqual(
            art["sqlstate"],
            pg["sqlstate"],
            f"SQLSTATE mismatch for {sql}: PG={pg} vs ART={art}",
        )
        if pg["sqlstate"] is None:
            self.assertEqual(
                art["rows"],
                pg["rows"],
                f"Rows mismatch for {sql}: PG={pg['rows']} vs ART={art['rows']}",
            )

    def test_varbit_and_bit_casts_parity(self) -> None:
        queries = [
            "SELECT '101'::varbit",
            "SELECT ''::varbit",
            "SELECT 'B101'::varbit",
            "SELECT 'b101'::varbit",
            "SELECT 'X1a'::varbit",
            "SELECT 'x1A'::varbit",
            "SELECT 'x'::varbit",
            "SELECT 'b'::varbit",
            "SELECT '101'::pg_catalog.varbit",
            "SELECT '101'::bit",
            "SELECT '1'::bit",
            "SELECT '0'::bit",
            "SELECT ''::bit",
            "SELECT 'B'::bit",
            "SELECT 'X'::bit",
            "SELECT NULL::varbit",
            "SELECT NULL::bit",
            "SELECT 5::bit",
            "SELECT 4::bit",
            "SELECT (-5)::bit",
            "SELECT X'1a'::varbit",
            "SELECT X'1a'::bit",
            "SELECT X'0000000000000001'::varbit",
            "SELECT ('101'::varbit)::text",
            "SELECT ('101'::bit)::text",
            "SELECT ('1'::bit)::int",
            "SELECT ('1'::bit)::int8",
            "SELECT pg_typeof('101'::varbit)",
            "SELECT pg_typeof('101'::bit)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self._assert_pg_parity(sql)

    def test_bit_varbit_errors_parity(self) -> None:
        queries = [
            "SELECT '102'::varbit",
            "SELECT 'abc'::varbit",
            "SELECT ' 101 '::varbit",
            "SELECT '1 0 1'::varbit",
            "SELECT 'x1g'::varbit",
            "SELECT 'B102'::varbit",
            "SELECT '102'::bit",
            "SELECT '01'::char(4)::varbit",
            "SELECT '01'::char(4)::bit",
            "SELECT 5::varbit",
            "SELECT 5::smallint::bit",
            "SELECT 5.0::float8::bit",
            "SELECT 5.0::numeric::bit",
            "SELECT true::bit",
            "SELECT true::varbit",
            "SELECT E'\\\\x01'::bytea::varbit",
            "SELECT '{\"a\":1}'::json::varbit",
            "SELECT '{\"a\":1}'::jsonb::varbit",
            "SELECT ('1'::bit)::int2",
            "SELECT ('101'::varbit)::int",
            "SELECT ('101'::varbit)::int8",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self._assert_pg_parity(sql)

    def test_union_varbit_arrays_and_rows_parity(self) -> None:
        queries = [
            (
                "select x from (values (array['10'::varbit]), (array['11'::varbit])) _(x) "
                "union select x from (values (array['10'::varbit]), (array['01'::varbit])) _(x) "
                "order by x"
            ),
            (
                "select x from (values (row('10'::varbit)), (row('11'::varbit))) _(x) "
                "union select x from (values (row('10'::varbit)), (row('01'::varbit])) _(x) "
                "order by x"
            ),
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self._assert_pg_parity(sql)

    def test_typmod_helpers_direct(self) -> None:
        # src/sql/parser.lisp currently strips typmod on BIT/VARBIT and does not
        # combine `BIT VARYING`; test the operators.lisp helpers directly so
        # padding, truncation, int->bit width, and 22023/22003 bounds are covered.
        lisp = r'''
(let ((asql.util:*sql-dialect* :postgres))
  (flet ((assert-eq (label got exp)
           (unless (equal got exp)
             (error "~A: expected ~S got ~S" label exp got)))
         (assert-err (label fn exp-code)
           (let ((code nil))
             (handler-case (funcall fn)
               (asql.util:sql-runtime-error (e)
                 (setq code (asql.util:asql-error-code e))))
             (unless (equal code exp-code)
               (error "~A: expected SQLSTATE ~S got ~S" label exp-code code)))))
    (assert-eq "pad bit(5)"
               (asql.exec::%pg-cast-bit nil "101" "BIT(5)" nil) "10100")
    (assert-eq "trunc bit(2)"
               (asql.exec::%pg-cast-bit nil "101" "BIT(2)" nil) "10")
    (assert-eq "bare bit"
               (asql.exec::%pg-cast-bit nil "101" "BIT" nil) "1")
    (assert-eq "empty bit(4)"
               (asql.exec::%pg-cast-bit nil "" "BIT(4)" nil) "0000")
    (assert-eq "varbit(5) no pad"
               (asql.exec::%pg-cast-bit nil "101" "VARBIT(5)" nil) "101")
    (assert-eq "varbit(4) trunc"
               (asql.exec::%pg-cast-bit nil "101010" "VARBIT(4)" nil) "1010")
    (assert-eq "bit varying(4) trunc"
               (asql.exec::%pg-cast-bit nil "101010" "BIT VARYING(4)" nil) "1010")
    (assert-eq "hex pad bit(12)"
               (asql.exec::%pg-cast-bit nil "x1A" "BIT(12)" nil) "000110100000")
    (assert-eq "hex trunc bit(6)"
               (asql.exec::%pg-cast-bit nil "x1a" "BIT(6)" nil) "000110")
    (assert-eq "pg_catalog.bit varying(3)"
               (asql.exec::%pg-cast-bit nil "1011" "pg_catalog.bit varying(3)" nil) "101")
    (assert-eq "int 5::bit(8)"
               (asql.exec::%pg-cast-bit nil 5 "BIT(8)" nil) "00000101")
    (assert-eq "int 5::bit(2)"
               (asql.exec::%pg-cast-bit nil 5 "BIT(2)" nil) "01")
    (assert-eq "int -5::bit(8)"
               (asql.exec::%pg-cast-bit nil -5 "BIT(8)" nil) "11111011")
    (assert-eq "int 5::bit(40)"
               (asql.exec::%pg-cast-bit nil 5 "BIT(40)" nil)
               "0000000000000000000000000000000000000101")
    (assert-eq "int -5::bit(40)"
               (asql.exec::%pg-cast-bit nil -5 "BIT(40)" nil)
               "1111111111111111111111111111111111111011")
    (assert-eq "bit(5)->int"
               (asql.exec::%pg-cast-bit-to-int "10100" :bit "INT4") 20)
    (assert-eq "bit(32) -1->int"
               (asql.exec::%pg-cast-bit-to-int "11111111111111111111111111111111" :bit "INT4") -1)
    (assert-eq "bit(32) min->int"
               (asql.exec::%pg-cast-bit-to-int "10000000000000000000000000000000" :bit "INT4") -2147483648)
    (assert-eq "bit(64) min->int8"
               (asql.exec::%pg-cast-bit-to-int
                (concatenate 'string "1" (make-string 63 :initial-element #\0))
                :bit "INT8")
               -9223372036854775808)
    (assert-eq "bit(1) 1->int"
               (asql.exec::%pg-cast-bit-to-int "1" :bit "INT4") 1)
    (assert-eq "bit(5)[] not scalar"
               (asql.exec::%pg-parse-bit-cast-type "BIT(5)[]") nil)
    (assert-err "bit(0)" (lambda () (asql.exec::%pg-cast-bit nil "1" "BIT(0)" nil)) "22023")
    (assert-err "bit(-1)" (lambda () (asql.exec::%pg-cast-bit nil "1" "BIT(-1)" nil)) "22023")
    (assert-err "varbit(0)" (lambda () (asql.exec::%pg-cast-bit nil "1" "VARBIT(0)" nil)) "22023")
    (assert-err "bit varying(-2)" (lambda () (asql.exec::%pg-cast-bit nil "1" "BIT VARYING(-2)" nil)) "22023")
    (assert-err "null::bit(0)" (lambda () (asql.exec::%pg-cast-bit nil asql.exec::+sql-null+ "BIT(0)" nil)) "22023")
    (assert-err "varbit(83886081)" (lambda () (asql.exec::%pg-cast-bit nil "1" "VARBIT(83886081)" nil)) "22023")
    (assert-err "bit(33)->int4" (lambda () (asql.exec::%pg-cast-bit-to-int (make-string 33 :initial-element #\0) :bit "INT4")) "22003")
    (assert-err "bit(65)->int8" (lambda () (asql.exec::%pg-cast-bit-to-int (make-string 65 :initial-element #\0) :bit "INT8")) "22003")
    (assert-err "varbit->int4" (lambda () (asql.exec::%pg-cast-bit-to-int "101" :varbit "INT4")) "42846")
    (assert-err "bit->int2" (lambda () (asql.exec::%pg-cast-bit-to-int "1" :bit "INT2")) "42846")
    (format t "ALL_TYPMOD_ASSERTIONS_OK~%")))
'''
        script = os.path.join(self.workdir, "check_bit_typmod.lisp")
        with open(script, "w", encoding="utf-8") as f:
            f.write(f'(load "{REPO_ROOT / "load.lisp"}")\n')
            f.write(lisp)
        env = os.environ.copy()
        env.pop("ASQL_MODE", None)
        proc = subprocess.run(
            [ARTERIAL_BIN, script],
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(proc.returncode, 0, f"stderr={proc.stderr}\nstdout={proc.stdout}")
        self.assertIn("ALL_TYPMOD_ASSERTIONS_OK", proc.stdout)


if __name__ == "__main__":
    unittest.main()
