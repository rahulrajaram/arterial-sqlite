#!/usr/bin/env python3
"""W27 S93 tests for TX/SAVEPOINT recovery (simple + extended) and PR #28 pgwire notes."""
from __future__ import annotations

from decimal import Decimal
import os
import pathlib
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = (
    os.environ.get("ARTERIAL_BIN")
    or shutil.which("arterial")
    or "/fast/tmp/arterial-c56/arterial"
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _resolve_pg() -> tuple[str | None, str | None]:
    pg_bin = os.environ.get("PG_BIN")
    if not pg_bin:
        found = shutil.which("initdb")
        pg_bin = os.path.dirname(os.path.realpath(found)) if found else None
    pg_lib = os.environ.get("PG_LIB")
    return pg_bin, pg_lib


def _extended_exec(
    client: pg_oracle.PgWireClient,
    sql: str,
    *,
    stmt_name: str = "",
    portal_name: str = "",
    param_oids: list[int] | None = None,
    result_formats: list[int] | None = None,
) -> dict[str, object]:
    """Send Parse + Bind + Describe(P) + Execute + Sync and collect wire outcomes."""
    oids = param_oids or []
    rfmts = result_formats or []
    parse_payload = (
        stmt_name.encode("utf-8")
        + b"\x00"
        + sql.encode("utf-8")
        + b"\x00"
        + struct.pack("!H", len(oids))
        + b"".join(struct.pack("!I", oid) for oid in oids)
    )
    bind_payload = (
        portal_name.encode("utf-8")
        + b"\x00"
        + stmt_name.encode("utf-8")
        + b"\x00"
        + struct.pack("!HH", 0, 0)
        + struct.pack("!H", len(rfmts))
        + b"".join(struct.pack("!H", f) for f in rfmts)
    )
    client._send_msg(b"P", parse_payload)
    client._send_msg(b"B", bind_payload)
    client._send_msg(b"D", b"P" + portal_name.encode("utf-8") + b"\x00")
    client._send_msg(b"E", portal_name.encode("utf-8") + b"\x00" + struct.pack("!I", 0))
    client._send_msg(b"S", b"")
    return _read_until_ready(client)


def _read_until_ready(client: pg_oracle.PgWireClient) -> dict[str, object]:
    col_oids: list[int] = []
    columns: list[str] = []
    rows: list[list[str | None]] = []
    raw_rows: list[list[bytes | None]] = []
    sqlstate: str | None = None
    error_message: str | None = None
    command_tag: str | None = None
    tags_seen: list[bytes] = []
    while True:
        tag, payload = client._recv_msg()
        tags_seen.append(tag)
        if tag == b"T":
            ncols = struct.unpack("!H", payload[:2])[0]
            off = 2
            columns = []
            col_oids = []
            for _ in range(ncols):
                end = payload.index(b"\x00", off)
                columns.append(payload[off:end].decode("utf-8"))
                off = end + 1
                _tbl_oid, _attnum, type_oid, _typlen, _typmod, _fmt = struct.unpack(
                    "!IhIhih", payload[off : off + 18]
                )
                col_oids.append(type_oid)
                off += 18
        elif tag == b"D":
            ncols = struct.unpack("!H", payload[:2])[0]
            off = 2
            row_txt: list[str | None] = []
            row_bin: list[bytes | None] = []
            for _ in range(ncols):
                flen = struct.unpack("!i", payload[off : off + 4])[0]
                off += 4
                if flen == -1:
                    row_txt.append(None)
                    row_bin.append(None)
                else:
                    raw = payload[off : off + flen]
                    row_bin.append(raw)
                    row_txt.append(raw.decode("utf-8", errors="replace"))
                    off += flen
            rows.append(row_txt)
            raw_rows.append(row_bin)
        elif tag == b"C":
            command_tag = payload.rstrip(b"\x00").decode("utf-8", errors="replace")
        elif tag == b"E":
            fields = pg_oracle._parse_error_fields(payload)
            sqlstate = fields.get("C")
            error_message = fields.get("M")
        elif tag == b"Z":
            client.tx_status = payload.decode("ascii")
            break
    return {
        "columns": columns,
        "col_oids": col_oids,
        "rows": rows,
        "raw_rows": raw_rows,
        "sqlstate": sqlstate,
        "error_message": error_message,
        "command_tag": command_tag,
        "tx_status": client.tx_status,
        "tags_seen": tags_seen,
    }


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestW27S93Pgwire(unittest.TestCase):
    tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_proc: subprocess.Popen[bytes] | None = None
    art: pg_oracle.PgWireClient | None = None
    pg_dir: str | None = None
    pg_bin: str | None = None
    pg_env: dict[str, str] | None = None
    pg: pg_oracle.PgWireClient | None = None

    @classmethod
    def setUpClass(cls) -> None:
        pg_bin, pg_lib = _resolve_pg()
        if not pg_bin or not os.path.isfile(os.path.join(pg_bin, "initdb")):
            raise unittest.SkipTest("PostgreSQL 17 binaries unavailable (set PG_BIN)")
        cls.pg_bin = pg_bin
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s93_", dir="/fast/tmp")

        cls.art_proc, art_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.tmpdir.name, "art.db")
        )
        cls.art = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            art_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

        cls.pg_dir = os.path.join(cls.tmpdir.name, "pgdata")
        cls.pg_env = os.environ.copy()
        cls.pg_env["LC_ALL"] = "C"
        if pg_lib:
            existing = cls.pg_env.get("LD_LIBRARY_PATH", "")
            cls.pg_env["LD_LIBRARY_PATH"] = f"{pg_lib}:{existing}" if existing else pg_lib
        subprocess.run(
            [
                os.path.join(pg_bin, "initdb"),
                "-D",
                cls.pg_dir,
                "-U",
                pg_oracle.PG_DEFAULT_USER,
                "--auth=trust",
                "-E",
                "UTF8",
                "--locale=C",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        pg_port = pg_oracle._pick_free_port()
        subprocess.run(
            [
                os.path.join(pg_bin, "pg_ctl"),
                "-D",
                cls.pg_dir,
                "-l",
                os.path.join(cls.tmpdir.name, "pg.log"),
                "-o",
                f"-p {pg_port} -k {cls.tmpdir.name} -h 127.0.0.1",
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
        )
        cls.pg = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        for client in (cls.art, cls.pg):
            if client is not None:
                client.close()
        if cls.art_proc is not None:
            cls.art_proc.terminate()
            try:
                cls.art_proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls.art_proc.kill()
                cls.art_proc.wait(timeout=5)
            if cls.art_proc.stdout is not None:
                cls.art_proc.stdout.close()
            if cls.art_proc.stderr is not None:
                cls.art_proc.stderr.close()
        if cls.pg_dir and cls.pg_bin and cls.pg_env:
            subprocess.run(
                [os.path.join(cls.pg_bin, "pg_ctl"), "-D", cls.pg_dir, "stop", "-m", "fast"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()

    def _both_simple(
        self, sql: str, *, check_rows: bool = True, check_tag: bool = False
    ) -> tuple[dict[str, object], dict[str, object]]:
        assert self.pg is not None and self.art is not None
        pg_res = self.pg.simple_query(sql)
        art_res = self.art.simple_query(sql)
        self.assertEqual(art_res["sqlstate"], pg_res["sqlstate"], f"sqlstate mismatch on {sql}: pg={pg_res} art={art_res}")
        self.assertEqual(art_res["tx_status"], pg_res["tx_status"], f"tx_status mismatch on {sql}: pg={pg_res} art={art_res}")
        if check_rows:
            self.assertEqual(art_res["rows"], pg_res["rows"], f"rows mismatch on {sql}: pg={pg_res} art={art_res}")
        if check_tag:
            self.assertEqual(art_res.get("command_tag"), pg_res.get("command_tag"), f"tag mismatch on {sql}: pg={pg_res} art={art_res}")
        return pg_res, art_res

    def test_simple_query_savepoint_and_failed_tx_parity(self) -> None:
        for ddl in (
            "DROP TABLE IF EXISTS s93_tx",
            "CREATE TABLE s93_tx (id INT PRIMARY KEY, tag TEXT)",
        ):
            self._both_simple(ddl)

        steps = [
            ("BEGIN", True),
            ("INSERT INTO s93_tx VALUES (1, 'keep')", True),
            ("SAVEPOINT sp1", True),
            ("INSERT INTO s93_tx VALUES (2, 'rolled_back')", True),
            ("SELECT 1 / 0", False),
            ("SELECT * FROM s93_tx", False),
            ("SAVEPOINT sp2", False),
            ("RELEASE SAVEPOINT sp1", False),
            ("RELEASE sp1", False),
            ("ROLLBACK TO SAVEPOINT nonexistent", False),
            ("/* lead comment */ ROLLBACK TO SAVEPOINT sp1", True),
            ("SAVEPOINT sp2", True),
            ("INSERT INTO s93_tx VALUES (3, 'drop_sp2')", True),
            ("ROLLBACK TRANSACTION TO sp2", True),
            ("INSERT INTO s93_tx VALUES (4, 'final')", True),
            ("COMMIT", True),
            ("SELECT id, tag FROM s93_tx ORDER BY id", False),
        ]
        for sql, check_tag in steps:
            self._both_simple(sql, check_tag=check_tag)

        # COMMIT inside an aborted transaction rolls back uncommitted work with tag ROLLBACK -> tx='I'
        self._both_simple("BEGIN", check_tag=True)
        self._both_simple("INSERT INTO s93_tx VALUES (99, 'abort_commit')", check_tag=True)
        self._both_simple("SELECT 1 / 0")
        self._both_simple("COMMIT", check_tag=True)
        self._both_simple("SELECT id, tag FROM s93_tx ORDER BY id")

        # Multi-statement simple queries inside a failed transaction
        self._both_simple("BEGIN", check_tag=True)
        self._both_simple("INSERT INTO s93_tx VALUES (100, 'multi_abort')", check_tag=True)
        self._both_simple("SELECT 1 / 0")
        self._both_simple("COMMIT; SELECT 1")
        self._both_simple("SELECT id, tag FROM s93_tx ORDER BY id")

        self._both_simple("BEGIN", check_tag=True)
        self._both_simple("INSERT INTO s93_tx VALUES (101, 'keep_sp')", check_tag=True)
        self._both_simple("SAVEPOINT sp_multi", check_tag=True)
        self._both_simple("INSERT INTO s93_tx VALUES (102, 'drop_sp')", check_tag=True)
        self._both_simple("SELECT 1 / 0")
        self._both_simple("ROLLBACK TO sp_multi; SELECT 1")
        self._both_simple("COMMIT", check_tag=True)
        self._both_simple("SELECT id, tag FROM s93_tx ORDER BY id")

    def test_extended_query_savepoint_and_failed_tx_parity(self) -> None:
        assert self.pg is not None and self.art is not None
        for ddl in (
            "DROP TABLE IF EXISTS s93_ext_tx",
            "CREATE TABLE s93_ext_tx (id INT PRIMARY KEY, v TEXT)",
        ):
            self._both_simple(ddl)

        def both_ext(sql: str, *, stmt_name: str = "", portal_name: str = "") -> None:
            assert self.pg is not None and self.art is not None
            pg_res = _extended_exec(self.pg, sql, stmt_name=stmt_name, portal_name=portal_name)
            art_res = _extended_exec(self.art, sql, stmt_name=stmt_name, portal_name=portal_name)
            self.assertEqual(art_res["sqlstate"], pg_res["sqlstate"], f"ext sqlstate mismatch on {sql}: pg={pg_res} art={art_res}")
            self.assertEqual(art_res["tx_status"], pg_res["tx_status"], f"ext tx_status mismatch on {sql}: pg={pg_res} art={art_res}")
            self.assertEqual(art_res["command_tag"], pg_res["command_tag"], f"ext tag mismatch on {sql}: pg={pg_res} art={art_res}")
            self.assertEqual(art_res["rows"], pg_res["rows"], f"ext rows mismatch on {sql}: pg={pg_res} art={art_res}")

        both_ext("BEGIN")
        both_ext("INSERT INTO s93_ext_tx VALUES (1, 'a')")
        both_ext("SAVEPOINT sp1")
        both_ext("INSERT INTO s93_ext_tx VALUES (2, 'b')")

        # Prepare a query BEFORE the transaction aborts, then execute it AFTER abort.
        for client in (self.pg, self.art):
            client._send_msg(b"P", b"pre_sel\x00SELECT id FROM s93_ext_tx ORDER BY id\x00\x00\x00")
            client._send_msg(b"S", b"")
            res = _read_until_ready(client)
            self.assertIsNone(res["sqlstate"])
            self.assertEqual(res["tx_status"], "T")

        both_ext("SELECT 1 / 0")

        # Parse of non-tx-control statements inside failed TX fails with 25P02 -> 'E'
        for bad_sql in ("SELECT 1", "SAVEPOINT sp2", "RELEASE SAVEPOINT sp1"):
            for client in (self.pg, self.art):
                client._send_msg(b"P", b"\x00" + bad_sql.encode("utf-8") + b"\x00\x00\x00")
                client._send_msg(b"S", b"")
                res = _read_until_ready(client)
                self.assertEqual(res["sqlstate"], "25P02", f"expected 25P02 for Parse({bad_sql}): {res}")
                self.assertEqual(res["tx_status"], "E")

        # Executing the pre-parsed statement inside failed TX also fails with 25P02 -> 'E'
        for client in (self.pg, self.art):
            client._send_msg(b"B", b"\x00pre_sel\x00\x00\x00\x00\x00\x00\x00")
            client._send_msg(b"E", b"\x00" + struct.pack("!I", 0))
            client._send_msg(b"S", b"")
            res = _read_until_ready(client)
            self.assertEqual(res["sqlstate"], "25P02", res)
            self.assertEqual(res["tx_status"], "E")

        # Invalid savepoint via extended query raises 3B001 and keeps tx_status='E'
        both_ext("ROLLBACK TO SAVEPOINT missing_sp")

        # Valid ROLLBACK TO SAVEPOINT via extended query clears failed_tx -> tx_status='T'
        both_ext("ROLLBACK TO SAVEPOINT sp1")

        # Post-recovery DML and COMMIT succeed
        both_ext("INSERT INTO s93_ext_tx VALUES (3, 'c')")
        both_ext("COMMIT")
        both_ext("SELECT id, v FROM s93_ext_tx ORDER BY id")

        # Multi-statement strings in Extended query inside failed TX must fail closed
        both_ext("BEGIN")
        both_ext("SAVEPOINT sp_ext_multi")
        both_ext("INSERT INTO s93_ext_tx VALUES (999, 'must_not_commit')")
        # Pre-parse a multi-statement COMMIT; SELECT 1 before TX fails (on Arterial; PG rejects multi-stmt Parse)
        self.art._send_msg(b"P", b"pre_multi_commit\x00COMMIT; SELECT 1\x00\x00\x00")
        self.art._send_msg(b"S", b"")
        pre_res = _read_until_ready(self.art)
        self.assertIsNone(pre_res["sqlstate"])

        both_ext("SELECT 1 / 0")

        for multi_sql in ("COMMIT; SELECT 1", "ROLLBACK TO sp_ext_multi; SELECT 1"):
            for client in (self.pg, self.art):
                client._send_msg(b"P", b"\x00" + multi_sql.encode("utf-8") + b"\x00\x00\x00")
                client._send_msg(b"S", b"")
                res = _read_until_ready(client)
                self.assertIsNotNone(res["sqlstate"], f"expected error on extended multi-stmt {multi_sql}: {res}")
                self.assertEqual(res["tx_status"], "E")

        self.art._send_msg(b"B", b"\x00pre_multi_commit\x00\x00\x00\x00\x00\x00\x00")
        self.art._send_msg(b"E", b"\x00" + struct.pack("!I", 0))
        self.art._send_msg(b"S", b"")
        exec_multi = _read_until_ready(self.art)
        self.assertEqual(exec_multi["sqlstate"], "25P02", exec_multi)
        self.assertEqual(exec_multi["tx_status"], "E")

        both_ext("ROLLBACK")
        both_ext("SELECT id, v FROM s93_ext_tx ORDER BY id")

    def test_pr28_float4_oids_and_2p23_formatting(self) -> None:
        assert self.pg is not None and self.art is not None
        for ddl in (
            "DROP TABLE IF EXISTS s93_f4",
            "CREATE TABLE s93_f4 (r REAL, f FLOAT4)",
            "INSERT INTO s93_f4 VALUES (8388608, 16777216), (8388607, 1000000), (-8388608, 1.5)",
        ):
            self._both_simple(ddl)

        self._both_simple("SELECT r, f FROM s93_f4 ORDER BY r")
        self._both_simple("SELECT -r, +f FROM s93_f4 ORDER BY r")
        self._both_simple(
            "SELECT 8388607.0::real, 8388608.0::real, -8388608.0::real, (-8388608)::real, 16777216::real, 1000000.0::real"
        )

        # Verify RowDescription reports OID 700 (float4) for real/float4 table columns and unary -real
        pg_ext = _extended_exec(self.pg, "SELECT r, f, -r FROM s93_f4 ORDER BY r LIMIT 1")
        art_ext = _extended_exec(self.art, "SELECT r, f, -r FROM s93_f4 ORDER BY r LIMIT 1")
        self.assertEqual(pg_ext["col_oids"], [700, 700, 700])
        self.assertEqual(art_ext["col_oids"], [700, 700, 700])
        self.assertEqual(art_ext["rows"], pg_ext["rows"])

        # Binary format check for float4 column
        pg_bin = _extended_exec(self.pg, "SELECT r FROM s93_f4 WHERE r = 16777216 OR f = 16777216", result_formats=[1])
        art_bin = _extended_exec(self.art, "SELECT r FROM s93_f4 WHERE r = 16777216 OR f = 16777216", result_formats=[1])
        self.assertEqual(art_bin["raw_rows"], pg_bin["raw_rows"])

        # extra_float_digits = 0 parity on float4 >= 2^23
        self._both_simple("SET extra_float_digits = 0")
        self._both_simple("SELECT r, f FROM s93_f4 ORDER BY r")
        self._both_simple("SET extra_float_digits = 1")

    def test_pr28_pg_temp_lookup_and_cte_int_numeric_env(self) -> None:
        assert self.pg is not None and self.art is not None
        # Unit check for pg-find-db-table recognizing pg_temp alongside temp
        lisp_check = (
            '(load "'
            + str(REPO_ROOT / "load.lisp")
            + '") '
            '(let* ((db (asql.exec:open-db ":memory:")) '
            '       (tbl (progn (asql.exec:execute-sql db "CREATE TEMP TABLE s93_t (b bool, r real)") '
            '                   (asql.pgwire::pg-find-db-table db "s93_t" "pg_temp"))) '
            '       (tbl2 (asql.pgwire::pg-find-db-table db "s93_t" "temp")) '
            '       (miss (asql.pgwire::pg-find-db-table db "s93_t" "public"))) '
            '  (assert (and tbl (eq tbl tbl2) (null miss))) '
            '  (assert (= 700 (asql.pgwire::pg-colinfo-oid-hint "real"))) '
            '  (assert (= 700 (asql.pgwire::pg-colinfo-oid-hint "float4"))) '
            '  (princ "PG_TEMP_OK") (terpri))'
        )
        proc = subprocess.run(
            [DEFAULT_ARTERIAL, "eval", "-p", lisp_check],
            cwd=str(REPO_ROOT),
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn("PG_TEMP_OK", proc.stdout)

        # Wire check on TEMP table for bool + real OIDs/formatting
        self._both_simple("CREATE TEMP TABLE s93_wire_tmp (flag bool, r real)")
        self._both_simple("INSERT INTO s93_wire_tmp VALUES (true, 8388608)")
        pg_tmp = _extended_exec(self.pg, "SELECT flag, r FROM s93_wire_tmp")
        art_tmp = _extended_exec(self.art, "SELECT flag, r FROM s93_wire_tmp")
        art_temp_schema = _extended_exec(self.art, "SELECT flag, r FROM temp.s93_wire_tmp")
        self.assertEqual(pg_tmp["col_oids"], [16, 700])
        self.assertEqual(art_tmp["col_oids"], [16, 700])
        self.assertEqual(art_tmp["rows"], pg_tmp["rows"])
        self.assertEqual(art_temp_schema["col_oids"], [16, 700])
        self.assertEqual(art_temp_schema["rows"], pg_tmp["rows"])

        # pg-col-int-or-numeric-p consulting cte-env (without leaking shadowed float8 CTEs)
        for ddl in (
            "DROP TABLE IF EXISTS s93_int_tbl",
            "DROP TABLE IF EXISTS s93_num_tbl",
            "CREATE TABLE s93_int_tbl (a int)",
            "CREATE TABLE s93_num_tbl (a numeric(10, 2))",
            "INSERT INTO s93_int_tbl VALUES (1)",
            "INSERT INTO s93_num_tbl VALUES (1)",
        ):
            self._both_simple(ddl)

        for sql in (
            "WITH c AS (SELECT a FROM s93_int_tbl) SELECT avg(a) FROM c",
            "WITH c AS (SELECT 1::int AS a) SELECT avg(a) FROM c",
            "WITH c AS (VALUES (1)) SELECT avg(column1) FROM c",
            "WITH c AS (SELECT 1 AS a) SELECT avg(x) FROM (SELECT a AS x FROM c) s",
        ):
            pg_r = self.pg.simple_query(sql)
            art_r = self.art.simple_query(sql)
            self.assertIsNone(pg_r["sqlstate"], pg_r)
            self.assertIsNone(art_r["sqlstate"], art_r)
            art_val = art_r["rows"][0][0]
            pg_val = pg_r["rows"][0][0]
            assert art_val is not None and pg_val is not None
            self.assertIn(".", art_val, f"expected numeric avg scale for {sql}, got {art_val!r}")
            self.assertEqual(Decimal(art_val), Decimal(pg_val), f"avg mismatch for {sql}")

        # Shadowing int/numeric base tables with float8 / unscaled CTE must not leak
        self._both_simple("WITH s93_int_tbl AS (SELECT 1.5::float8 AS a) SELECT avg(a) FROM s93_int_tbl")
        self._both_simple("WITH s93_num_tbl AS (SELECT 1 AS a) SELECT a FROM s93_num_tbl")

        # Subquery setops (2-way and chained) must check both operands for int/numeric vs float8
        self._both_simple("SELECT avg(a) FROM (SELECT 1 AS a UNION ALL SELECT 1.5::float8 AS a) s")
        self._both_simple(
            "SELECT avg(a) FROM (SELECT 1 AS a UNION ALL SELECT 2 AS a UNION ALL SELECT 1.5::float8 AS a) s"
        )
        pg_setop_int = self.pg.simple_query("SELECT avg(a) FROM (SELECT 1 AS a UNION ALL SELECT 2 AS a) s")
        art_setop_int = self.art.simple_query("SELECT avg(a) FROM (SELECT 1 AS a UNION ALL SELECT 2 AS a) s")
        self.assertIsNone(pg_setop_int["sqlstate"])
        self.assertIsNone(art_setop_int["sqlstate"])
        self.assertEqual(Decimal(art_setop_int["rows"][0][0]), Decimal(pg_setop_int["rows"][0][0]))
        self.assertIn(".", art_setop_int["rows"][0][0])
        self.assertEqual(len(art_setop_int["rows"][0][0].split(".")[1]), 16)


if __name__ == "__main__":
    unittest.main()
