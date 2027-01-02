#!/usr/bin/env python3
"""Wave 32 (S124): PGWire TVF composite-type OID inference and
SAVEPOINT/ROLLBACK TO/RELEASE outside transaction blocks (25P01)."""
from __future__ import annotations

import os
import pathlib
import shutil
import signal
import struct
import subprocess
import tempfile
import unittest

from tests.pg_oracle import (
    PG_DEFAULT_DB,
    PG_DEFAULT_HOST,
    PG_DEFAULT_USER,
    PG_SERVER_STOP_TIMEOUT_S,
    PgWireClient,
    _pick_free_port,
    _start_arterial_server,
)

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL") or "arterial"
PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)
PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)


def _start_pg_server(pgdata: str) -> tuple[int, dict[str, str]]:
    env = os.environ.copy()
    if PG_LIB:
        old = env.get("LD_LIBRARY_PATH", "")
        env["LD_LIBRARY_PATH"] = f"{PG_LIB}:{old}" if old else PG_LIB
    subprocess.run(
        [
            os.path.join(PG_BIN, "initdb"),
            "-D",
            pgdata,
            "-U",
            PG_DEFAULT_USER,
            "--auth=trust",
            "--no-sync",
        ],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    port = _pick_free_port()
    subprocess.run(
        [
            os.path.join(PG_BIN, "pg_ctl"),
            "-D",
            pgdata,
            "-o",
            f"-p {port} -k {pgdata} -h {PG_DEFAULT_HOST}",
            "-l",
            os.path.join(pgdata, "pg.log"),
            "-w",
            "start",
        ],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    return port, env


def _eval_lisp_result(form: str) -> str:
    env = os.environ.copy()
    env.pop("ASQL_MODE", None)
    loader = str(REPO_ROOT / "load.lisp")
    script = (
        f'(load "{loader}")\n'
        f'(format t "~%RESULT:~A~%" {form})\n'
    )
    base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
    if not os.path.isdir(base_tmp):
        base_tmp = tempfile.gettempdir()
    fd, path = tempfile.mkstemp(prefix="asql_w32_s124_", suffix=".lisp", dir=base_tmp)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            fh.write(script)
        proc = subprocess.run(
            [ARTERIAL_BIN, path],
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
    finally:
        try:
            os.unlink(path)
        except OSError:
            pass
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial failed (rc={proc.returncode}):\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    for line in proc.stdout.splitlines():
        if line.startswith("RESULT:"):
            return line[len("RESULT:"):]
    raise AssertionError(f"No RESULT: marker in stdout:\n{proc.stdout}")


def _query_col_oids(client: PgWireClient, sql: str) -> tuple[dict, list[int]]:
    client._send_msg(b"Q", sql.encode("utf-8") + b"\x00")
    columns: list[str] | None = None
    oids: list[int] = []
    rows: list[list[str | None]] = []
    sqlstate: str | None = None
    error_message: str | None = None
    while True:
        tag, payload = client._recv_msg()
        if tag == b"T":
            ncols = struct.unpack(">H", payload[:2])[0]
            pos = 2
            columns = []
            oids = []
            for _ in range(ncols):
                end = payload.index(b"\x00", pos)
                columns.append(payload[pos:end].decode("utf-8"))
                pos = end + 1
                # table_oid(4), attnum(2), type_oid(4), typlen(2), typmod(4), fmt(2)
                _tbl, _att, type_oid, _len, _mod, _fmt = struct.unpack(">IhIhih", payload[pos:pos + 18])
                oids.append(type_oid)
                pos += 18
        elif tag == b"D":
            rows.append(payload)
        elif tag == b"E":
            sqlstate = None
            error_message = payload.decode("utf-8", errors="replace")
            pos = 0
            while pos < len(payload) and payload[pos] != 0:
                code = chr(payload[pos])
                end = payload.index(b"\x00", pos + 1)
                val = payload[pos + 1:end].decode("utf-8", errors="replace")
                if code == "C":
                    sqlstate = val
                elif code == "M":
                    error_message = val
                pos = end + 1
        elif tag == b"Z":
            client.tx_status = payload.decode("ascii")
            break
    return {
        "sql": sql,
        "columns": columns,
        "row_count": len(rows),
        "sqlstate": sqlstate,
        "error_message": error_message,
        "tx_status": client.tx_status,
    }, oids


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW32S124PgWire(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w32_s124_", dir=base_tmp)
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

    def _exec_both(self, sql: str) -> tuple[dict, dict]:
        pg_res = self.pg_client.simple_query(sql)
        art_res = self.art_client.simple_query(sql)
        return pg_res, art_res

    def test_01_pg_tvf_col_named_oids_composite_types(self) -> None:
        """Directly verify pg-tvf-col-named-oids resolves registered CREATE TYPE
        composites (unqualified, public-qualified, pg_temp-qualified, missing)."""
        out = _eval_lisp_result(
            """(let ((asql.util:*sql-dialect* :postgres))
                 (let ((db (asql.exec:open-db ":memory:")))
                   (asql.exec:execute-sql db "CREATE TYPE s124_rec AS (flag boolean, doc jsonb, ratio real, label text)")
                   (asql.exec:execute-sql db "CREATE TEMP TYPE s124_trec AS (ok bool, payload jsonb)")
                   (let ((cases '(("SELECT * FROM json_populate_record(NULL::s124_rec, '{}')"
                                   (("flag" . 16) ("doc" . 3802) ("ratio" . 700) ("label" . nil)))
                                  ("SELECT * FROM jsonb_populate_record(NULL::public.s124_rec, '{}')"
                                   (("flag" . 16) ("doc" . 3802) ("ratio" . 700) ("label" . nil)))
                                  ("SELECT * FROM json_populate_recordset(NULL::pg_temp.s124_trec, '[]')"
                                   (("ok" . 16) ("payload" . 3802)))
                                  ("SELECT * FROM jsonb_populate_recordset(NULL::s124_missing, '[]')"
                                   :bail))))
                     (with-output-to-string (s)
                       (dolist (c cases)
                         (let* ((sql (first c))
                                (want (second c))
                                (stmt (first (asql.sql:parse-sql-all sql)))
                                (raw-from (asql.sql:stmt-select-from stmt))
                                (from-item (if (consp raw-from) (first raw-from) raw-from))
                                (got (asql.pgwire::pg-tvf-col-named-oids from-item db)))
                           (unless (equal got want)
                             (format s "FAIL ~S got=~S want=~S|" sql got want))))))))"""
        )
        self.assertEqual(out, "", f"Composite TVF OID failures: {out}")

    def test_02_table_populate_record_oids_pgwire(self) -> None:
        ddl = "CREATE TABLE s124_tbl (flag boolean, doc jsonb, ratio real, label text)"
        pg_ddl, art_ddl = self._exec_both(ddl)
        self.assertIsNone(pg_ddl["sqlstate"], f"PG DDL failed: {pg_ddl}")
        self.assertIsNone(art_ddl["sqlstate"], f"ART DDL failed: {art_ddl}")

        sql = (
            "SELECT * FROM json_populate_record(NULL::s124_tbl, "
            "'{\"flag\": true, \"doc\": {\"a\": 1}, \"ratio\": 1.5, \"label\": \"hi\"}')"
        )
        pg_res, pg_oids = _query_col_oids(self.pg_client, sql)
        art_res, art_oids = _query_col_oids(self.art_client, sql)
        self.assertIsNone(pg_res["sqlstate"], f"PG failed: {pg_res}")
        self.assertIsNone(art_res["sqlstate"], f"ART failed: {art_res}")
        self.assertEqual(
            art_oids,
            pg_oids,
            f"OID mismatch for {sql!r}: ART={art_oids} PG={pg_oids}",
        )
        self.assertEqual(art_oids[0], 16)

    def test_03_savepoint_outside_tx_returns_25p01(self) -> None:
        for sql in (
            "SAVEPOINT sp_out",
            "ROLLBACK TO SAVEPOINT sp_out",
            "RELEASE SAVEPOINT sp_out",
        ):
            with self.subTest(sql=sql):
                pg_res, art_res = self._exec_both(sql)
                self.assertEqual(pg_res["sqlstate"], "25P01")
                self.assertEqual(art_res["sqlstate"], "25P01")
                self.assertEqual(pg_res["tx_status"], "I")
                self.assertEqual(art_res["tx_status"], "I")

        pg_b, art_b = self._exec_both("BEGIN")
        self.assertIsNone(pg_b["sqlstate"])
        self.assertIsNone(art_b["sqlstate"])
        self.assertEqual(pg_b["tx_status"], "T")
        self.assertEqual(art_b["tx_status"], "T")

        for sql in ("SAVEPOINT sp_in", "ROLLBACK TO SAVEPOINT sp_in", "RELEASE SAVEPOINT sp_in", "ROLLBACK"):
            pg_res, art_res = self._exec_both(sql)
            self.assertIsNone(pg_res["sqlstate"], f"PG failed on {sql}: {pg_res}")
            self.assertIsNone(art_res["sqlstate"], f"ART failed on {sql}: {art_res}")
            self.assertEqual(art_res["tx_status"], pg_res["tx_status"])


if __name__ == "__main__":
    unittest.main()
