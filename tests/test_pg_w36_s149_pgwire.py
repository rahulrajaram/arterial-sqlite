#!/usr/bin/env python3
"""Wave 36 (S149): PR #38 Medium fix — Describe ('S') emits RowDescription for
all valid prepared SELECT/SETOP/WITH/VALUES statements in PostgreSQL mode,
including unaliased expressions (SELECT 1+2), SELECT *, UNION, WITH, and
0-column SELECT (RowDescription(0)), while keeping NoData for non-SELECT
commands (CREATE TEMP TABLE, etc.) and preserving SQLite dialect parity."""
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


def _describe_stmt(client: PgWireClient, sql: str) -> tuple[str, list[str]]:
    """Send Parse + Describe('S') + Sync and return (tag, col_names).

    tag is 'T' (RowDescription) or 'n' (NoData).
    """
    client._send_msg(b"P", b"\x00" + sql.encode("utf-8") + b"\x00" + struct.pack(">H", 0))
    client._send_msg(b"D", b"S\x00")
    client._send_msg(b"S", b"")
    result: tuple[str, list[str]] | None = None
    while True:
        tag, payload = client._recv_msg()
        if tag == b"T":
            nf = struct.unpack(">H", payload[:2])[0]
            pos = 2
            names: list[str] = []
            for _ in range(nf):
                nul = payload.index(b"\x00", pos)
                names.append(payload[pos:nul].decode("utf-8"))
                pos = nul + 1 + 18
            result = ("T", names)
        elif tag == b"n":
            result = ("n", [])
        elif tag == b"E":
            raise AssertionError(f"Error describing {sql!r}: {payload!r}")
        elif tag == b"Z":
            break
    if result is None:
        raise AssertionError(f"Neither RowDescription nor NoData for {sql!r}")
    return result


def _eval_lisp(body: str) -> str:
    env = os.environ.copy()
    env.pop("ASQL_MODE", None)
    loader = str(REPO_ROOT / "load.lisp")
    script = f'(load "{loader}")\n{body}\n'
    base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
    if not os.path.isdir(base_tmp):
        base_tmp = tempfile.gettempdir()
    fd, path = tempfile.mkstemp(prefix="asql_w36_s149_", suffix=".lisp", dir=base_tmp)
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
    return proc.stdout


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW36S149DescribeStmt(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w36_s149_", dir=base_tmp)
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

    def test_01_describe_stmt_matches_live_pg17(self) -> None:
        """Describe ('S') frame tag and column names match live PG 17.12."""
        queries = (
            "SELECT 1+2",
            "SELECT * FROM (VALUES (1)) v",
            "SELECT 1 UNION SELECT 2",
            "WITH c AS (SELECT 1 AS a) SELECT a FROM c",
            "SELECT",
            "CREATE TEMP TABLE t(a int)",
            "VALUES (1, 2)",
        )
        for sql in queries:
            with self.subTest(sql=sql):
                pg_res = _describe_stmt(self.pg_client, sql)
                art_res = _describe_stmt(self.art_client, sql)
                self.assertEqual(
                    art_res,
                    pg_res,
                    f"Describe('S') mismatch vs PG 17.12 for {sql!r}: art={art_res} pg={pg_res}",
                )

    def test_02_sqlite_dialect_parity(self) -> None:
        """Under :sqlite dialect, pg-stmt-column-names keeps prior NoData behavior."""
        out = _eval_lisp(
            """(let ((asql.util::*sql-dialect* :sqlite))
                 (dolist (sql '("SELECT 1+2"
                                "SELECT * FROM (VALUES (1)) v"
                                "SELECT 1 UNION SELECT 2"
                                "WITH c AS (SELECT 1 AS a) SELECT a FROM c"
                                "SELECT"
                                "CREATE TEMP TABLE t(a int)"))
                   (multiple-value-bind (cols query-p)
                       (asql.pgwire::pg-stmt-column-names
                        (asql.pgwire::make-pg-stmt :sql sql))
                     (format t "RES:~A|~S|~S~%" sql cols query-p))))"""
        )
        expected = {
            "SELECT 1+2": ("NIL", "NIL"),
            "SELECT * FROM (VALUES (1)) v": ("NIL", "NIL"),
            "SELECT 1 UNION SELECT 2": ("NIL", "NIL"),
            "WITH c AS (SELECT 1 AS a) SELECT a FROM c": ("NIL", "NIL"),
            "SELECT": ("NIL", "NIL"),
            "CREATE TEMP TABLE t(a int)": ("NIL", "NIL"),
        }
        seen = {}
        for line in out.splitlines():
            if line.startswith("RES:"):
                sql, cols, qp = line[len("RES:") :].split("|", 2)
                seen[sql] = (cols, qp)
        self.assertEqual(seen, expected)


if __name__ == "__main__":
    unittest.main()
