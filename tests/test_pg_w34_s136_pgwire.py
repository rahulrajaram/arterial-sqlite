#!/usr/bin/env python3
"""Wave 34 (S136): PR #35 Medium fix — guard dollar-quote recognition in
pg-match-dollar-tag-end (used by pg-count-params and pg-split-sql) so `$tag$`
and `$$` inside unquoted PG identifiers are not treated as dollar-quote openers."""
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
    fd, path = tempfile.mkstemp(prefix="asql_w34_s136_", suffix=".lisp", dir=base_tmp)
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


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW34S136PgWire(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w34_s136_", dir=base_tmp)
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

    def test_01_pg_count_params_and_split_sql_dollar_guard(self) -> None:
        """Directly verify pg-count-params and pg-split-sql ignore $tag$ and $$
        when preceded by a PostgreSQL identifier character ([A-Za-z0-9_$] or >= 0x80),
        while continuing to honor real dollar-quoted strings."""
        out = _eval_lisp_result(
            """(with-output-to-string (s)
                 (dolist (c '(("SELECT a$b$c, $1" 1)
                              ("SELECT a$$b, $2" 2)
                              ("SELECT $$a;b$$, $1" 1)
                              ("SELECT $$ $1 $2 $$" 0)
                              ("SELECT $t$ $9 $t$, $2" 2)
                              ("SELECT _$tag$x, $3" 3)
                              ("SELECT 1$tag$x, $2" 2)
                              ("SELECT a$$b$c, $1" 1)
                              ("$$a;b$$" 0)
                              ("SELECT x+$t$ $9 $t$, $1" 1)
                              ("SELECT ($1)" 1)))
                   (let* ((sql (first c))
                          (want (second c))
                          (got (asql.pgwire::pg-count-params sql)))
                     (unless (= got want)
                       (format s "COUNT FAIL ~S got=~D want=~D|" sql got want))))
                 (let ((uc-sql (format nil "SELECT a~C$b$c, $1" (code-char #x00e9))))
                   (let ((got (asql.pgwire::pg-count-params uc-sql)))
                     (unless (= got 1)
                       (format s "COUNT FAIL unicode got=~D want=1|" got))))
                 (dolist (c '(("SELECT a$$b; SELECT 1" 2)
                              ("SELECT a$b$c; SELECT 2" 2)
                              ("SELECT $$a;b$$, $1" 1)
                              ("SELECT $$a;b$$; SELECT 1" 2)
                              ("SELECT 1+$t$a;b$t$; SELECT 2" 2)
                              ("SELECT _$tag$a; SELECT 2" 2)
                              ("SELECT \\"a$b$c\\"; SELECT 1" 2)))
                   (let* ((sql (first c))
                          (want (second c))
                          (got (length (asql.pgwire::pg-split-sql sql))))
                     (unless (= got want)
                       (format s "SPLIT FAIL ~S got=~D want=~D|" sql got want))))
                 (let* ((uc-split (format nil "SELECT a~C$b$c; SELECT 1" (code-char #x00e9)))
                        (got (length (asql.pgwire::pg-split-sql uc-split))))
                   (unless (= got 2)
                     (format s "SPLIT FAIL unicode got=~D want=2|" got))))"""
        )
        self.assertEqual(out, "", f"Dollar-quote guard failures: {out}")

    def test_02_live_pg17_dollar_identifier_and_quote_parity(self) -> None:
        """Verify live PostgreSQL 17.12 and Arterial both handle unquoted
        identifiers containing `$tag$`/`$$` and real dollar-quoted strings."""
        ddl = "CREATE TABLE s136_tbl (a$b$c int, a$$b int)"
        pg_ddl = self.pg_client.simple_query(ddl)
        art_ddl = self.art_client.simple_query(ddl)
        self.assertIsNone(pg_ddl["sqlstate"], f"PG DDL failed: {pg_ddl}")
        self.assertIsNone(art_ddl["sqlstate"], f"ART DDL failed: {art_ddl}")

        ins = "INSERT INTO s136_tbl VALUES (10, 20)"
        self.assertIsNone(self.pg_client.simple_query(ins)["sqlstate"])
        self.assertIsNone(self.art_client.simple_query(ins)["sqlstate"])

        for sql in (
            "SELECT a$b$c FROM s136_tbl",
            "SELECT a$$b FROM s136_tbl; SELECT 1",
            "SELECT $$a;b$$",
        ):
            with self.subTest(sql=sql):
                pg_res = self.pg_client.simple_query(sql)
                art_res = self.art_client.simple_query(sql)
                self.assertIsNone(pg_res["sqlstate"], f"PG failed on {sql!r}: {pg_res}")
                self.assertIsNone(art_res["sqlstate"], f"ART failed on {sql!r}: {art_res}")
                self.assertEqual(art_res["rows"], pg_res["rows"])


if __name__ == "__main__":
    unittest.main()
