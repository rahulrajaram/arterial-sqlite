#!/usr/bin/env python3
"""Wave 30 (S112): pg-split-sql dollar-quoted strings, jsonpath bool OIDs,
and jsonb_populate_record / TVF boolean OID inference."""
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


def _eval_lisp_json(form: str) -> str:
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
    fd, path = tempfile.mkstemp(prefix="asql_w30_s112_", suffix=".lisp", dir=base_tmp)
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
class TestPgW30S112PgWire(unittest.TestCase):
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
        cls.workdir = tempfile.mkdtemp(prefix="asql_w30_s112_", dir=base_tmp)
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

    def test_01_pg_split_sql_dollar_quotes_unit(self) -> None:
        # Exercise pg-split-sql and pg-count-params edge cases directly in Lisp.
        out = _eval_lisp_json(
            """(with-output-to-string (s)
                 (let ((cases (list
                   (list "SELECT $$a;b$$" 1)
                   (list "SELECT $tag$a;b$tag$; SELECT 2" 2)
                   (list "SELECT $_t1$a;b$_t1$; SELECT $t2$c;d$t2$" 2)
                   (list "SELECT $outer$ $$a;b$$; c $outer$; SELECT 3" 2)
                   (list "SELECT $$$$; SELECT 1" 2)
                   (list "SELECT $1; SELECT $2" 2)
                   (list "SELECT '$$;$$'; SELECT 2" 2)
                   (list (format nil "SELECT 1 -- $$;~%; SELECT 2") 2)
                   (list "SELECT $$unterminated; SELECT 2" 1)
                   (list "CREATE FUNCTION f() RETURNS trigger AS $$ BEGIN RETURN NEW; END; $$ LANGUAGE plpgsql;" 1)
                 )))
                   (dolist (c cases)
                     (let* ((sql (first c))
                            (want (second c))
                            (got (length (asql.pgwire::pg-split-sql sql))))
                       (unless (= got want)
                         (format s "SPLIT-FAIL ~S got=~D want=~D|" sql got want))))
                   (unless (= 0 (asql.pgwire::pg-count-params "SELECT $$ $1 $2 $$"))
                     (format s "PARAM-FAIL-EMPTY|"))
                   (unless (= 0 (asql.pgwire::pg-count-params "SELECT $t$ $3 $t$"))
                     (format s "PARAM-FAIL-TAG|"))
                   (unless (= 2 (asql.pgwire::pg-count-params "SELECT $t$ $9 $t$, $2"))
                     (format s "PARAM-FAIL-MIX|"))))"""
        )
        self.assertEqual(out, "", f"Unit failures: {out}")

    def test_02_dollar_quote_multi_statement_pgwire_parity(self) -> None:
        # Dollar-quoted literals with semicolons over simple query protocol.
        self.assert_pgwire_parity("SELECT $$a;b$$ AS x")
        self.assert_pgwire_parity("SELECT $tag$x;y;z$tag$ AS v")
        self.assert_pgwire_parity("SELECT $_t1$inner $$ ; $$ end$_t1$ AS v")
        # CREATE FUNCTION with $$ body containing semicolons must NOT split into
        # unterminated dollar-quote 42601.
        fn_sql = (
            "CREATE FUNCTION s112_trig() RETURNS trigger AS $$ "
            "BEGIN NEW.b = NEW.b + 1; RETURN NEW; END; $$ LANGUAGE plpgsql"
        )
        art_res = self.art_client.simple_query(fn_sql)
        self.assertNotEqual(
            art_res["sqlstate"],
            "42601",
            f"Unexpected 42601 split error for dollar-quoted function: {art_res}",
        )

    def test_03_jsonpath_ops_bool_oid_parity(self) -> None:
        ddl = "CREATE TABLE s112_je (id INT PRIMARY KEY, payload JSONB)"
        ins = (
            "INSERT INTO s112_je VALUES "
            "(1, '{\"score\":15}'), "
            "(2, '{\"score\":40}'), "
            "(3, '{\"score\":5}')"
        )
        for client in (self.pg_client, self.art_client):
            self.assertIsNone(client.simple_query(ddl)["sqlstate"])
            self.assertIsNone(client.simple_query(ins)["sqlstate"])
        self.assert_pgwire_parity(
            "SELECT id, "
            "payload @? '$.score ? (@ > 10)' AS high_path, "
            "payload @@ '$.score > 10' AS high_match "
            "FROM s112_je ORDER BY id"
        )

    def test_04_jsonb_populate_record_bool_oid_parity(self) -> None:
        ddl = "CREATE TABLE s112_rec (name TEXT, tier INT, active BOOLEAN)"
        for client in (self.pg_client, self.art_client):
            self.assertIsNone(client.simple_query(ddl)["sqlstate"])
        self.assert_pgwire_parity(
            "SELECT r.name, r.tier, r.active "
            "FROM jsonb_populate_record(NULL::s112_rec, "
            "'{\"name\":\"ada\",\"tier\":3,\"active\":true,\"extra\":99}'::jsonb) AS r"
        )
        self.assert_pgwire_parity(
            "SELECT r.* "
            "FROM jsonb_populate_record(NULL::s112_rec, "
            "'{\"name\":\"bob\",\"tier\":1,\"active\":false}'::jsonb) AS r"
        )
        self.assert_pgwire_parity(
            "SELECT r.name, r.ok "
            "FROM jsonb_to_record('{\"name\":\"ada\",\"ok\":true}'::jsonb) "
            "AS r(name text, ok boolean)"
        )


if __name__ == "__main__":
    unittest.main()
