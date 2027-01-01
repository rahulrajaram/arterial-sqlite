#!/usr/bin/env python3
"""Differential & regression tests for S71 strings & bytea parity."""

from __future__ import annotations

from contextlib import contextmanager
import os
import pathlib
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""
DEFAULT_PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)
DEFAULT_PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _q(
    client: pg_oracle.PgWireClient, sql: str
) -> tuple[list[str] | None, list[list[str | None]], str | None, str | None]:
    res = client.simple_query(sql)
    if res["sqlstate"]:
        return None, [], res["sqlstate"], res.get("error_message")
    return res["columns"], res["rows"], None, None


def _stop_server(proc: subprocess.Popen[bytes]) -> None:
    if proc.poll() is None:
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


def _start_sqlite_server(db_path: str) -> tuple[subprocess.Popen[bytes], int]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_MODE"] = "server"
    env["ASQL_DIALECT"] = "sqlite"
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = pg_oracle.PG_DEFAULT_HOST
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = "1"
    proc = subprocess.Popen(
        [DEFAULT_ARTERIAL, "run", str(REPO_ROOT / "load.lisp")],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )
    assert proc.stdout is not None
    try:
        while True:
            raw = proc.stdout.readline()
            if not raw:
                err = proc.stderr.read().decode("utf-8", "replace") if proc.stderr else ""
                raise RuntimeError(f"sqlite server exited early: {err}")
            text = raw.decode("utf-8", "replace").strip()
            if text.startswith("READY "):
                return proc, int(text.split()[1])
    except BaseException:
        _stop_server(proc)
        raise


def _extended_query_text(
    port: int, sql: str, result_format: int = 0
) -> list[list[str | None]]:
    client = pg_oracle.PgWireClient(
        pg_oracle.PG_DEFAULT_HOST,
        port,
        user=pg_oracle.PG_DEFAULT_USER,
        database=pg_oracle.PG_DEFAULT_DB,
    )
    try:
        # Ensure bytea_output=escape inside this session first
        _, _, err, msg = _q(client, "SET bytea_output TO escape")
        assert err is None, msg
        name = b"s71_ext\x00"
        portal = b"\x00"
        client._send_msg(b"P", name + sql.encode("utf-8") + b"\x00" + struct.pack("!H", 0))
        client._send_msg(
            b"B",
            portal
            + name
            + struct.pack("!HHH", 0, 0, 1)
            + struct.pack("!H", result_format),
        )
        client._send_msg(b"D", b"P" + portal)
        client._send_msg(b"E", portal + struct.pack("!I", 0))
        client._send_msg(b"S", b"")
        rows: list[list[str | None]] = []
        while True:
            tag, payload = client._recv_msg()
            if tag == b"D":
                rows.append(pg_oracle._parse_data_row(payload))
            elif tag == b"E":
                fields = pg_oracle._parse_error_fields(payload)
                raise AssertionError(f"Extended query failed: {fields}")
            elif tag == b"Z":
                break
        return rows
    finally:
        client.close()


class TestPgStringsByteaS71(unittest.TestCase):
    art_pg_proc: subprocess.Popen[bytes] | None = None
    art_pg_port: int = 0
    art_sq_proc: subprocess.Popen[bytes] | None = None
    art_sq_port: int = 0
    pg_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    pg_port: int = 0
    pg_env: dict[str, str] = {}
    art_tmpdir: tempfile.TemporaryDirectory[str] | None = None

    @classmethod
    def setUpClass(cls) -> None:
        if not DEFAULT_ARTERIAL:
            raise RuntimeError("ARTERIAL_BIN is not set and arterial is not on PATH")
        if not os.path.isdir(DEFAULT_PG_BIN):
            raise RuntimeError(f"PG_BIN not found: {DEFAULT_PG_BIN}")

        # Start live PostgreSQL 17.12 oracle
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s71_pg17_")
        pgdata = os.path.join(cls.pg_tmpdir.name, "pgdata")
        cls.pg_env = os.environ.copy()
        if DEFAULT_PG_LIB:
            cls.pg_env["LD_LIBRARY_PATH"] = (
                DEFAULT_PG_LIB + ":" + cls.pg_env.get("LD_LIBRARY_PATH", "")
            )
        cls.pg_port = pg_oracle._pick_free_port()
        subprocess.run(
            [
                os.path.join(DEFAULT_PG_BIN, "initdb"),
                "-D",
                pgdata,
                "-U",
                pg_oracle.PG_DEFAULT_USER,
                "-A",
                "trust",
                "--encoding=UTF8",
                "--locale=C",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        subprocess.run(
            [
                os.path.join(DEFAULT_PG_BIN, "pg_ctl"),
                "-D",
                pgdata,
                "-o",
                f"-p {cls.pg_port} -k {cls.pg_tmpdir.name} -h {pg_oracle.PG_DEFAULT_HOST}",
                "-l",
                os.path.join(cls.pg_tmpdir.name, "pg.log"),
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )

        # Start arterial PG and SQLite servers
        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s71_art_")
        pg_db = os.path.join(cls.art_tmpdir.name, "pg.db")
        sq_db = os.path.join(cls.art_tmpdir.name, "sq.db")
        cls.art_pg_proc, cls.art_pg_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, pg_db
        )
        cls.art_sq_proc, cls.art_sq_port = _start_sqlite_server(sq_db)

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.art_pg_proc is not None:
            _stop_server(cls.art_pg_proc)
        if cls.art_sq_proc is not None:
            _stop_server(cls.art_sq_proc)
        if cls.art_tmpdir is not None:
            cls.art_tmpdir.cleanup()
        if cls.pg_tmpdir is not None:
            pgdata = os.path.join(cls.pg_tmpdir.name, "pgdata")
            if os.path.isdir(pgdata):
                subprocess.run(
                    [os.path.join(DEFAULT_PG_BIN, "pg_ctl"), "-D", pgdata, "stop"],
                    env=cls.pg_env,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                )
            cls.pg_tmpdir.cleanup()

    @contextmanager
    def _pair(self):
        pg_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        art_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield pg_c, art_c
        finally:
            pg_c.close()
            art_c.close()

    @contextmanager
    def _sq(self):
        c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_sq_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield c
        finally:
            c.close()

    def _assert_pg_parity(self, sql_list: list[str]) -> None:
        with self._pair() as (pg_c, art_c):
            for sql in sql_list:
                with self.subTest(sql=sql):
                    _, pg_rows, pg_err, pg_msg = _q(pg_c, sql)
                    _, art_rows, art_err, art_msg = _q(art_c, sql)
                    self.assertEqual(
                        art_err,
                        pg_err,
                        f"SQLSTATE mismatch on {sql!r}: PG={pg_err} ({pg_msg}) vs ART={art_err} ({art_msg})",
                    )
                    if pg_err is None:
                        self.assertEqual(
                            art_rows,
                            pg_rows,
                            f"Row mismatch on {sql!r}: PG={pg_rows!r} vs ART={art_rows!r}",
                        )

    def test_encode_decode_parity_vs_pg17(self) -> None:
        queries = [
            "SELECT encode('\\x1234567890abcdef00', 'hex')",
            "SELECT encode('\\x1234567890abcdef00', 'HEX')",
            "SELECT encode(''::bytea, 'hex')",
            "SELECT encode('abc', 'hex')",
            "SELECT encode('\\x1234567890abcdef00', 'base64')",
            "SELECT encode(''::bytea, 'base64')",
            "SELECT encode(repeat('a', 57)::bytea, 'base64')",
            "SELECT encode(repeat('a', 58)::bytea, 'base64')",
            "SELECT encode(('\\x' || repeat('1234567890abcdef0001', 7))::bytea, 'base64')",
            "SELECT decode(encode(('\\x' || repeat('1234567890abcdef0001', 7))::bytea, 'base64'), 'base64')",
            "SELECT encode('\\x1234567890abcdef00', 'escape')",
            "SELECT encode('\\x001f205c7e7f80ff'::bytea, 'escape')",
            "SELECT encode(''::bytea, 'escape')",
            "SELECT decode(encode('\\x1234567890abcdef00', 'escape'), 'escape')",
            "SELECT decode('1234567890abcdef00', 'hex')",
            "SELECT decode('12 34', 'hex')",
            "SELECT decode(E'12\\t34\\n56\\r78', 'hex')",
            "SELECT decode('', 'hex')",
            "SELECT decode('SGVsbG8=', 'base64')",
            "SELECT decode(E'SGVs\\n bG8=\\r\\t', 'base64')",
            "SELECT decode('SGV=', 'base64')",
            "SELECT decode('SG==', 'base64')",
            "SELECT decode('SG==SG==', 'base64')",
            "SELECT decode('   ', 'base64')",
            "SELECT decode(E'abc\\\\\\\\def\\\\000\\\\377', 'escape')",
            "SELECT length(decode(repeat('1234567890', 1000), 'escape'))",
            "SELECT encode(NULL::bytea, 'hex'), encode('\\x00'::bytea, NULL), decode(NULL, 'hex'), decode('aa', NULL)",
            # Errors matching PG 17.12
            "SELECT encode('\\x00'::bytea, 'bogus')",
            "SELECT decode('abc', 'bogus')",
            "SELECT decode('123', 'hex')",
            "SELECT decode('12zz', 'hex')",
            "SELECT decode('\\x1234', 'hex')",
            "SELECT decode(E'12\\v34', 'hex')",
            "SELECT decode('SGVsbG8', 'base64')",
            "SELECT decode('SGVs!G8=', 'base64')",
            "SELECT decode('SGVs=G8=', 'base64')",
            "SELECT decode('====', 'base64')",
            "SELECT decode('A===', 'base64')",
            "SELECT decode('SGVsbG8==', 'base64')",
            "SELECT decode('abc\\999', 'escape')",
            "SELECT decode('abc\\400', 'escape')",
            "SELECT decode('abc\\x41', 'escape')",
            "SELECT decode('abc\\', 'escape')",
        ]
        self._assert_pg_parity(queries)

    def test_btrim_bytea_parity_vs_pg17(self) -> None:
        queries = [
            "SET bytea_output TO escape",
            "SELECT btrim(E'\\\\000trim\\\\000'::bytea, E'\\\\000'::bytea)",
            "SELECT btrim(''::bytea, E'\\\\000'::bytea)",
            "SELECT btrim(E'\\\\000trim\\\\000'::bytea, ''::bytea)",
            "SELECT btrim(E'\\\\000\\\\377trim\\\\377\\\\000'::bytea, E'\\\\000\\\\377'::bytea)",
            "SELECT btrim(E'\\\\000trim\\\\000'::bytea, 'x')",
            "SELECT btrim('trim', E'\\\\000'::bytea)",
            "SELECT btrim(NULL::bytea, E'\\\\000'::bytea), btrim(E'\\\\000'::bytea, NULL::bytea)",
            "SELECT btrim(E'\\\\000trim\\\\000'::bytea)",
            "SELECT btrim('  hi  ')",
            "SELECT btrim('xxhixx', 'x')",
        ]
        self._assert_pg_parity(queries)

    def test_bytea_output_guc_parity_vs_pg17(self) -> None:
        queries = [
            "SET bytea_output TO hex",
            "SELECT E'\\\\xDeAdBeEf'::bytea",
            "SELECT E'\\\\xDe00BeEf'::bytea",
            "SET bytea_output TO escape",
            "SELECT E'\\\\xDeAdBeEf'::bytea",
            "SELECT E'\\\\x De Ad Be Ef '::bytea",
            "SELECT E'\\\\xDe00BeEf'::bytea",
            "SELECT E'DeAdBeEf'::bytea",
            "SELECT E'De\\\\000dBeEf'::bytea",
            "SELECT E'De\\\\123dBeEf'::bytea",
            "SELECT '\\x001f205c7e7f80ff'::bytea",
            "SET bytea_output TO 'ESCAPE'",
            "SELECT '\\x005c7f80'::bytea",
            "SET bytea_output TO DEFAULT",
            "SELECT '\\x005c7f80'::bytea",
            "SET bytea_output TO escape",
            "RESET bytea_output",
            "SELECT '\\x005c7f80'::bytea",
            "SET bytea_output TO escape",
            "RESET ALL",
            "SELECT '\\x005c7f80'::bytea",
        ]
        self._assert_pg_parity(queries)
        # Extended query protocol check under SET bytea_output TO escape
        ext_rows = _extended_query_text(self.art_pg_port, "SELECT '\\x001f205c7e7f80ff'::bytea")
        self.assertEqual(ext_rows, [[r"\000\037 \\~\177\200\377"]])

    def test_substring_comma_form_parity_vs_pg17(self) -> None:
        queries = [
            "SELECT substring('abcdef', 2, 3)",
            "SELECT substring('abcdef', 2)",
            "SELECT substring('abcdef', -1, 5)",
            "SELECT substring('abcdef', 0, 3)",
            "SELECT substring('abcdef', -2, 4)",
            "SELECT substring('abcdef', -10, 12)",
            "SELECT substring('abcdef', -10, 5)",
            "SELECT substring('abcdef', 10, 5)",
            "SELECT substring('string', -10, 2147483646)",
            "SELECT substring('string', -10, -2147483646)",
            "SELECT substring('abcdef', 2, -1)",
            "SELECT substring('1234567890'::bytea, 3)",
            "SELECT substring('1234567890'::bytea, 4, 3)",
            "SELECT substring('\\x000102ff'::bytea, 2, 2)",
            "SELECT substring('\\x000102ff'::bytea, -1, 4)",
            "SELECT substring('\\x000102ff'::bytea, 2, -1)",
            "SELECT substring(NULL, 1, 2), substring('abc', NULL, 2), substring('abc', 1, NULL)",
        ]
        self._assert_pg_parity(queries)

    def test_extra_pg_string_bytea_builtins_vs_pg17(self) -> None:
        queries = [
            "SELECT chr(65), chr(1114111)",
            "SELECT chr(0)",
            "SELECT chr(-1)",
            "SELECT chr(1114112)",
            "SELECT ascii('x'), ascii(''), ascii('é')",
            "SELECT strpos('abcdef', 'cd'), strpos('abcdef', 'xy'), strpos('abcdef', ''), strpos('', 'xy'), strpos('', '')",
            "SELECT translate('', '14', 'ax'), translate('12345', '14', 'ax'), translate('12345', '134', 'a'), translate('12345', '11', 'ab')",
            "SELECT initcap('hi THOMAS'), initcap('hello-world foo_bar 123abc')",
            "SELECT get_bit('\\x1234567890abcdef00'::bytea, 43), get_bit('\\x1234567890abcdef00'::bytea, 0), get_bit('\\x1234567890abcdef00'::bytea, 71)",
            "SELECT get_bit('\\x1234567890abcdef00'::bytea, 99)",
            "SELECT get_bit('\\x1234567890abcdef00'::bytea, -1)",
            "SELECT set_bit('\\x1234567890abcdef00'::bytea, 43, 0), set_bit('\\x1234567890abcdef00'::bytea, 0, 1)",
            "SELECT set_bit('\\x1234567890abcdef00'::bytea, 99, 0)",
            "SELECT set_bit('\\x1234567890abcdef00'::bytea, 0, 2)",
            "SELECT get_byte('\\x1234567890abcdef00'::bytea, 3)",
            "SELECT get_byte('\\x1234567890abcdef00'::bytea, 99)",
            "SELECT set_byte('\\x1234567890abcdef00'::bytea, 7, 11)",
            "SELECT set_byte('\\x1234567890abcdef00'::bytea, 99, 11)",
            "SELECT bit_count('\\x1234567890'::bytea), bit_count(''::bytea)",
            "SELECT to_bin(-1234), to_bin(256*256*256 - 1), to_bin(0)",
            "SELECT to_oct(-1234), to_oct(256*256*256 - 1), to_oct(0)",
            "SELECT unistr('\\0064at\\+0000610'), unistr('d\\u0061t\\U000000610'), unistr('a\\\\b')",
            "SELECT unistr('\\d83d\\de00'), unistr('\\ud83d\\ude00')",
            "SELECT unistr('wrong: \\db99')",
            "SELECT unistr('wrong: \\+2FFFFF')",
            "SELECT unistr('wrong: \\udb99\\u0061')",
            "SELECT unistr('wrong: \\U002FFFFF')",
            "SELECT unistr('wrong: \\xyz')",
        ]
        self._assert_pg_parity(queries)

    def test_sqlite_mode_preserved(self) -> None:
        with self._sq() as c:
            # PG-only helpers must stay absent in SQLite mode
            for fn_sql in [
                "SELECT encode(X'00', 'hex')",
                "SELECT decode('00', 'hex')",
                "SELECT chr(65)",
                "SELECT ascii('A')",
                "SELECT strpos('abc', 'b')",
                "SELECT translate('abc', 'a', 'b')",
                "SELECT initcap('hi')",
                "SELECT get_byte(X'00', 0)",
                "SELECT bit_count(X'ff')",
                "SELECT to_bin(5)",
                "SELECT to_oct(8)",
            ]:
                with self.subTest(sql=fn_sql):
                    _, _, err, msg = _q(c, fn_sql)
                    self.assertEqual(err, "42883")
                    self.assertIn("no such function", msg or "")

            # SQLite substring semantics preserved (negative index from end, negative len -> "")
            _, rows, err, _ = _q(c, "SELECT substring('abcdef', -2, 2), substring('abcdef', 2, -1)")
            self.assertIsNone(err)
            self.assertEqual(rows, [["ef", ""]])

            # SQLite unistr preserved
            _, rows, err, _ = _q(c, "SELECT unistr('\\u0061')")
            self.assertIsNone(err)
            self.assertEqual(rows, [["a"]])


if __name__ == "__main__":
    unittest.main()
