#!/usr/bin/env python3
"""PostgreSQL v3 wire protocol oracle harness for arterial-sql.

Modes:
  --generate --pg-bin <dir> --out <golden.json> [--suite {core,wave2} | --script <file>]
      Spin up an ephemeral local PostgreSQL instance from --pg-bin, execute
      the selected SQL session script, and write the pinned golden transcript JSON.
  --replay <golden.json> [--repo <dir>] [--arterial <bin>]
      Start arterial-sql in server mode with ASQL_DIALECT=pg, replay every
      statement in <golden.json> over TCP pgwire v3, and compare columns,
      row values/NULLs, 5-char SQLSTATE codes, and ReadyForQuery tx status.
  --negative-control
      Verify the replay comparator rejects planted wrong row values, wrong
      SQLSTATE codes, and wrong ReadyForQuery statuses (while accepting an
      exact match).
"""
from __future__ import annotations

import argparse
import copy
import hashlib
import json
import os
import resource
import shutil
import signal
import socket
import struct
import subprocess
import sys
import tempfile
import time
from typing import Any

# pgwire v3 protocol constants
PG_PROTOCOL_V3_0 = 196608
PG_SSL_REQUEST_CODE = 80877103
PG_SSL_REQUEST_LEN = 8
PG_SSL_DENIED = b"N"
PG_AUTH_OK = 0
PG_MSG_HEADER_LEN = 5
PG_MIN_MSG_LEN = 4
PG_ROW_DESC_META_LEN = 18
PG_NULL_FIELD_LEN = -1
PG_NOFILE_TARGET = 65536
PG_DEFAULT_USER = "postgres"
PG_DEFAULT_DB = "postgres"
PG_DEFAULT_HOST = "127.0.0.1"
PG_SOCKET_TIMEOUT_S = 15.0
PG_SERVER_READY_TIMEOUT_S = 60.0
PG_SERVER_STOP_TIMEOUT_S = 15.0
PG_DEFAULT_WORKERS = 1
PG_SCHEMA_VERSION = 1

# Core golden SQL session script covering DDL, DML, NULLs, casts,
# division by zero (22012), missing table (42P01), and transaction error
# recovery (BEGIN -> T -> error -> E -> aborted command -> 25P02 -> ROLLBACK -> I).
CORE_SESSION_SQL: list[str] = [
    "CREATE TABLE t_core (id INTEGER PRIMARY KEY, name TEXT, score INTEGER)",
    "INSERT INTO t_core (id, name, score) VALUES (1, 'alpha', 10), (2, 'beta', NULL), (3, 'gamma', 30)",
    "SELECT id, name, score FROM t_core ORDER BY id",
    "SELECT id, name FROM t_core WHERE score IS NULL",
    "SELECT CAST('42' AS INTEGER) AS n, CAST(123 AS TEXT) AS s, NULL AS empty",
    "SELECT 1 / 0",
    "SELECT * FROM no_such_table_oracle",
    "BEGIN",
    "INSERT INTO t_core (id, name, score) VALUES (4, 'delta', 40)",
    "SELECT 1 / 0",
    "SELECT 1",
    "ROLLBACK",
    "SELECT COUNT(*) AS cnt FROM t_core",
]

# Wave-2 golden SQL session script covering casts/overflow/errors, numeric
# modulo and division by zero, LIKE/ILIKE, format_type(), string helpers, and
# pg_class.relpages for a freshly created empty table.
WAVE2_SESSION_SQL: list[str] = [
    "SELECT CAST(2.5 AS INTEGER)",
    "SELECT CAST(-2.5 AS INTEGER)",
    "SELECT CAST('99999999999999999999' AS BIGINT)",
    "SELECT CAST('abc' AS INTEGER)",
    "SELECT CAST('not-a-date' AS DATE)",
    "SELECT 1.5 % 0.4",
    "SELECT 1 / 0",
    "SELECT 'Abc' LIKE 'abc'",
    "SELECT 'Abc' ILIKE 'abc'",
    "SELECT format_type(1043, NULL)",
    "SELECT format_type(1043, 64)",
    "SELECT format_type(1043, 4)",
    "SELECT format_type(1042, 12)",
    "SELECT format_type(1083, -1)",
    "SELECT format_type(700, -1)",
    "SELECT format_type(701, -1)",
    "SELECT btrim('  hi  ')",
    "SELECT lpad('7', 3, '0')",
    "SELECT rpad('7', 3, '0')",
    "SELECT left('abcdef', 2)",
    "SELECT right('abcdef', 2)",
    "SELECT split_part('a,b,c', ',', 2)",
    "SELECT repeat('ab', 3)",
    "SELECT reverse('abc')",
    "CREATE TABLE empty_rel (id INT)",
    "SELECT relpages FROM pg_catalog.pg_class WHERE relname = 'empty_rel'",
]

BUILTIN_SUITES: dict[str, list[str]] = {
    "core": CORE_SESSION_SQL,
    "wave2": WAVE2_SESSION_SQL,
}

# Planted defect expectations for --negative-control
NEG_WRONG_ROW_VAL = "WRONG_VALUE"
NEG_WRONG_SQLSTATE = "99999"
NEG_WRONG_TX_STATUS = "T"


def _recv_exact(sock: socket.socket, count: int) -> bytes:
    buf = bytearray()
    while len(buf) < count:
        chunk = sock.recv(count - len(buf))
        if not chunk:
            raise ConnectionError(f"unexpected EOF after {len(buf)}/{count} bytes")
        buf.extend(chunk)
    return bytes(buf)


def _pick_free_port(host: str = PG_DEFAULT_HOST) -> int:
    with socket.socket(socket.AF_INET, socket.SOCK_STREAM) as s:
        s.bind((host, 0))
        return int(s.getsockname()[1])


def _parse_error_fields(payload: bytes) -> dict[str, str]:
    fields: dict[str, str] = {}
    pos = 0
    while pos < len(payload):
        code = payload[pos : pos + 1]
        if code == b"\x00":
            break
        pos += 1
        end = payload.index(b"\x00", pos)
        fields[code.decode("ascii")] = payload[pos:end].decode("utf-8", errors="replace")
        pos = end + 1
    return fields


def _parse_row_description(payload: bytes) -> list[str]:
    ncols = struct.unpack("!H", payload[:2])[0]
    off = 2
    cols: list[str] = []
    for _ in range(ncols):
        end = payload.index(b"\x00", off)
        cols.append(payload[off:end].decode("utf-8"))
        off = end + 1 + PG_ROW_DESC_META_LEN
    return cols


def _parse_data_row(payload: bytes) -> list[str | None]:
    ncols = struct.unpack("!H", payload[:2])[0]
    off = 2
    row: list[str | None] = []
    for _ in range(ncols):
        flen = struct.unpack("!i", payload[off : off + 4])[0]
        off += 4
        if flen == PG_NULL_FIELD_LEN:
            row.append(None)
        else:
            row.append(payload[off : off + flen].decode("utf-8"))
            off += flen
    return row


class PgWireClient:
    """Minimal zero-dependency PostgreSQL v3 Simple Query TCP client."""

    def __init__(
        self,
        host: str,
        port: int,
        user: str = PG_DEFAULT_USER,
        database: str = PG_DEFAULT_DB,
        timeout: float = PG_SOCKET_TIMEOUT_S,
    ) -> None:
        self.sock = socket.create_connection((host, port), timeout=timeout)
        self.sock.settimeout(timeout)
        self.params: dict[str, str] = {}
        self.tx_status: str = ""
        self._startup(user, database)

    def _startup(self, user: str, database: str) -> None:
        # Probe SSLRequest first; local test servers must decline with 'N'.
        self.sock.sendall(struct.pack("!II", PG_SSL_REQUEST_LEN, PG_SSL_REQUEST_CODE))
        ssl_reply = _recv_exact(self.sock, 1)
        if ssl_reply != PG_SSL_DENIED:
            raise RuntimeError(f"expected SSL deny {PG_SSL_DENIED!r}, got {ssl_reply!r}")

        body = bytearray(struct.pack("!I", PG_PROTOCOL_V3_0))
        for key, val in (
            ("user", user),
            ("database", database),
            ("client_encoding", "UTF8"),
        ):
            body.extend(key.encode("utf-8") + b"\x00" + val.encode("utf-8") + b"\x00")
        body.append(0)
        self.sock.sendall(struct.pack("!I", len(body) + PG_MIN_MSG_LEN) + bytes(body))

        saw_auth_ok = False
        while True:
            tag, payload = self._recv_msg()
            if tag == b"R":
                auth_code = struct.unpack("!I", payload[:4])[0]
                if auth_code != PG_AUTH_OK:
                    raise RuntimeError(f"expected AuthenticationOk ({PG_AUTH_OK}), got {auth_code}")
                saw_auth_ok = True
            elif tag == b"S":
                key_b, val_b, _ = payload.split(b"\x00", 2)
                self.params[key_b.decode("utf-8")] = val_b.decode("utf-8")
            elif tag == b"K":
                pass
            elif tag == b"N":
                pass
            elif tag == b"Z":
                self.tx_status = payload.decode("ascii")
                break
            elif tag == b"E":
                err = _parse_error_fields(payload)
                raise RuntimeError(f"startup error {err.get('C')}: {err.get('M')}")
            else:
                raise RuntimeError(f"unexpected startup message tag {tag!r}")
        if not saw_auth_ok:
            raise RuntimeError("server did not send AuthenticationOk")

    def _recv_msg(self) -> tuple[bytes, bytes]:
        hdr = _recv_exact(self.sock, PG_MSG_HEADER_LEN)
        tag = hdr[:1]
        length = struct.unpack("!I", hdr[1:5])[0]
        if length < PG_MIN_MSG_LEN:
            raise RuntimeError(f"invalid pgwire message length {length}")
        payload = _recv_exact(self.sock, length - PG_MIN_MSG_LEN)
        return tag, payload

    def _send_msg(self, tag: bytes, payload: bytes) -> None:
        frame = tag + struct.pack("!I", len(payload) + PG_MIN_MSG_LEN) + payload
        self.sock.sendall(frame)

    def simple_query(self, sql: str) -> dict[str, Any]:
        """Execute a Simple Query ('Q') and return its normalized transcript entry."""
        self._send_msg(b"Q", sql.encode("utf-8") + b"\x00")
        columns: list[str] | None = None
        rows: list[list[str | None]] = []
        command_tag: str | None = None
        sqlstate: str | None = None
        error_message: str | None = None
        while True:
            tag, payload = self._recv_msg()
            if tag == b"T":
                columns = _parse_row_description(payload)
            elif tag == b"D":
                rows.append(_parse_data_row(payload))
            elif tag == b"C":
                command_tag = payload.rstrip(b"\x00").decode("utf-8")
            elif tag == b"E":
                fields = _parse_error_fields(payload)
                sqlstate = fields.get("C")
                error_message = fields.get("M")
            elif tag == b"Z":
                self.tx_status = payload.decode("ascii")
                break
            elif tag in (b"N", b"S", b"I"):
                continue
        entry: dict[str, Any] = {
            "sql": sql,
            "columns": columns,
            "rows": rows,
            "sqlstate": sqlstate,
            "tx_status": self.tx_status,
        }
        if command_tag is not None:
            entry["command_tag"] = command_tag
        if error_message is not None:
            entry["error_message"] = error_message
        return entry

    def close(self) -> None:
        try:
            self._send_msg(b"X", b"")
        except OSError:
            pass
        try:
            self.sock.close()
        except OSError:
            pass


def _compute_input_sha256(sql_statements: list[str]) -> str:
    canonical = json.dumps(sql_statements, ensure_ascii=False, separators=(",", ":")).encode("utf-8")
    return hashlib.sha256(canonical).hexdigest()


def _compare_transcripts(
    expected_steps: list[dict[str, Any]],
    actual_steps: list[dict[str, Any]],
) -> list[str]:
    """Compare expected vs actual steps on columns, rows/NULLs, SQLSTATE, and tx_status."""
    mismatches: list[str] = []
    if len(expected_steps) != len(actual_steps):
        mismatches.append(
            f"step count mismatch: expected {len(expected_steps)}, got {len(actual_steps)}"
        )
    for idx, (exp, act) in enumerate(zip(expected_steps, actual_steps)):
        sql = exp.get("sql", "")
        if act.get("columns") != exp.get("columns"):
            mismatches.append(
                f"step {idx} ({sql!r}): columns mismatch: expected {exp.get('columns')!r}, got {act.get('columns')!r}"
            )
        if act.get("rows") != exp.get("rows"):
            mismatches.append(
                f"step {idx} ({sql!r}): rows mismatch: expected {exp.get('rows')!r}, got {act.get('rows')!r}"
            )
        if act.get("sqlstate") != exp.get("sqlstate"):
            mismatches.append(
                f"step {idx} ({sql!r}): sqlstate mismatch: expected {exp.get('sqlstate')!r}, got {act.get('sqlstate')!r}"
            )
        if act.get("tx_status") != exp.get("tx_status"):
            mismatches.append(
                f"step {idx} ({sql!r}): tx_status mismatch: expected {exp.get('tx_status')!r}, got {act.get('tx_status')!r}"
            )
    return mismatches


def _load_sql_script(script_path: str) -> list[str]:
    """Load SQL statements from a file (one statement per non-blank, non-comment line)."""
    statements: list[str] = []
    with open(script_path, "r", encoding="utf-8") as fh:
        for raw_line in fh:
            line = raw_line.strip()
            if not line or line.startswith("--"):
                continue
            stmt = line.rstrip(";").strip()
            if stmt:
                statements.append(stmt)
    if not statements:
        raise ValueError(f"SQL script contains no statements: {script_path}")
    return statements


def generate_golden(
    pg_bin: str,
    out_path: str,
    sql_statements: list[str] | None = None,
) -> None:
    """Spin up an ephemeral PG instance from pg_bin, run sql_statements, write golden JSON."""
    session_sql = sql_statements if sql_statements is not None else CORE_SESSION_SQL
    initdb = os.path.join(pg_bin, "initdb")
    pg_ctl = os.path.join(pg_bin, "pg_ctl")
    for tool in (initdb, pg_ctl):
        if not os.path.isfile(tool):
            raise FileNotFoundError(f"required PostgreSQL binary not found: {tool}")

    base_tmp = os.environ.get("TMPDIR") or tempfile.gettempdir()
    workdir = tempfile.mkdtemp(prefix="pg_oracle_gen_", dir=base_tmp)
    pgdata = os.path.join(workdir, "data")
    sockdir = os.path.join(workdir, "sock")
    logfile = os.path.join(workdir, "postgres.log")
    os.makedirs(sockdir, exist_ok=True)
    port = _pick_free_port(PG_DEFAULT_HOST)
    started = False

    env = os.environ.copy()
    env["LC_ALL"] = "C"

    try:
        subprocess.run(
            [
                initdb,
                "-D", pgdata,
                "-U", PG_DEFAULT_USER,
                "--auth=trust",
                "--encoding=UTF8",
                "--no-sync",
            ],
            env=env,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        opts = (
            f"-h {PG_DEFAULT_HOST} -p {port} -k {sockdir} "
            "-c ssl=off -c fsync=off -c synchronous_commit=off -c full_page_writes=off"
        )
        subprocess.run(
            [pg_ctl, "-D", pgdata, "-l", logfile, "-o", opts, "-w", "start"],
            env=env,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        started = True

        client = PgWireClient(PG_DEFAULT_HOST, port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB)
        try:
            ver_res = client.simple_query("SELECT version()")
            if ver_res["sqlstate"] is not None or not ver_res["rows"]:
                raise RuntimeError(f"failed to query version(): {ver_res}")
            pg_version = ver_res["rows"][0][0] or ""

            steps = [client.simple_query(sql) for sql in session_sql]
        finally:
            client.close()

        golden = {
            "schema_version": PG_SCHEMA_VERSION,
            "pg_version": pg_version,
            "input_sha256": _compute_input_sha256(session_sql),
            "steps": steps,
        }
        os.makedirs(os.path.dirname(os.path.abspath(out_path)), exist_ok=True)
        with open(out_path, "w", encoding="utf-8") as fh:
            json.dump(golden, fh, indent=2, ensure_ascii=False)
            fh.write("\n")
        print(f"generated {out_path} ({len(steps)} steps, pg_version={pg_version!r})")
    finally:
        if started:
            subprocess.run(
                [pg_ctl, "-D", pgdata, "-m", "immediate", "-w", "stop"],
                env=env,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                check=False,
            )
        shutil.rmtree(workdir, ignore_errors=True)


def _start_arterial_server(repo: str, arterial_bin: str, db_path: str) -> tuple[subprocess.Popen[bytes], int]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "server"
    env["ASQL_DIALECT"] = "pg"
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = PG_DEFAULT_HOST
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = str(PG_DEFAULT_WORKERS)

    def _preexec() -> None:
        soft, hard = resource.getrlimit(resource.RLIMIT_NOFILE)
        target = min(PG_NOFILE_TARGET, hard)
        if soft < target:
            resource.setrlimit(resource.RLIMIT_NOFILE, (target, hard))

    proc = subprocess.Popen(
        [arterial_bin, "run", os.path.join(repo, "load.lisp")],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        preexec_fn=_preexec,
    )
    deadline = time.monotonic() + PG_SERVER_READY_TIMEOUT_S
    port: int | None = None
    assert proc.stdout is not None and proc.stderr is not None
    while time.monotonic() < deadline:
        line = proc.stdout.readline()
        if not line:
            stderr = proc.stderr.read().decode("utf-8", errors="replace")
            raise RuntimeError(f"arterial-sql exited early: rc={proc.poll()} stderr={stderr}")
        text = line.decode("utf-8", errors="replace").strip()
        if text.startswith("READY "):
            port = int(text.split()[1])
            break
    if port is None:
        raise RuntimeError("arterial-sql did not emit READY <port>")
    return proc, port


def replay_golden(golden_path: str, repo: str, arterial_bin: str) -> int:
    """Replay golden transcript against arterial-sql (ASQL_DIALECT=pg)."""
    with open(golden_path, "r", encoding="utf-8") as fh:
        golden = json.load(fh)
    expected_steps: list[dict[str, Any]] = golden["steps"]
    sql_list = [s["sql"] for s in expected_steps]
    actual_sha = _compute_input_sha256(sql_list)
    if golden.get("input_sha256") and actual_sha != golden["input_sha256"]:
        print(
            f"ERROR: input_sha256 mismatch in {golden_path}: "
            f"recorded={golden['input_sha256']} computed={actual_sha}",
            file=sys.stderr,
        )
        return 2

    base_tmp = os.environ.get("TMPDIR") or tempfile.gettempdir()
    workdir = tempfile.mkdtemp(prefix="pg_oracle_replay_", dir=base_tmp)
    db_path = os.path.join(workdir, "oracle.db")
    proc: subprocess.Popen[bytes] | None = None
    try:
        proc, port = _start_arterial_server(repo, arterial_bin, db_path)
        client = PgWireClient(PG_DEFAULT_HOST, port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB)
        try:
            actual_steps = [client.simple_query(sql) for sql in sql_list]
        finally:
            client.close()
        mismatches = _compare_transcripts(expected_steps, actual_steps)
        if mismatches:
            for msg in mismatches:
                print(f"MISMATCH: {msg}", file=sys.stderr)
            print(f"replay FAILED: {len(mismatches)} mismatch(es) across {len(expected_steps)} steps", file=sys.stderr)
            return 1
        print(f"replay PASS: {len(expected_steps)}/{len(expected_steps)} steps matched")
        return 0
    finally:
        if proc is not None and proc.poll() is None:
            proc.send_signal(signal.SIGTERM)
            try:
                proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
            except subprocess.TimeoutExpired:
                proc.kill()
                proc.wait(timeout=5)
        shutil.rmtree(workdir, ignore_errors=True)


def run_negative_control() -> int:
    """Verify comparator catches planted wrong row value, wrong SQLSTATE, and wrong tx_status."""
    baseline = [
        {
            "sql": "SELECT id, name FROM t_core WHERE id = 1",
            "columns": ["id", "name"],
            "rows": [["1", "alpha"]],
            "sqlstate": None,
            "tx_status": "I",
        },
        {
            "sql": "SELECT 1 / 0",
            "columns": None,
            "rows": [],
            "sqlstate": "22012",
            "tx_status": "I",
        },
        {
            "sql": "BEGIN",
            "columns": None,
            "rows": [],
            "sqlstate": None,
            "tx_status": "T",
        },
        {
            "sql": "SELECT 1 / 0",
            "columns": None,
            "rows": [],
            "sqlstate": "22012",
            "tx_status": "E",
        },
    ]

    # Exact match must produce zero mismatches.
    clean = _compare_transcripts(baseline, copy.deepcopy(baseline))
    if clean:
        print(f"FAIL: clean baseline produced unexpected mismatches: {clean}", file=sys.stderr)
        return 1

    # Defect 1: wrong row value.
    mut_row = copy.deepcopy(baseline)
    mut_row[0]["rows"][0][1] = NEG_WRONG_ROW_VAL
    m_row = _compare_transcripts(baseline, mut_row)
    if not m_row or not any("rows mismatch" in m for m in m_row):
        print(f"FAIL: planted wrong row value was not caught: {m_row}", file=sys.stderr)
        return 1

    # Defect 2: wrong SQLSTATE.
    mut_sqlstate = copy.deepcopy(baseline)
    mut_sqlstate[1]["sqlstate"] = NEG_WRONG_SQLSTATE
    m_state = _compare_transcripts(baseline, mut_sqlstate)
    if not m_state or not any("sqlstate mismatch" in m for m in m_state):
        print(f"FAIL: planted wrong SQLSTATE was not caught: {m_state}", file=sys.stderr)
        return 1

    # Defect 3: wrong ReadyForQuery tx_status.
    mut_tx = copy.deepcopy(baseline)
    mut_tx[3]["tx_status"] = NEG_WRONG_TX_STATUS
    m_tx = _compare_transcripts(baseline, mut_tx)
    if not m_tx or not any("tx_status mismatch" in m for m in m_tx):
        print(f"FAIL: planted wrong tx_status was not caught: {m_tx}", file=sys.stderr)
        return 1

    print("negative-control PASS: baseline ok; caught wrong row value, wrong sqlstate, wrong tx_status (3/3)")
    return 0


def _build_parser() -> argparse.ArgumentParser:
    parser = argparse.ArgumentParser(description="PostgreSQL v3 wire protocol oracle harness.")
    mode = parser.add_mutually_exclusive_group(required=True)
    mode.add_argument("--replay", metavar="GOLDEN_JSON", help="Replay golden transcript against arterial-sql.")
    mode.add_argument("--generate", action="store_true", help="Generate golden transcript from local PostgreSQL.")
    mode.add_argument(
        "--negative-control",
        action="store_true",
        help="Verify comparator rejects planted row, SQLSTATE, and tx_status defects.",
    )
    parser.add_argument("--pg-bin", help="Directory containing initdb and pg_ctl (required for --generate).")
    parser.add_argument("--out", help="Output path for generated golden JSON (required for --generate).")
    source = parser.add_mutually_exclusive_group()
    source.add_argument(
        "--suite",
        choices=sorted(BUILTIN_SUITES),
        help="Built-in SQL suite to execute (for --generate; default: core).",
    )
    source.add_argument(
        "--script",
        metavar="SQL_FILE",
        help="File containing SQL statements to execute (for --generate).",
    )
    parser.add_argument(
        "--repo",
        default=os.path.dirname(os.path.dirname(os.path.abspath(__file__))),
        help="Repository root containing load.lisp (for --replay).",
    )
    parser.add_argument(
        "--arterial",
        default=os.environ.get("ARTERIAL", os.environ.get("ARTERIAL_BIN", "arterial")),
        help="Path or name of the arterial executable (for --replay).",
    )
    return parser


def main(argv: list[str] | None = None) -> int:
    parser = _build_parser()
    args = parser.parse_args(argv)
    if args.negative_control:
        return run_negative_control()
    if args.generate:
        if not args.pg_bin or not args.out:
            parser.error("--generate requires both --pg-bin and --out")
        if args.script:
            sql_statements = _load_sql_script(args.script)
        else:
            sql_statements = BUILTIN_SUITES[args.suite or "core"]
        generate_golden(args.pg_bin, args.out, sql_statements=sql_statements)
        return 0
    return replay_golden(args.replay, args.repo, args.arterial)


if __name__ == "__main__":
    raise SystemExit(main())
