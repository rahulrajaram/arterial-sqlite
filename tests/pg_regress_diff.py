#!/usr/bin/env python3
"""Differential upstream PostgreSQL regression harness for arterial-sql.

Replays PostgreSQL ``src/test/regress/sql/*.sql`` files side-by-side against a
live ephemeral PostgreSQL instance and a live arterial-sql server over TCP
loopback pgwire v3 (``ASQL_DIALECT=pg``).

Required inputs (CLI flag or environment variable):
  --pg-bin / PG_BIN            Directory containing initdb and pg_ctl.
  --corpus-dir / PG_REGRESS_DIR Directory containing PostgreSQL regress *.sql files.

Optional inputs:
  --pg-lib / PG_LIB            Directory added to LD_LIBRARY_PATH for PostgreSQL.
  --arterial / ARTERIAL_BIN    Path to the arterial executable (default: arterial).
  --setup-sql PATH             Optional SQL file executed before each suite.
  --suites                     Comma-separated suite names (without .sql).
  --limit-per-file             Max non-meta statements executed per suite file.
  --file-timeout               Per-file wall-clock timeout in seconds (default: 30).
  --query-timeout              Per-query socket timeout in seconds (default: 5).
  --multiset                   Compare row multisets instead of exact row order.
  --json-out                   Write full structured JSON report to this path.
  --self-test                  Run unit checks on the SQL splitter and classifier.
"""
from __future__ import annotations

import argparse
from collections import Counter, deque
from dataclasses import dataclass
import json
import os
import re
import shutil
import signal
import socket
import struct
import subprocess
import sys
import tempfile
import threading
import time
from typing import Any

_SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
if _SCRIPT_DIR not in sys.path:
    sys.path.insert(0, _SCRIPT_DIR)

from pg_oracle import (  # noqa: E402
    PG_DEFAULT_DB,
    PG_DEFAULT_HOST,
    PG_DEFAULT_USER,
    PG_SERVER_STOP_TIMEOUT_S,
    PgWireClient,
    _parse_data_row,
    _parse_error_fields,
    _parse_row_description,
    _pick_free_port,
    _start_arterial_server,
)

# Classification buckets
MATCH = "MATCH"
SILENT_DIVERGENCE = "SILENT_DIVERGENCE"
PG_ERROR_ART_OK = "PG_ERROR_ART_OK"
ART_ERROR_PG_OK = "ART_ERROR_PG_OK"
SQLSTATE_DIFF = "SQLSTATE_DIFF"
CRASH = "CRASH"
SKIPPED_META = "SKIPPED_META"

# Sub-buckets for ART_ERROR_PG_OK
UNSUPPORTED_0A000 = "UNSUPPORTED_0A000"
SYNTAX_42601 = "SYNTAX_42601"
ART_RUNTIME_ERR = "ART_RUNTIME_ERR"

DEFAULT_FILE_TIMEOUT_S = 30.0
DEFAULT_QUERY_TIMEOUT_S = 5.0
DEFAULT_SAMPLE_LIMIT = 5
MAX_STORED_ROWS = 20
MAX_SQL_PREVIEW = 240
STDERR_TAIL_BYTES = 4096

_DOLLAR_TAG_RE = re.compile(r"\$([A-Za-z_\x80-\xff][A-Za-z0-9_\x80-\xff]*)?\$")
_COPY_STDIN_RE = re.compile(r"^COPY\b.*\bFROM\s+STDIN\b", re.IGNORECASE | re.DOTALL)
_COPY_PSQL_VAR_RE = re.compile(r"^COPY\b.*\bFROM\s+:", re.IGNORECASE | re.DOTALL)
_SET_SCS_RE = re.compile(
    r"^SET\s+(?:LOCAL\s+|SESSION\s+)?standard_conforming_strings\s*(?:=|TO)\s*'?([A-Za-z]+)'?\s*$",
    re.IGNORECASE,
)
_RESET_SCS_RE = re.compile(
    r"^RESET\s+standard_conforming_strings\s*$",
    re.IGNORECASE,
)
_PSQL_VAR_STMT_RE = re.compile(r"^:[A-Za-z_][A-Za-z0-9_]*$")
_DB_IDENT_SAFE_RE = re.compile(r"[^a-zA-Z0-9_]+")


@dataclass(frozen=True)
class SqlItem:
    index: int
    kind: str  # "sql" or "meta"
    sql: str
    line: int
    reason: str | None = None


def _strip_leading_comments(sql: str) -> str:
    """Strip leading whitespace, -- line comments, and nested /* ... */ comments."""
    i = 0
    n = len(sql)
    while i < n:
        ch = sql[i]
        if ch.isspace():
            i += 1
            continue
        if ch == "-" and i + 1 < n and sql[i + 1] == "-":
            nl = sql.find("\n", i + 2)
            i = n if nl == -1 else nl + 1
            continue
        if ch == "/" and i + 1 < n and sql[i + 1] == "*":
            depth = 1
            i += 2
            while i < n and depth > 0:
                if sql[i] == "/" and i + 1 < n and sql[i + 1] == "*":
                    depth += 1
                    i += 2
                elif sql[i] == "*" and i + 1 < n and sql[i + 1] == "/":
                    depth -= 1
                    i += 2
                else:
                    i += 1
            continue
        break
    return sql[i:]


def _update_scs(stmt: str, current: bool) -> bool:
    """Track standard_conforming_strings toggles so E-less literals split accurately."""
    m = _SET_SCS_RE.match(stmt)
    if m:
        val = m.group(1).lower()
        if val in ("off", "false", "0", "no"):
            return False
        if val in ("on", "true", "1", "yes"):
            return True
    if _RESET_SCS_RE.match(stmt):
        return True
    return current


def split_pg_sql(text: str) -> list[SqlItem]:
    """Split a PostgreSQL regression SQL file into SQL statements and psql meta items.

    Handles:
      - ``--`` line comments
      - Nested ``/* ... */`` block comments
      - ``'...'`` single-quoted strings (``''`` escapes; respects ``standard_conforming_strings``)
      - ``E'...'`` / ``e'...'`` escape strings (``\\'``, ``\\\\``, ``''`` escapes)
      - ``U&'...'`` Unicode escape strings
      - ``"..."`` double-quoted identifiers (``""`` escapes)
      - ``$$...$$`` / ``$tag$...$tag$`` dollar-quoted strings
      - Statement-boundary ``\\`` psql meta-commands (emitted as ``meta``)
      - ``COPY ... FROM STDIN`` blocks terminated by ``\\.`` (emitted as ``meta``)
      - ``COPY ... FROM :'var'`` and pure ``:var`` psql macros (emitted as ``meta``)
    """
    items: list[SqlItem] = []
    n = len(text)
    i = 0
    line = 1
    buf: list[str] = []
    has_code = False
    stmt_start_line = 1
    scs = True  # PostgreSQL default: standard_conforming_strings = on
    idx = 0

    def _next_idx() -> int:
        nonlocal idx
        cur = idx
        idx += 1
        return cur

    def _advance_lines(chunk: str) -> None:
        nonlocal line
        line += chunk.count("\n")

    def _emit_meta(raw: str, start_line: int, reason: str) -> None:
        items.append(SqlItem(index=_next_idx(), kind="meta", sql=raw.strip(), line=start_line, reason=reason))

    def _consume_copy_stdin_data() -> None:
        nonlocal i, line
        while i < n:
            nl = text.find("\n", i)
            end = n if nl == -1 else nl + 1
            raw_line = text[i:end]
            i = end
            line += 1 if nl != -1 else 0
            if raw_line.rstrip("\r\n") == "\\.":
                break

    def _flush_stmt() -> None:
        nonlocal buf, has_code, scs
        if not has_code:
            buf = []
            return
        raw = "".join(buf).strip()
        buf = []
        has_code = False
        cleaned = _strip_leading_comments(raw).strip()
        if not cleaned:
            return
        if _COPY_STDIN_RE.match(cleaned):
            _emit_meta(cleaned, stmt_start_line, "copy_stdin")
            _consume_copy_stdin_data()
            return
        if _COPY_PSQL_VAR_RE.match(cleaned):
            _emit_meta(cleaned, stmt_start_line, "copy_psql_var")
            return
        if _PSQL_VAR_STMT_RE.match(cleaned):
            _emit_meta(cleaned, stmt_start_line, "psql_var_macro")
            return
        scs = _update_scs(cleaned, scs)
        items.append(SqlItem(index=_next_idx(), kind="sql", sql=cleaned, line=stmt_start_line))

    while i < n:
        ch = text[i]

        # Statement-boundary psql backslash meta-command
        if ch == "\\" and not has_code:
            nl = text.find("\n", i)
            end = n if nl == -1 else nl
            meta_line = text[i:end]
            _emit_meta(meta_line, line, "psql_meta")
            buf = []
            if nl == -1:
                i = n
            else:
                i = nl + 1
                line += 1
            continue

        # Line comment: -- ... \n
        if ch == "-" and i + 1 < n and text[i + 1] == "-":
            nl = text.find("\n", i + 2)
            end = n if nl == -1 else nl + 1
            seg = text[i:end]
            if has_code:
                buf.append(seg)
            _advance_lines(seg)
            i = end
            continue

        # Nested block comment: /* ... */
        if ch == "/" and i + 1 < n and text[i + 1] == "*":
            start = i
            depth = 1
            i += 2
            while i < n and depth > 0:
                if text[i] == "/" and i + 1 < n and text[i + 1] == "*":
                    depth += 1
                    i += 2
                elif text[i] == "*" and i + 1 < n and text[i + 1] == "/":
                    depth -= 1
                    i += 2
                else:
                    if text[i] == "\n":
                        line += 1
                    i += 1
            if has_code:
                buf.append(text[start:i])
            continue

        # Statement terminator
        if ch == ";":
            _flush_stmt()
            i += 1
            continue

        # Whitespace
        if ch.isspace():
            if has_code:
                buf.append(ch)
            if ch == "\n":
                line += 1
            i += 1
            continue

        if not has_code:
            has_code = True
            stmt_start_line = line

        # E'...' / e'...' escape strings
        if ch in ("E", "e") and i + 1 < n and text[i + 1] == "'":
            prev_ok = (i == 0) or (not (text[i - 1].isalnum() or text[i - 1] == "_"))
            if prev_ok:
                start = i
                i += 2
                while i < n:
                    c = text[i]
                    if c == "\n":
                        line += 1
                    if c == "\\" and i + 1 < n:
                        if text[i + 1] == "\n":
                            line += 1
                        i += 2
                        continue
                    if c == "'":
                        if i + 1 < n and text[i + 1] == "'":
                            i += 2
                            continue
                        i += 1
                        break
                    i += 1
                buf.append(text[start:i])
                continue

        # Single-quoted string (including U&'...' prefix char consumed before ')
        if ch == "'":
            start = i
            i += 1
            is_unicode = len(buf) >= 2 and buf[-1] == "&" and buf[-2] in ("U", "u")
            allow_backslash = (not scs) and (not is_unicode)
            while i < n:
                c = text[i]
                if c == "\n":
                    line += 1
                if allow_backslash and c == "\\" and i + 1 < n:
                    if text[i + 1] == "\n":
                        line += 1
                    i += 2
                    continue
                if c == "'":
                    if i + 1 < n and text[i + 1] == "'":
                        i += 2
                        continue
                    i += 1
                    break
                i += 1
            buf.append(text[start:i])
            continue

        # Double-quoted identifier
        if ch == '"':
            start = i
            i += 1
            while i < n:
                c = text[i]
                if c == "\n":
                    line += 1
                if c == '"':
                    if i + 1 < n and text[i + 1] == '"':
                        i += 2
                        continue
                    i += 1
                    break
                i += 1
            buf.append(text[start:i])
            continue

        # Dollar-quoted string: $$...$$ or $tag$...$tag$
        if ch == "$":
            m = _DOLLAR_TAG_RE.match(text, i)
            if m:
                delim = m.group(0)
                end_pos = text.find(delim, m.end())
                if end_pos != -1:
                    chunk = text[i : end_pos + len(delim)]
                    _advance_lines(chunk)
                    buf.append(chunk)
                    i = end_pos + len(delim)
                    continue

        buf.append(ch)
        i += 1

    _flush_stmt()
    return items


def _safe_parse_row_description(payload: bytes) -> list[str]:
    try:
        return _parse_row_description(payload)
    except UnicodeDecodeError:
        ncols = struct.unpack("!H", payload[:2])[0]
        off = 2
        cols: list[str] = []
        for _ in range(ncols):
            end = payload.index(b"\x00", off)
            cols.append(payload[off:end].decode("utf-8", errors="replace"))
            off = end + 1 + 18
        return cols


def _safe_parse_data_row(payload: bytes) -> list[str | None]:
    try:
        return _parse_data_row(payload)
    except UnicodeDecodeError:
        ncols = struct.unpack("!H", payload[:2])[0]
        off = 2
        row: list[str | None] = []
        for _ in range(ncols):
            flen = struct.unpack("!i", payload[off : off + 4])[0]
            off += 4
            if flen == -1:
                row.append(None)
            else:
                row.append(payload[off : off + flen].decode("utf-8", errors="replace"))
                off += flen
        return row


def run_query_safe(client: PgWireClient, sql: str, timeout_s: float) -> dict[str, Any]:
    """Execute a Simple Query ('Q') while handling CopyIn/CopyOut/Notification frames."""
    client.sock.settimeout(max(0.1, timeout_s))
    client._send_msg(b"Q", sql.encode("utf-8") + b"\x00")
    columns: list[str] | None = None
    rows: list[list[str | None]] = []
    command_tag: str | None = None
    sqlstate: str | None = None
    error_message: str | None = None
    while True:
        tag, payload = client._recv_msg()
        if tag == b"T":
            columns = _safe_parse_row_description(payload)
            rows = []
        elif tag == b"D":
            rows.append(_safe_parse_data_row(payload))
        elif tag == b"C":
            command_tag = payload.rstrip(b"\x00").decode("utf-8", errors="replace")
        elif tag == b"E":
            fields = _parse_error_fields(payload)
            sqlstate = fields.get("C")
            error_message = fields.get("M")
        elif tag == b"G":
            # Unexpected CopyInResponse during Simple Query: abort copy stream cleanly.
            client._send_msg(b"f", b"COPY FROM STDIN not supported in differential harness\x00")
        elif tag in (b"H", b"W", b"d", b"c"):
            # Drain CopyOut / CopyBoth responses without stalling.
            continue
        elif tag == b"Z":
            client.tx_status = payload.decode("ascii", errors="replace")
            break
        elif tag in (b"N", b"S", b"I", b"A"):
            continue
    return {
        "columns": columns,
        "rows": rows,
        "command_tag": command_tag,
        "sqlstate": sqlstate,
        "error_message": error_message,
        "tx_status": client.tx_status,
    }


def _row_sort_key(row: list[str | None]) -> tuple[tuple[int, str], ...]:
    return tuple((0, "") if v is None else (1, v) for v in row)


def _rows_equal(
    pg_rows: list[list[str | None]],
    art_rows: list[list[str | None]],
    multiset: bool,
) -> bool:
    if len(pg_rows) != len(art_rows):
        return False
    if not multiset:
        return pg_rows == art_rows
    return sorted(pg_rows, key=_row_sort_key) == sorted(art_rows, key=_row_sort_key)


def _art_error_subbucket(sqlstate: str | None) -> str:
    if sqlstate == "0A000":
        return UNSUPPORTED_0A000
    if sqlstate == "42601":
        return SYNTAX_42601
    return ART_RUNTIME_ERR


def classify_result(
    pg_res: dict[str, Any],
    art_res: dict[str, Any],
    *,
    multiset: bool = False,
) -> tuple[str, str | None, dict[str, Any]]:
    """Classify a single (pg, arterial) query pair into a strict differential bucket."""
    pg_err = pg_res.get("sqlstate")
    art_err = art_res.get("sqlstate")
    pg_tx = pg_res.get("tx_status")
    art_tx = art_res.get("tx_status")
    tx_mismatch = pg_tx != art_tx

    meta: dict[str, Any] = {
        "match_kind": None,
        "col_name_mismatch": False,
        "tx_status_pg": pg_tx,
        "tx_status_art": art_tx,
        "tx_status_mismatch": tx_mismatch,
    }

    if pg_err is None and art_err is None:
        pg_cols = pg_res.get("columns")
        art_cols = art_res.get("columns")
        pg_ncols = len(pg_cols) if pg_cols is not None else 0
        art_ncols = len(art_cols) if art_cols is not None else 0
        pg_rows = pg_res.get("rows") or []
        art_rows = art_res.get("rows") or []

        if pg_ncols != art_ncols or not _rows_equal(pg_rows, art_rows, multiset):
            return SILENT_DIVERGENCE, None, meta

        if pg_cols != art_cols:
            meta["col_name_mismatch"] = True
        meta["match_kind"] = "both_ok"
        return MATCH, None, meta

    if pg_err is not None and art_err is None:
        return PG_ERROR_ART_OK, None, meta

    if pg_err is None and art_err is not None:
        return ART_ERROR_PG_OK, _art_error_subbucket(art_err), meta

    if pg_err == art_err:
        meta["match_kind"] = "both_error"
        return MATCH, None, meta

    return SQLSTATE_DIFF, None, meta


def _stop_proc(proc: subprocess.Popen[bytes] | None) -> None:
    if proc is None or proc.poll() is not None:
        return
    try:
        proc.send_signal(signal.SIGTERM)
        proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
    except subprocess.TimeoutExpired:
        proc.kill()
        proc.wait(timeout=5)
    except OSError:
        pass


def _start_stderr_drainer(proc: subprocess.Popen[bytes]) -> deque[bytes]:
    chunks: deque[bytes] = deque(maxlen=16)

    def _drain() -> None:
        assert proc.stderr is not None
        while True:
            data = proc.stderr.read(1024)
            if not data:
                break
            chunks.append(data)

    t = threading.Thread(target=_drain, daemon=True)
    t.start()
    return chunks


def _stderr_tail(chunks: deque[bytes]) -> str:
    raw = b"".join(chunks)
    if len(raw) > STDERR_TAIL_BYTES:
        raw = raw[-STDERR_TAIL_BYTES:]
    return raw.decode("utf-8", errors="replace").strip()


class EphemeralPostgres:
    """Ephemeral local PostgreSQL server supporting fresh DB creation per suite."""

    def __init__(self, pg_bin: str, pg_lib: str | None = None, base_tmp: str | None = None) -> None:
        self.pg_bin = pg_bin
        self.pg_lib = pg_lib
        self.base_tmp = base_tmp or os.environ.get("TMPDIR") or tempfile.gettempdir()
        self.workdir = ""
        self.pgdata = ""
        self.sockdir = ""
        self.logfile = ""
        self.port = 0
        self.started = False
        self.pg_version = ""
        self.env = os.environ.copy()
        self.env["LC_ALL"] = "C"
        if self.pg_lib:
            existing = self.env.get("LD_LIBRARY_PATH", "")
            self.env["LD_LIBRARY_PATH"] = f"{self.pg_lib}:{existing}" if existing else self.pg_lib

    def __enter__(self) -> "EphemeralPostgres":
        initdb = os.path.join(self.pg_bin, "initdb")
        pg_ctl = os.path.join(self.pg_bin, "pg_ctl")
        for tool in (initdb, pg_ctl):
            if not os.path.isfile(tool):
                raise FileNotFoundError(f"required PostgreSQL binary not found: {tool}")

        self.workdir = tempfile.mkdtemp(prefix="pg_regress_oracle_", dir=self.base_tmp)
        self.pgdata = os.path.join(self.workdir, "data")
        self.sockdir = os.path.join(self.workdir, "sock")
        self.logfile = os.path.join(self.workdir, "postgres.log")
        os.makedirs(self.sockdir, exist_ok=True)
        self.port = _pick_free_port(PG_DEFAULT_HOST)

        subprocess.run(
            [
                initdb,
                "-D", self.pgdata,
                "-U", PG_DEFAULT_USER,
                "--auth=trust",
                "--encoding=UTF8",
                "--no-sync",
            ],
            env=self.env,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        opts = (
            f"-h {PG_DEFAULT_HOST} -p {self.port} -k {self.sockdir} "
            "-c ssl=off -c fsync=off -c synchronous_commit=off -c full_page_writes=off "
            "-c max_connections=50"
        )
        subprocess.run(
            [pg_ctl, "-D", self.pgdata, "-l", self.logfile, "-o", opts, "-w", "start"],
            env=self.env,
            check=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        self.started = True

        adm = self.connect(PG_DEFAULT_DB)
        try:
            ver = run_query_safe(adm, "SELECT version()", timeout_s=5.0)
            if ver["sqlstate"] is not None or not ver["rows"]:
                raise RuntimeError(f"failed to read PostgreSQL version(): {ver}")
            self.pg_version = ver["rows"][0][0] or ""
        finally:
            adm.close()
        return self

    def __exit__(self, *_exc: object) -> None:
        if self.started:
            pg_ctl = os.path.join(self.pg_bin, "pg_ctl")
            subprocess.run(
                [pg_ctl, "-D", self.pgdata, "-m", "immediate", "-w", "stop"],
                env=self.env,
                stdout=subprocess.PIPE,
                stderr=subprocess.PIPE,
                check=False,
            )
            self.started = False
        if self.workdir:
            shutil.rmtree(self.workdir, ignore_errors=True)

    def connect(self, database: str, timeout: float = 10.0) -> PgWireClient:
        return PgWireClient(
            PG_DEFAULT_HOST,
            self.port,
            user=PG_DEFAULT_USER,
            database=database,
            timeout=timeout,
        )

    def create_db(self, name: str) -> None:
        adm = self.connect(PG_DEFAULT_DB)
        try:
            res = run_query_safe(adm, f'CREATE DATABASE "{name}"', timeout_s=10.0)
            if res["sqlstate"] is not None:
                raise RuntimeError(f"CREATE DATABASE {name} failed: {res}")
        finally:
            adm.close()

    def drop_db(self, name: str) -> None:
        adm = self.connect(PG_DEFAULT_DB)
        try:
            run_query_safe(adm, f'DROP DATABASE IF EXISTS "{name}" WITH (FORCE)', timeout_s=10.0)
        except OSError:
            pass
        finally:
            adm.close()


def _truncate_sql(sql: str) -> str:
    one_line = " ".join(sql.split())
    if len(one_line) <= MAX_SQL_PREVIEW:
        return one_line
    return one_line[: MAX_SQL_PREVIEW - 3] + "..."


def _compact_res(res: dict[str, Any] | None) -> dict[str, Any] | None:
    if res is None:
        return None
    rows = res.get("rows") or []
    return {
        "columns": res.get("columns"),
        "row_count": len(rows),
        "rows_sample": rows[:MAX_STORED_ROWS],
        "sqlstate": res.get("sqlstate"),
        "error_message": res.get("error_message"),
        "tx_status": res.get("tx_status"),
        "command_tag": res.get("command_tag"),
    }


def _safe_db_name(suite_name: str, seq: int) -> str:
    cleaned = _DB_IDENT_SAFE_RE.sub("_", suite_name).strip("_").lower() or "suite"
    return f"regress_{seq}_{cleaned[:40]}"


def run_suite(
    suite_name: str,
    sql_path: str,
    seq: int,
    pg_server: EphemeralPostgres,
    repo: str,
    arterial_bin: str,
    workdir: str,
    *,
    file_timeout: float,
    query_timeout: float,
    limit_per_file: int | None,
    multiset: bool,
    setup_sql: str | None = None,
) -> dict[str, Any]:
    with open(sql_path, "r", encoding="utf-8", errors="replace") as fh:
        raw_sql = fh.read()

    setup_items: list[SqlItem] = []
    if setup_sql is not None:
        with open(setup_sql, "r", encoding="utf-8", errors="replace") as fh:
            setup_items = [it for it in split_pg_sql(fh.read()) if it.kind == "sql"]

    all_items = split_pg_sql(raw_sql)
    meta_items = [it for it in all_items if it.kind == "meta"]
    sql_items = [it for it in all_items if it.kind == "sql"]
    truncated_by_limit = False
    if limit_per_file is not None and len(sql_items) > limit_per_file:
        sql_items = sql_items[:limit_per_file]
        truncated_by_limit = True

    counts: Counter[str] = Counter()
    sub_counts: Counter[str] = Counter()
    counts[SKIPPED_META] = len(meta_items)
    match_ok = 0
    match_err = 0
    col_name_diffs = 0
    tx_status_mismatches = 0
    divergences: list[dict[str, Any]] = []
    crashed = False
    crash_reason: str | None = None
    timed_out = False

    db_name = _safe_db_name(suite_name, seq)
    art_db_path = os.path.join(workdir, f"{db_name}.db")
    art_proc: subprocess.Popen[bytes] | None = None
    art_stderr: deque[bytes] = deque()
    pg_client: PgWireClient | None = None
    art_client: PgWireClient | None = None

    t0 = time.monotonic()
    deadline = t0 + file_timeout

    try:
        pg_server.create_db(db_name)
        art_proc, art_port = _start_arterial_server(repo, arterial_bin, art_db_path)
        art_stderr = _start_stderr_drainer(art_proc)

        pg_client = pg_server.connect(db_name, timeout=query_timeout)
        art_client = PgWireClient(
            PG_DEFAULT_HOST,
            art_port,
            user=PG_DEFAULT_USER,
            database=PG_DEFAULT_DB,
            timeout=query_timeout,
        )

        for s_item in setup_items:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                raise TimeoutError(f"setup-sql timed out after {file_timeout:.1f}s")
            q_timeout = min(query_timeout, max(0.2, remaining))
            run_query_safe(pg_client, s_item.sql, timeout_s=q_timeout)
            run_query_safe(art_client, s_item.sql, timeout_s=q_timeout)

        for item in sql_items:
            remaining = deadline - time.monotonic()
            if remaining <= 0:
                timed_out = True
                counts[CRASH] += 1
                crash_reason = f"file timeout after {file_timeout:.1f}s at line {item.line}"
                divergences.append(
                    {
                        "suite": suite_name,
                        "line": item.line,
                        "bucket": CRASH,
                        "sub_bucket": "FILE_TIMEOUT",
                        "sql": _truncate_sql(item.sql),
                        "error": crash_reason,
                    }
                )
                break

            q_timeout = min(query_timeout, max(0.2, remaining))

            # Execute against PostgreSQL 17 oracle first.
            try:
                pg_res = run_query_safe(pg_client, item.sql, timeout_s=q_timeout)
            except (OSError, ConnectionError, RuntimeError, socket.timeout) as exc:
                crashed = True
                crash_reason = f"PG oracle error at line {item.line}: {exc}"
                counts[CRASH] += 1
                divergences.append(
                    {
                        "suite": suite_name,
                        "line": item.line,
                        "bucket": CRASH,
                        "sub_bucket": "PG_ORACLE_ERR",
                        "sql": _truncate_sql(item.sql),
                        "error": crash_reason,
                    }
                )
                break

            # Execute against arterial-sql.
            try:
                art_res = run_query_safe(art_client, item.sql, timeout_s=q_timeout)
            except (OSError, ConnectionError, RuntimeError, socket.timeout) as exc:
                crashed = True
                rc = art_proc.poll()
                tail = _stderr_tail(art_stderr)
                kind = "QUERY_TIMEOUT" if isinstance(exc, (socket.timeout, TimeoutError)) else "ARTERIAL_CRASH"
                crash_reason = f"{kind} at line {item.line}: {exc} (rc={rc})"
                counts[CRASH] += 1
                divergences.append(
                    {
                        "suite": suite_name,
                        "line": item.line,
                        "bucket": CRASH,
                        "sub_bucket": kind,
                        "sql": _truncate_sql(item.sql),
                        "error": crash_reason,
                        "stderr_tail": tail,
                        "pg": _compact_res(pg_res),
                    }
                )
                break

            bucket, sub_bucket, meta = classify_result(pg_res, art_res, multiset=multiset)
            counts[bucket] += 1
            if sub_bucket is not None:
                sub_counts[sub_bucket] += 1
            if meta["match_kind"] == "both_ok":
                match_ok += 1
            elif meta["match_kind"] == "both_error":
                match_err += 1
            if meta["col_name_mismatch"]:
                col_name_diffs += 1
            if meta["tx_status_mismatch"]:
                tx_status_mismatches += 1

            if bucket != MATCH:
                divergences.append(
                    {
                        "suite": suite_name,
                        "line": item.line,
                        "bucket": bucket,
                        "sub_bucket": sub_bucket,
                        "sql": _truncate_sql(item.sql),
                        "tx_status_mismatch": meta["tx_status_mismatch"],
                        "pg": _compact_res(pg_res),
                        "art": _compact_res(art_res),
                    }
                )

    except Exception as exc:  # noqa: BLE001
        crashed = True
        tail = _stderr_tail(art_stderr) if art_stderr else ""
        crash_reason = f"suite setup/runtime failure: {exc}"
        counts[CRASH] += 1
        divergences.append(
            {
                "suite": suite_name,
                "line": 0,
                "bucket": CRASH,
                "sub_bucket": "SETUP_ERR",
                "sql": "",
                "error": crash_reason,
                "stderr_tail": tail,
            }
        )
    finally:
        if pg_client is not None:
            pg_client.close()
        if art_client is not None:
            art_client.close()
        _stop_proc(art_proc)
        for suffix in ("", "-wal", "-shm"):
            p = art_db_path + suffix
            if os.path.exists(p):
                try:
                    os.remove(p)
                except OSError:
                    pass
        pg_server.drop_db(db_name)

    elapsed = time.monotonic() - t0
    executed = sum(
        counts[b]
        for b in (MATCH, SILENT_DIVERGENCE, PG_ERROR_ART_OK, ART_ERROR_PG_OK, SQLSTATE_DIFF, CRASH)
    )
    return {
        "suite": suite_name,
        "sql_file": os.path.basename(sql_path),
        "total_sql_in_file": len(sql_items) if not truncated_by_limit else len([it for it in all_items if it.kind == "sql"]),
        "executed": executed,
        "skipped_meta": counts[SKIPPED_META],
        "truncated_by_limit": truncated_by_limit,
        "timed_out": timed_out,
        "crashed": crashed,
        "crash_reason": crash_reason,
        "elapsed_s": round(elapsed, 3),
        "counts": {
            MATCH: counts[MATCH],
            SILENT_DIVERGENCE: counts[SILENT_DIVERGENCE],
            PG_ERROR_ART_OK: counts[PG_ERROR_ART_OK],
            ART_ERROR_PG_OK: counts[ART_ERROR_PG_OK],
            SYNTAX_42601: sub_counts[SYNTAX_42601],
            UNSUPPORTED_0A000: sub_counts[UNSUPPORTED_0A000],
            ART_RUNTIME_ERR: sub_counts[ART_RUNTIME_ERR],
            SQLSTATE_DIFF: counts[SQLSTATE_DIFF],
            CRASH: counts[CRASH],
            SKIPPED_META: counts[SKIPPED_META],
        },
        "match_ok": match_ok,
        "match_err": match_err,
        "col_name_diffs": col_name_diffs,
        "tx_status_mismatches": tx_status_mismatches,
        "divergences": divergences,
    }


def _collect_samples(report: dict[str, Any], bucket: str, sub_bucket: str | None = None, limit: int = DEFAULT_SAMPLE_LIMIT) -> list[dict[str, Any]]:
    out: list[dict[str, Any]] = []
    for s in report["suites"]:
        for d in s["divergences"]:
            if d["bucket"] != bucket:
                continue
            if sub_bucket is not None and d.get("sub_bucket") != sub_bucket:
                continue
            out.append(d)
            if len(out) >= limit:
                return out
    return out


def _format_sample(d: dict[str, Any]) -> str:
    loc = f"{d['suite']}.sql:{d['line']}"
    sql = d.get("sql", "")
    if d["bucket"] == CRASH:
        return f"- `{loc}` [{d.get('sub_bucket')}] `{sql}` — {d.get('error')}"
    pg = d.get("pg") or {}
    art = d.get("art") or {}
    if d["bucket"] == SILENT_DIVERGENCE:
        return (
            f"- `{loc}` `{sql}` — PG cols={pg.get('columns')} rows={pg.get('rows_sample')[:3]} "
            f"(n={pg.get('row_count')}) vs ART cols={art.get('columns')} rows={art.get('rows_sample')[:3]} "
            f"(n={art.get('row_count')})"
        )
    if d["bucket"] == PG_ERROR_ART_OK:
        return (
            f"- `{loc}` `{sql}` — PG err `{pg.get('sqlstate')}` ({pg.get('error_message')}) "
            f"vs ART OK (n={art.get('row_count')})"
        )
    if d["bucket"] == ART_ERROR_PG_OK:
        return (
            f"- `{loc}` `{sql}` — PG OK (n={pg.get('row_count')}) "
            f"vs ART err `{art.get('sqlstate')}` ({art.get('error_message')})"
        )
    return (
        f"- `{loc}` `{sql}` — PG err `{pg.get('sqlstate')}` vs ART err `{art.get('sqlstate')}` "
        f"({art.get('error_message')})"
    )


def render_markdown(report: dict[str, Any]) -> str:
    lines: list[str] = []
    lines.append(f"Oracle: {report['pg_version']}")
    lines.append(
        f"Mode: {'multiset' if report['multiset'] else 'exact-order'} | "
        f"file_timeout={report['file_timeout_s']}s | query_timeout={report['query_timeout_s']}s | "
        f"suites={len(report['suites'])}"
    )
    lines.append("")
    lines.append(
        "| Suite | Exec | Meta | MATCH (OK/Err) | SILENT_DIV | PG_ERR_ART_OK | "
        "42601 | 0A000 | ART_RT | STATE_DIFF | CRASH | TX_DIFF | Time(s) |"
    )
    lines.append("|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|")
    for s in report["suites"]:
        c = s["counts"]
        lines.append(
            f"| {s['suite']} | {s['executed']} | {c[SKIPPED_META]} | "
            f"{c[MATCH]} ({s['match_ok']}/{s['match_err']}) | {c[SILENT_DIVERGENCE]} | "
            f"{c[PG_ERROR_ART_OK]} | {c[SYNTAX_42601]} | {c[UNSUPPORTED_0A000]} | "
            f"{c[ART_RUNTIME_ERR]} | {c[SQLSTATE_DIFF]} | {c[CRASH]} | "
            f"{s['tx_status_mismatches']} | {s['elapsed_s']:.2f} |"
        )
    t = report["totals"]
    lines.append(
        f"| **TOTAL** | **{t['executed']}** | **{t[SKIPPED_META]}** | "
        f"**{t[MATCH]} ({t['match_ok']}/{t['match_err']})** | **{t[SILENT_DIVERGENCE]}** | "
        f"**{t[PG_ERROR_ART_OK]}** | **{t[SYNTAX_42601]}** | **{t[UNSUPPORTED_0A000]}** | "
        f"**{t[ART_RUNTIME_ERR]}** | **{t[SQLSTATE_DIFF]}** | **{t[CRASH]}** | "
        f"**{t['tx_status_mismatches']}** | **{t['elapsed_s']:.2f}** |"
    )
    if t["col_name_diffs"]:
        lines.append("")
        lines.append(f"Note: {t['col_name_diffs']} MATCH(both_ok) statements had identical column count/rows but differing column names.")

    sections = [
        ("Sample SILENT_DIVERGENCE", SILENT_DIVERGENCE, None),
        ("Sample PG_ERROR_ART_OK", PG_ERROR_ART_OK, None),
        ("Sample UNSUPPORTED_0A000", ART_ERROR_PG_OK, UNSUPPORTED_0A000),
        ("Sample SYNTAX_42601", ART_ERROR_PG_OK, SYNTAX_42601),
        ("Sample CRASH", CRASH, None),
    ]
    for title, bucket, sub in sections:
        samples = _collect_samples(report, bucket, sub)
        if not samples:
            continue
        lines.append("")
        lines.append(f"### {title}")
        for d in samples:
            lines.append(_format_sample(d))
    return "\n".join(lines)


def _compute_totals(suites: list[dict[str, Any]]) -> dict[str, Any]:
    totals: dict[str, Any] = {
        "executed": 0,
        MATCH: 0,
        SILENT_DIVERGENCE: 0,
        PG_ERROR_ART_OK: 0,
        ART_ERROR_PG_OK: 0,
        SYNTAX_42601: 0,
        UNSUPPORTED_0A000: 0,
        ART_RUNTIME_ERR: 0,
        SQLSTATE_DIFF: 0,
        CRASH: 0,
        SKIPPED_META: 0,
        "match_ok": 0,
        "match_err": 0,
        "col_name_diffs": 0,
        "tx_status_mismatches": 0,
        "elapsed_s": 0.0,
    }
    for s in suites:
        totals["executed"] += s["executed"]
        totals["match_ok"] += s["match_ok"]
        totals["match_err"] += s["match_err"]
        totals["col_name_diffs"] += s["col_name_diffs"]
        totals["tx_status_mismatches"] += s["tx_status_mismatches"]
        totals["elapsed_s"] += s["elapsed_s"]
        for k in (
            MATCH,
            SILENT_DIVERGENCE,
            PG_ERROR_ART_OK,
            ART_ERROR_PG_OK,
            SYNTAX_42601,
            UNSUPPORTED_0A000,
            ART_RUNTIME_ERR,
            SQLSTATE_DIFF,
            CRASH,
            SKIPPED_META,
        ):
            totals[k] += s["counts"][k]
    totals["elapsed_s"] = round(totals["elapsed_s"], 3)
    return totals


def run_self_test() -> int:
    sample_sql = r"""
-- line comment with ; inside
/* outer /* nested ; comment */ still comment */
SELECT 'a;b''c', E'x\';y', $tag$semi;colon $inner$ ok$tag$, "col;name";
\pset null '(null)'
COPY foo FROM STDIN NULL 'null';
1	2	3
4	5	6
\.
SELECT 1;
SET standard_conforming_strings = off;
SELECT 'a\'b';
RESET standard_conforming_strings;
COPY bar FROM :'filename';
:show_data;
;
SELECT $$done$$;
"""
    items = split_pg_sql(sample_sql)
    sql_items = [it for it in items if it.kind == "sql"]
    meta_items = [it for it in items if it.kind == "meta"]
    assert len(sql_items) == 6, f"expected 6 sql items, got {len(sql_items)}: {sql_items}"
    assert [m.reason for m in meta_items] == ["psql_meta", "copy_stdin", "copy_psql_var", "psql_var_macro"], (
        f"unexpected meta items: {meta_items}"
    )
    assert sql_items[2].sql == "SET standard_conforming_strings = off"
    assert sql_items[3].sql == r"SELECT 'a\'b'"
    assert sql_items[5].sql == "SELECT $$done$$"

    # Classifier checks
    ok_a = {"columns": ["x"], "rows": [["1"], [None]], "sqlstate": None, "tx_status": "I"}
    ok_b = {"columns": ["x"], "rows": [[None], ["1"]], "sqlstate": None, "tx_status": "I"}
    ok_col = {"columns": ["y"], "rows": [["1"], [None]], "sqlstate": None, "tx_status": "I"}
    err_div = {"columns": None, "rows": [], "sqlstate": "22012", "tx_status": "I"}
    err_syn = {"columns": None, "rows": [], "sqlstate": "42601", "tx_status": "I"}
    err_uns = {"columns": None, "rows": [], "sqlstate": "0A000", "tx_status": "I"}
    err_rt = {"columns": None, "rows": [], "sqlstate": "42P01", "tx_status": "E"}

    assert classify_result(ok_a, ok_a)[0] == MATCH
    assert classify_result(ok_a, ok_b, multiset=False)[0] == SILENT_DIVERGENCE
    assert classify_result(ok_a, ok_b, multiset=True)[0] == MATCH
    b, _, m = classify_result(ok_a, ok_col)
    assert b == MATCH and m["col_name_mismatch"] is True
    assert classify_result(err_div, ok_a)[0] == PG_ERROR_ART_OK
    assert classify_result(ok_a, err_syn)[:2] == (ART_ERROR_PG_OK, SYNTAX_42601)
    assert classify_result(ok_a, err_uns)[:2] == (ART_ERROR_PG_OK, UNSUPPORTED_0A000)
    assert classify_result(ok_a, err_rt)[:2] == (ART_ERROR_PG_OK, ART_RUNTIME_ERR)
    b, _, m = classify_result(err_div, err_rt)
    assert b == SQLSTATE_DIFF and m["tx_status_mismatch"] is True
    assert classify_result(err_div, err_div)[0] == MATCH

    p = _build_parser()
    assert p.parse_args(["--self-test"]).setup_sql is None
    assert p.parse_args(["--setup-sql", "/tmp/test_setup.sql"]).setup_sql == "/tmp/test_setup.sql"

    print("self-test PASS: splitter (6 sql, 4 meta, nested comments, E-string, dollar-quote, scs=off, COPY STDIN) & classifier ok")
    return 0


def _build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(description="Differential upstream PostgreSQL regression harness for arterial-sql.")
    p.add_argument("--pg-bin", default=os.environ.get("PG_BIN"), help="Directory containing initdb and pg_ctl (or PG_BIN).")
    p.add_argument("--pg-lib", default=os.environ.get("PG_LIB"), help="Directory prepended to LD_LIBRARY_PATH for PG (or PG_LIB).")
    p.add_argument("--corpus-dir", default=os.environ.get("PG_REGRESS_DIR"), help="Directory containing PG regress *.sql files (or PG_REGRESS_DIR).")
    p.add_argument(
        "--repo",
        default=os.path.dirname(_SCRIPT_DIR),
        help="arterial-sql repository root containing load.lisp.",
    )
    p.add_argument(
        "--arterial",
        default=os.environ.get("ARTERIAL", os.environ.get("ARTERIAL_BIN", "arterial")),
        help="Path or name of the arterial executable.",
    )
    p.add_argument("--suites", help="Comma-separated suite names (without .sql); defaults to all *.sql in --corpus-dir.")
    p.add_argument("--setup-sql", default=None, help="Optional SQL file executed before each suite on both PG and arterial-sql.")
    p.add_argument("--limit-per-file", type=int, help="Maximum non-meta SQL statements to run per file.")
    p.add_argument("--file-timeout", type=float, default=DEFAULT_FILE_TIMEOUT_S, help="Per-file timeout in seconds (default: 30).")
    p.add_argument("--query-timeout", type=float, default=DEFAULT_QUERY_TIMEOUT_S, help="Per-query timeout in seconds (default: 5).")
    p.add_argument("--multiset", action="store_true", help="Compare rows as multisets instead of exact order.")
    p.add_argument("--json-out", help="Write full JSON report to this path.")
    p.add_argument("--self-test", action="store_true", help="Run splitter and classifier self-tests.")
    return p


def main(argv: list[str] | None = None) -> int:
    parser = _build_parser()
    args = parser.parse_args(argv)

    if args.self_test:
        return run_self_test()

    if not args.pg_bin:
        parser.error("--pg-bin or PG_BIN is required")
    if not args.corpus_dir:
        parser.error("--corpus-dir or PG_REGRESS_DIR is required")
    if not os.path.isdir(args.corpus_dir):
        parser.error(f"corpus directory does not exist: {args.corpus_dir}")
    if args.setup_sql is not None and not os.path.isfile(args.setup_sql):
        parser.error(f"setup SQL file not found: {args.setup_sql}")

    if args.suites:
        suite_names = [s.strip() for s in args.suites.split(",") if s.strip()]
    else:
        suite_names = sorted(
            f[:-4] for f in os.listdir(args.corpus_dir) if f.endswith(".sql")
        )
    if not suite_names:
        parser.error("no suites selected")

    for name in suite_names:
        path = os.path.join(args.corpus_dir, f"{name}.sql")
        if not os.path.isfile(path):
            parser.error(f"suite SQL file not found: {path}")

    base_tmp = os.environ.get("TMPDIR") or tempfile.gettempdir()
    art_workdir = tempfile.mkdtemp(prefix="pg_regress_art_", dir=base_tmp)
    suite_results: list[dict[str, Any]] = []
    try:
        with EphemeralPostgres(args.pg_bin, pg_lib=args.pg_lib, base_tmp=base_tmp) as pg_server:
            for seq, name in enumerate(suite_names):
                path = os.path.join(args.corpus_dir, f"{name}.sql")
                res = run_suite(
                    name,
                    path,
                    seq,
                    pg_server,
                    args.repo,
                    args.arterial,
                    art_workdir,
                    file_timeout=args.file_timeout,
                    query_timeout=args.query_timeout,
                    limit_per_file=args.limit_per_file,
                    multiset=args.multiset,
                    setup_sql=args.setup_sql,
                )
                suite_results.append(res)
                c = res["counts"]
                print(
                    f"[{seq + 1:02d}/{len(suite_names):02d}] {name}: "
                    f"exec={res['executed']} match={c[MATCH]}({res['match_ok']}/{res['match_err']}) "
                    f"sdiv={c[SILENT_DIVERGENCE]} pg_err={c[PG_ERROR_ART_OK]} "
                    f"42601={c[SYNTAX_42601]} 0A000={c[UNSUPPORTED_0A000]} "
                    f"rt={c[ART_RUNTIME_ERR]} state={c[SQLSTATE_DIFF]} crash={c[CRASH]} "
                    f"({res['elapsed_s']:.2f}s)",
                    file=sys.stderr,
                    flush=True,
                )

            report = {
                "schema_version": 1,
                "pg_version": pg_server.pg_version,
                "multiset": args.multiset,
                "file_timeout_s": args.file_timeout,
                "query_timeout_s": args.query_timeout,
                "limit_per_file": args.limit_per_file,
                "setup_sql": args.setup_sql,
                "suites": suite_results,
                "totals": _compute_totals(suite_results),
            }
    finally:
        shutil.rmtree(art_workdir, ignore_errors=True)

    if args.json_out:
        os.makedirs(os.path.dirname(os.path.abspath(args.json_out)), exist_ok=True)
        with open(args.json_out, "w", encoding="utf-8") as fh:
            json.dump(report, fh, indent=2, ensure_ascii=False)
            fh.write("\n")

    print(render_markdown(report))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
