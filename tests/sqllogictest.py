#!/usr/bin/env python3
"""Differential sqllogictest runner: arterial-sql vs Python sqlite3.

Protocol for ASQL_MODE=slt (over stdin/stdout, UTF-8, byte-length framed):
  Request:  EXEC <byte_len>\n<utf8 sql bytes>\n   OR   QUERY <byte_len>\n<utf8 sql bytes>\n   OR   QUIT\n
  Response: OK\n
            ERR <code_token> <message>\n
            ROWS <nrows> <ncols>\n<cell lines: NULL | VAL <byte_len>\n<utf8>\n | BLOBHEX <hex_len>\n<hex>\n | BLOB <byte_len>\n<raw>\n>
"""
import argparse
import hashlib
import json
import os
import re
import sqlite3
import subprocess
import sys
import tempfile
import time


DEFAULT_ARTERIAL = os.environ.get("ARTERIAL", os.environ.get("ARTERIAL_BIN", "arterial"))
DEFAULT_SBCL = os.environ.get("SBCL", "sbcl")
_ASCII_HEX_RE = re.compile(rb"[0-9a-fA-F]*")


class SltClient:
    def __init__(self, cl: str, repo: str, db_path: str, buf_pages: int = 256):
        env = os.environ.copy()
        env["ASQL_ROOT"] = repo
        env["ASQL_MODE"] = "slt"
        env["ASQL_DB"] = db_path
        env["ASQL_DIALECT"] = "sqlite"
        env["ASQL_BUFFER_PAGES"] = str(buf_pages)
        load_lisp = os.path.join(repo, "load.lisp")
        if cl == "arterial":
            cmd = [DEFAULT_ARTERIAL, "run", load_lisp]
        elif cl == "sbcl":
            cmd = [DEFAULT_SBCL, "--noinform", "--non-interactive", "--load", load_lisp]
        else:
            raise ValueError(f"unknown cl: {cl}")
        self._stderr_file = tempfile.TemporaryFile()
        ok = False
        try:
            self.proc = subprocess.Popen(
                cmd,
                stdin=subprocess.PIPE,
                stdout=subprocess.PIPE,
                stderr=self._stderr_file,
                env=env,
            )
            # Wait for ready banner
            banner = self.proc.stdout.readline()
            if not banner or not banner.startswith(b"READY"):
                stderr = self._read_stderr()
                raise RuntimeError(f"engine failed to start: banner={banner!r} stderr={stderr}")
            ok = True
        except BaseException:
            if hasattr(self, "proc") and self.proc.poll() is None:
                self.proc.kill()
                try:
                    self.proc.wait(timeout=3)
                except BaseException:
                    pass
            raise
        finally:
            if not ok and not self._stderr_file.closed:
                self._stderr_file.close()

    def _read_stderr(self) -> str:
        if self._stderr_file is None or self._stderr_file.closed:
            return ""
        fd = self._stderr_file.fileno()
        chunks = []
        offset = 0
        while True:
            chunk = os.pread(fd, 65536, offset)
            if not chunk:
                break
            chunks.append(chunk)
            offset += len(chunk)
        return b"".join(chunks).decode("utf-8", errors="replace")

    def _send(self, kind: str, sql: str) -> None:
        raw = sql.encode("utf-8")
        self.proc.stdin.write(f"{kind} {len(raw)}\n".encode("ascii"))
        self.proc.stdin.write(raw)
        self.proc.stdin.write(b"\n")
        self.proc.stdin.flush()

    def execute(self, sql: str):
        self._send("EXEC", sql)
        line = self.proc.stdout.readline()
        if not line:
            stderr = self._read_stderr()
            raise RuntimeError(f"EOF from engine on EXEC; stderr={stderr}")
        text = line.decode("utf-8", errors="replace").rstrip("\r\n")
        if text == "OK":
            return True, None
        if text.startswith("ERR "):
            return False, text
        raise RuntimeError(f"unexpected EXEC response: {text!r}")

    def query(self, sql: str):
        self._send("QUERY", sql)
        line = self.proc.stdout.readline()
        if not line:
            stderr = self._read_stderr()
            raise RuntimeError(f"EOF from engine on QUERY; stderr={stderr}")
        text = line.decode("utf-8", errors="replace").rstrip("\r\n")
        if text.startswith("ERR "):
            return False, text
        if not text.startswith("ROWS "):
            raise RuntimeError(f"unexpected QUERY response: {text!r}")
        parts = text.split()
        if len(parts) != 3:
            raise RuntimeError(f"malformed ROWS header: {text!r}")
        nrows, ncols = int(parts[1]), int(parts[2])
        rows = []
        for _ in range(nrows):
            row = []
            for _ in range(ncols):
                cell_hdr = self.proc.stdout.readline().decode("utf-8", errors="replace").rstrip("\r\n")
                if cell_hdr == "NULL":
                    row.append(None)
                elif cell_hdr.startswith("BLOBHEX "):
                    hdr_parts = cell_hdr.split()
                    if len(hdr_parts) != 2:
                        stderr = self._read_stderr()
                        raise RuntimeError(f"malformed BLOBHEX header: {cell_hdr!r}; stderr={stderr}")
                    try:
                        hlen = int(hdr_parts[1])
                    except ValueError as exc:
                        stderr = self._read_stderr()
                        raise RuntimeError(f"malformed BLOBHEX header: {cell_hdr!r}; stderr={stderr}") from exc
                    if hlen < 0 or (hlen % 2) != 0:
                        stderr = self._read_stderr()
                        raise RuntimeError(f"invalid BLOBHEX length {hlen}: {cell_hdr!r}; stderr={stderr}")
                    raw_hex = self.proc.stdout.read(hlen)
                    if len(raw_hex) != hlen:
                        stderr = self._read_stderr()
                        raise RuntimeError(f"truncated BLOBHEX payload: expected {hlen}, got {len(raw_hex)}; stderr={stderr}")
                    trail = self.proc.stdout.read(1)  # trailing newline
                    if trail != b"\n":
                        stderr = self._read_stderr()
                        raise RuntimeError(f"missing BLOBHEX newline terminator: got {trail!r}; stderr={stderr}")
                    if _ASCII_HEX_RE.fullmatch(raw_hex) is None:
                        stderr = self._read_stderr()
                        raise RuntimeError(f"invalid BLOBHEX payload: {raw_hex!r}; stderr={stderr}")
                    row.append(bytes.fromhex(raw_hex.decode("ascii")))
                elif cell_hdr.startswith("BLOB "):
                    blen = int(cell_hdr.split()[1])
                    raw = self.proc.stdout.read(blen)
                    self.proc.stdout.read(1)  # trailing newline
                    row.append(raw)
                elif cell_hdr.startswith("VAL "):
                    vlen = int(cell_hdr.split()[1])
                    raw = self.proc.stdout.read(vlen)
                    self.proc.stdout.read(1)  # trailing newline
                    row.append(raw.decode("utf-8"))
                else:
                    raise RuntimeError(f"malformed cell header: {cell_hdr!r}")
            rows.append(row)
        return True, rows

    def close(self):
        try:
            if self.proc.poll() is None:
                try:
                    self.proc.stdin.write(b"QUIT\n")
                    self.proc.stdin.flush()
                except BrokenPipeError:
                    pass
                try:
                    self.proc.wait(timeout=3)
                except subprocess.TimeoutExpired:
                    self.proc.kill()
                    self.proc.wait(timeout=3)
        finally:
            if self._stderr_file is not None and not self._stderr_file.closed:
                self._stderr_file.close()


def parse_slt(path: str):
    """Parse SQLite sqllogictest file into list of records."""
    with open(path, "r", encoding="utf-8") as f:
        lines = [line.rstrip("\n") for line in f]
    records = []
    i = 0
    while i < len(lines):
        line = lines[i].strip()
        lineno = i + 1
        if not line or line.startswith("#"):
            i += 1
            continue
        if line.startswith("statement "):
            expect = line.split()[1]
            if expect not in ("ok", "error"):
                raise ValueError(f"{path}:{lineno}: bad statement expectation {expect!r}")
            i += 1
            sql_lines = []
            while i < len(lines) and lines[i].strip() != "":
                sql_lines.append(lines[i])
                i += 1
            records.append({"kind": "statement", "expect": expect, "sql": "\n".join(sql_lines), "line": lineno})
        elif line.startswith("query "):
            parts = line.split()
            types = parts[1]
            sort_mode = parts[2] if len(parts) > 2 else "nosort"
            if sort_mode not in ("nosort", "rowsort", "valuesort"):
                raise ValueError(f"{path}:{lineno}: bad sort mode {sort_mode!r}")
            i += 1
            sql_lines = []
            while i < len(lines) and lines[i].strip() != "----" and lines[i].strip() != "":
                sql_lines.append(lines[i])
                i += 1
            expected = None
            if i < len(lines) and lines[i].strip() == "----":
                i += 1
                exp_lines = []
                while i < len(lines) and lines[i].strip() != "":
                    exp_lines.append(lines[i])
                    i += 1
                expected = exp_lines
            records.append({
                "kind": "query",
                "types": types,
                "sort": sort_mode,
                "sql": "\n".join(sql_lines),
                "expected": expected,
                "line": lineno,
            })
        else:
            raise ValueError(f"{path}:{lineno}: unrecognized directive {line!r}")
    return records


def format_cell_for_type(val, tchar: str) -> str:
    if val is None:
        return "NULL"
    if tchar == "I":
        if isinstance(val, bool):
            return "1" if val else "0"
        if isinstance(val, (int,)):
            return str(val)
        if isinstance(val, float):
            return str(int(val))
        return str(int(float(str(val))))
    if tchar == "R":
        return f"{float(val):.3f}"
    if tchar == "T":
        if isinstance(val, bytes):
            return val.hex()
        s = str(val)
        return "(empty)" if s == "" else s
    raise ValueError(f"unknown column type char: {tchar!r}")


def format_sqlite_rows(rows, types: str, sort_mode: str):
    out_rows = [[format_cell_for_type(val, types[idx]) for idx, val in enumerate(row)] for row in rows]
    if sort_mode == "rowsort":
        out_rows.sort()
    flat = [cell for row in out_rows for cell in row]
    if sort_mode == "valuesort":
        flat.sort()
    return flat


def format_engine_rows(rows, types: str, sort_mode: str):
    def conv(raw, tchar):
        if raw is None:
            return "NULL"
        if tchar == "I":
            return str(int(float(raw)))
        if tchar == "R":
            return f"{float(raw):.3f}"
        if tchar == "T":
            if isinstance(raw, bytes):
                return raw.hex()
            return "(empty)" if raw == "" else raw
        raise ValueError(f"unknown column type char: {tchar!r}")

    out_rows = []
    for row in rows:
        assert len(row) == len(types), f"column count mismatch: got {len(row)}, expected {len(types)}"
        out_rows.append([conv(val, types[idx]) for idx, val in enumerate(row)])
    if sort_mode == "rowsort":
        out_rows.sort()
    flat = [cell for row in out_rows for cell in row]
    if sort_mode == "valuesort":
        flat.sort()
    return flat


def run_suite(suite_path: str, cl: str, repo: str, db_path: str, json_out: str | None):
    records = parse_slt(suite_path)
    assert len(records) > 0, f"suite {suite_path} is empty"
    t0 = time.monotonic()

    sq_conn = sqlite3.connect(":memory:")
    sq_conn.isolation_level = None  # autocommit; SQL controls BEGIN/COMMIT/ROLLBACK
    client = SltClient(cl=cl, repo=repo, db_path=db_path)

    passed = 0
    failed = 0
    failures = []
    try:
        for rec in records:
            sql = rec["sql"]
            lineno = rec["line"]
            if rec["kind"] == "statement":
                expect_ok = rec["expect"] == "ok"
                # Reference sqlite3 check
                sq_ok = True
                sq_err = None
                try:
                    sq_conn.execute(sql)
                except sqlite3.Error as exc:
                    sq_ok = False
                    sq_err = str(exc)
                assert sq_ok == expect_ok, (
                    f"ORACLE_BUG line {lineno}: sqlite3 gave ok={sq_ok} ({sq_err}), "
                    f"suite expected {rec['expect']} for SQL: {sql}"
                )
                eng_ok, eng_err = client.execute(sql)
                if eng_ok == expect_ok:
                    passed += 1
                else:
                    failed += 1
                    failures.append({
                        "line": lineno,
                        "kind": "statement",
                        "sql": sql,
                        "expected": rec["expect"],
                        "got": "ok" if eng_ok else eng_err,
                    })
            else:
                types = rec["types"]
                sort_mode = rec["sort"]
                sq_rows = sq_conn.execute(sql).fetchall()
                sq_flat = format_sqlite_rows(sq_rows, types, sort_mode)
                if rec["expected"] is not None:
                    # Also validate suite's own expected values against sqlite3 when present
                    if sq_flat != rec["expected"]:
                        # Check for 'values hashing' not used here; strict match required
                        raise AssertionError(
                            f"ORACLE_BUG line {lineno}: sqlite3={sq_flat} != suite={rec['expected']} for SQL: {sql}"
                        )
                eng_ok, eng_res = client.query(sql)
                if not eng_ok:
                    failed += 1
                    failures.append({
                        "line": lineno,
                        "kind": "query",
                        "sql": sql,
                        "expected": sq_flat,
                        "got": eng_res,
                    })
                    continue
                try:
                    eng_flat = format_engine_rows(eng_res, types, sort_mode)
                except Exception as exc:
                    failed += 1
                    failures.append({
                        "line": lineno,
                        "kind": "query",
                        "sql": sql,
                        "expected": sq_flat,
                        "got": f"FORMAT_ERROR: {exc}",
                    })
                    continue
                if eng_flat == sq_flat:
                    passed += 1
                else:
                    failed += 1
                    failures.append({
                        "line": lineno,
                        "kind": "query",
                        "sql": sql,
                        "expected": sq_flat,
                        "got": eng_flat,
                    })
    finally:
        client.close()
        sq_conn.close()

    elapsed_ms = (time.monotonic() - t0) * 1000.0
    summary = {
        "suite": suite_path,
        "cl": cl,
        "total": passed + failed,
        "passed": passed,
        "failed": failed,
        "elapsed_ms": round(elapsed_ms, 2),
        "failures": failures[:20],
    }
    if json_out:
        with open(json_out, "w", encoding="utf-8") as f:
            json.dump(summary, f, indent=2)
    print(f"SLT {os.path.basename(suite_path)} ({cl}): {passed}/{passed + failed} passed, {failed} failed ({elapsed_ms:.1f} ms)")
    for fail in failures[:10]:
        print(f"  FAIL line {fail['line']} ({fail['kind']}): {fail['sql']}")
        print(f"    expected: {fail['expected']}")
        print(f"    got:      {fail['got']}")
    assert failed == 0, f"{failed} sqllogictest failure(s)"
    return summary


def main():
    ap = argparse.ArgumentParser()
    ap.add_argument("--suite", required=True)
    ap.add_argument("--cl", default="arterial", choices=("arterial", "sbcl"))
    ap.add_argument("--repo", default=".")
    ap.add_argument("--db", default=":memory:")
    ap.add_argument("--json-out", default=None)
    args = ap.parse_args()
    run_suite(args.suite, args.cl, args.repo, args.db, args.json_out)


if __name__ == "__main__":
    main()
