#!/usr/bin/env python3
"""Wave 33 (S133): Zero-column SELECT end-to-end engine & pgwire support.

Verifies that:
- %exec-select-fast / exec-statement handle zero-column SELECT/SETOP/WITH
  results cleanly (columns=NIL, rows=(NIL ...), command-p=NIL, tag="SELECT N").
- pg-emit-result, pg-result-tag-for, pg-handle-describe ('P'), and
  pg-handle-execute emit exact PostgreSQL wire frames:
    RowDescription(0) [tag 'T', len=2, payload=0x0000]
    DataRow(0) * N    [tag 'D', len=2, payload=0x0000]
    CommandComplete   ["SELECT N"]
  matching live PostgreSQL 17.12 frame-for-frame.
- Non-query DDL/DML command results (command-p=T, columns=NIL) keep their exact
  tags (CREATE TABLE, BEGIN, COMMIT, OK) with no RowDescription/DataRow frames.
- SQLite dialect parity is preserved (no RowDescription(0) emitted when
  *sql-dialect* is :sqlite).
"""
from __future__ import annotations

import os
import pathlib
import shutil
import struct
import subprocess
import tempfile
import unittest

from tests.pg_oracle import (
    PG_DEFAULT_DB,
    PG_DEFAULT_HOST,
    PG_DEFAULT_USER,
    PgWireClient,
    _pick_free_port,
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


def _eval_lisp(body: str) -> str:
    env = os.environ.copy()
    env.pop("ASQL_MODE", None)
    loader = str(REPO_ROOT / "load.lisp")
    script = f'(load "{loader}")\n{body}\n'
    base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
    if not os.path.isdir(base_tmp):
        base_tmp = tempfile.gettempdir()
    fd, path = tempfile.mkstemp(prefix="asql_w33_s133_", suffix=".lisp", dir=base_tmp)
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


def _parse_frames(hex_str: str) -> list[tuple]:
    raw = bytes.fromhex(hex_str.strip())
    pos = 0
    frames: list[tuple] = []
    while pos < len(raw):
        tag = chr(raw[pos])
        flen = struct.unpack(">I", raw[pos + 1 : pos + 5])[0]
        payload = raw[pos + 5 : pos + 1 + flen]
        pos += 1 + flen
        if tag in ("T", "D"):
            field_count = struct.unpack(">H", payload[:2])[0]
            frames.append((tag, field_count, len(payload)))
        elif tag == "C":
            frames.append((tag, payload.rstrip(b"\x00").decode("utf-8")))
        elif tag == "n":
            frames.append((tag,))
        else:
            frames.append((tag, payload.hex()))
    return frames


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


def _probe_arterial_frames() -> dict[str, list[tuple]]:
    body = r"""
(defun hex-bytes (buf n)
  (with-output-to-string (s)
    (dotimes (i n)
      (format s "~2,'0X" (aref buf i)))))

(defun capture-emit (dialect res)
  (let ((asql.util::*sql-dialect* dialect)
        (sess (asql.pgwire::%make-pg-session
               :outbuf (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
               :outtotal 0)))
    (asql.pgwire::pg-emit-result sess res)
    (hex-bytes (asql.pgwire::pg-session-outbuf sess)
               (asql.pgwire::pg-session-outtotal sess))))

(defun capture-extended (res &optional describe-portal-p)
  (let* ((asql.util::*sql-dialect* :postgres)
         (stmt (asql.pgwire::make-pg-stmt :sql "SELECT FROM (VALUES (1), (2)) v"))
         (portal (asql.pgwire::make-pg-portal :stmt stmt :result res :executed-p t))
         (sess (asql.pgwire::%make-pg-session
                :portals (make-hash-table :test 'equal)
                :outbuf (make-array 4096 :element-type '(unsigned-byte 8) :initial-element 0)
                :outtotal 0)))
    (setf (gethash "" (asql.pgwire::pg-session-portals sess)) portal)
    (when describe-portal-p
      ;; Describe portal ('P' = 80, name = "")
      (asql.pgwire::pg-handle-describe sess (make-array 2 :element-type '(unsigned-byte 8)
                                                        :initial-contents '(80 0))))
    ;; Execute portal (name = "", max_rows = 0)
    (asql.pgwire::pg-handle-execute sess (make-array 5 :element-type '(unsigned-byte 8)
                                                     :initial-contents '(0 0 0 0 0)))
    (hex-bytes (asql.pgwire::pg-session-outbuf sess)
               (asql.pgwire::pg-session-outtotal sess))))

(let ((asql.util::*sql-dialect* :postgres)
      (db (asql.exec:open-db ":memory:")))
  (let* ((s1 (asql.sql::make-stmt-select :columns nil :from nil))
         (r1 (asql.exec::exec-statement db s1 nil))
         (v (asql.sql::make-stmt-values
             :rows (list (list (asql.sql::make-lit-expr :value 1))
                         (list (asql.sql::make-lit-expr :value 2)))))
         (s2 (asql.sql::make-stmt-select :columns nil
                                         :from (asql.sql::make-subquery-ref :query v :alias "v")))
         (r2 (asql.exec::exec-statement db s2 nil))
         (s3 (asql.sql::make-stmt-select :columns nil :from nil
                                         :where (asql.sql::make-lit-expr :value nil)))
         (r3 (asql.exec::exec-statement db s3 nil))
         (s4 (asql.sql::make-stmt-setop :op :union
                                        :left (asql.sql::make-stmt-select :columns nil :from nil)
                                        :right (asql.sql::make-stmt-select :columns nil :from nil)))
         (r4 (asql.exec::exec-statement db s4 nil))
         (r-ddl (asql.exec::make-exec-result :command-p t :tag "CREATE TABLE"))
         (r-beg (asql.exec::make-exec-result :command-p t :tag "BEGIN"))
         (r-com (asql.exec::make-exec-result :command-p t :tag "COMMIT"))
         (r-ok  (asql.exec::make-exec-result :command-p t :tag nil))
         (r-notag (asql.exec::make-exec-result :columns nil :rows (list nil nil)
                                               :command-p nil :tag nil)))
    (format t "~%FRAME:select=~A~%" (capture-emit :postgres r1))
    (format t "FRAME:values2=~A~%" (capture-emit :postgres r2))
    (format t "FRAME:where_false=~A~%" (capture-emit :postgres r3))
    (format t "FRAME:union=~A~%" (capture-emit :postgres r4))
    (format t "FRAME:ddl=~A~%" (capture-emit :postgres r-ddl))
    (format t "FRAME:begin=~A~%" (capture-emit :postgres r-beg))
    (format t "FRAME:commit=~A~%" (capture-emit :postgres r-com))
    (format t "FRAME:ok=~A~%" (capture-emit :postgres r-ok))
    (format t "FRAME:notag=~A~%" (capture-emit :postgres r-notag))
    (format t "FRAME:sqlite=~A~%" (capture-emit :sqlite r2))
    (format t "FRAME:sqlite_notag=~A~%" (capture-emit :sqlite r-notag))
    (format t "FRAME:ext_values2=~A~%" (capture-extended r2 t))
    (format t "FRAME:ext_values2_nodesc=~A~%" (capture-extended r2 nil))))
"""
    out = _eval_lisp(body)
    results: dict[str, list[tuple]] = {}
    for line in out.splitlines():
        if line.startswith("FRAME:"):
            k, v = line[len("FRAME:") :].split("=", 1)
            results[k] = _parse_frames(v)
    return results


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN)),
    "arterial binary unavailable",
)
class TestPgW33S133ZeroCol(unittest.TestCase):
    art_frames: dict[str, list[tuple]] = {}

    @classmethod
    def setUpClass(cls) -> None:
        cls.art_frames = _probe_arterial_frames()

    def test_zero_col_select_wire_frames(self) -> None:
        self.assertEqual(
            self.art_frames["select"],
            [("T", 0, 2), ("D", 0, 2), ("C", "SELECT 1")],
        )
        self.assertEqual(
            self.art_frames["values2"],
            [("T", 0, 2), ("D", 0, 2), ("D", 0, 2), ("C", "SELECT 2")],
        )
        self.assertEqual(
            self.art_frames["where_false"],
            [("T", 0, 2), ("C", "SELECT 0")],
        )
        self.assertEqual(
            self.art_frames["union"],
            [("T", 0, 2), ("D", 0, 2), ("C", "SELECT 1")],
        )
        self.assertEqual(
            self.art_frames["notag"],
            [("T", 0, 2), ("D", 0, 2), ("D", 0, 2), ("C", "SELECT 2")],
        )

    def test_non_query_command_tags_unchanged(self) -> None:
        self.assertEqual(self.art_frames["ddl"], [("C", "CREATE TABLE")])
        self.assertEqual(self.art_frames["begin"], [("C", "BEGIN")])
        self.assertEqual(self.art_frames["commit"], [("C", "COMMIT")])
        self.assertEqual(self.art_frames["ok"], [("C", "OK")])

    def test_sqlite_dialect_unchanged(self) -> None:
        self.assertEqual(self.art_frames["sqlite"], [("C", "SELECT 2")])
        self.assertEqual(self.art_frames["sqlite_notag"], [("C", "OK")])

    def test_extended_protocol_describe_and_execute(self) -> None:
        self.assertEqual(
            self.art_frames["ext_values2"],
            [("T", 0, 2), ("D", 0, 2), ("D", 0, 2), ("C", "SELECT 2")],
        )
        # Execute without Describe 'P' must NOT emit an unsolicited RowDescription(0).
        self.assertEqual(
            self.art_frames["ext_values2_nodesc"],
            [("D", 0, 2), ("D", 0, 2), ("C", "SELECT 2")],
        )

    @unittest.skipUnless(
        os.path.isfile(os.path.join(PG_BIN, "initdb")),
        "PostgreSQL 17.12 unavailable",
    )
    def test_matches_live_pg17_wire_frames(self) -> None:
        base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
        if not os.path.isdir(base_tmp):
            base_tmp = tempfile.gettempdir()
        workdir = tempfile.mkdtemp(prefix="asql_w33_s133_pg_", dir=base_tmp)
        try:
            port, _env = _start_pg_server(workdir)
            try:
                client = PgWireClient(
                    PG_DEFAULT_HOST, port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
                )
                try:
                    for key, sql in (
                        ("select", "SELECT"),
                        ("values2", "SELECT FROM (VALUES (1), (2)) v"),
                        ("where_false", "SELECT WHERE false"),
                        ("union", "SELECT UNION SELECT"),
                        ("ddl", "CREATE TEMP TABLE zt (a int)"),
                        ("begin", "BEGIN"),
                        ("commit", "COMMIT"),
                    ):
                        client._send_msg(b"Q", sql.encode("utf-8") + b"\x00")
                        pg_frames: list[tuple] = []
                        while True:
                            tag, payload = client._recv_msg()
                            if tag in (b"T", b"D"):
                                fc = struct.unpack(">H", payload[:2])[0]
                                pg_frames.append((tag.decode("ascii"), fc, len(payload)))
                            elif tag == b"C":
                                pg_frames.append(
                                    ("C", payload.rstrip(b"\x00").decode("utf-8"))
                                )
                            elif tag == b"Z":
                                break
                        self.assertEqual(
                            self.art_frames[key],
                            pg_frames,
                            f"wire frame mismatch vs PG 17.12 for {sql!r}",
                        )
                    # Verify extended-protocol Execute without Describe 'P' vs live PG 17.12
                    sql_ext = "SELECT FROM (VALUES (1), (2)) v"
                    client._send_msg(b"P", b"\x00" + sql_ext.encode("utf-8") + b"\x00" + struct.pack(">H", 0))
                    client._send_msg(b"B", b"\x00\x00" + struct.pack(">HH", 0, 0) + struct.pack(">H", 0))
                    client._send_msg(b"E", b"\x00" + struct.pack(">I", 0))
                    client._send_msg(b"S", b"")
                    ext_pg_frames: list[tuple] = []
                    while True:
                        tag, payload = client._recv_msg()
                        if tag in (b"T", b"D"):
                            fc = struct.unpack(">H", payload[:2])[0]
                            ext_pg_frames.append((tag.decode("ascii"), fc, len(payload)))
                        elif tag == b"C":
                            ext_pg_frames.append(("C", payload.rstrip(b"\x00").decode("utf-8")))
                        elif tag == b"Z":
                            break
                    self.assertEqual(
                        self.art_frames["ext_values2_nodesc"],
                        ext_pg_frames,
                        "extended Execute without Describe 'P' mismatch vs PG 17.12",
                    )
                finally:
                    client.close()
            finally:
                subprocess.run(
                    [os.path.join(PG_BIN, "pg_ctl"), "-D", workdir, "-m", "immediate", "stop"],
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                )
        finally:
            shutil.rmtree(workdir, ignore_errors=True)


if __name__ == "__main__":
    unittest.main()
