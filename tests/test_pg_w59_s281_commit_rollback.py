#!/usr/bin/env python3
"""Wave 59 S281 tests: PostgreSQL 17.12 failed-COMMIT auto-rollback on class-23 errors.

Covers:
1. Over pgwire TCP (simple query):
   - BEGIN; SET LOCAL TimeZone = 'Asia/Tokyo'; SET CONSTRAINTS ALL DEFERRED;
     INSERT valid parent row + orphan child row; COMMIT -> SQLSTATE 23503,
     tx_status == 'I' (NOT 'E'), TimeZone reverted to UTC, uncommitted writes
     (both parent and child) rolled back, next statement executes normally
     (NOT 25P02), and SET CONSTRAINTS deferred state is cleared.
   - BEGIN; SET TimeZone = 'Asia/Tokyo'; SET LOCAL standard_conforming_strings = off;
     INSERT orphan; COMMIT -> SQLSTATE 23503, tx_status == 'I', both TimeZone
     and standard_conforming_strings reverted.
   - COMMIT AND CHAIN with deferred FK violation -> SQLSTATE 23503, tx_status == 'I'
     (does NOT open a chained transaction), TimeZone reverted, next statement runs.
   - Concurrent parent DELETE on session 2 before session 1 COMMIT -> session 1
     gets 23503, tx_status == 'I', no orphan row on either session, next statement runs.
   - Extended query protocol (Parse/Bind/Execute/Sync) failed COMMIT -> 23503,
     tx_status == 'I', next statement runs.
2. Direct Lisp unit tests:
   - PG class-23 failed COMMIT clears tx-active, savepoints, deferred-fk-pending,
     defer-fk-all, tx-isolation, transaction_* GUCs (including transaction_deferrable),
     and *db-deferred-constraints*.
   - SQLite dialect failed COMMIT keeps tx-active=T and deferred-fk-pending=T.
"""

from __future__ import annotations

import os
import pathlib
import shutil
import struct
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402
import pg_regress_diff  # noqa: E402

ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = str(REPO_ROOT / "load.lisp")
TMP_BASE = "/fast/tmp" if os.path.isdir("/fast/tmp") else None


def _close_proc(proc: subprocess.Popen[bytes] | None) -> None:
    if proc is None:
        return
    try:
        proc.terminate()
        proc.wait(timeout=5)
    except Exception:
        try:
            proc.kill()
            proc.wait(timeout=3)
        except Exception:
            pass
    for stream in (proc.stdin, proc.stdout, proc.stderr):
        if stream is not None:
            try:
                stream.close()
            except Exception:
                pass


def _run_lisp(body: str, dialect: str = "pg") -> dict[str, str]:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    script = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f"(in-package #:asql.exec)\n"
        f"(let ((asql.util:*sql-dialect* {dialect_sym}))\n"
        f"{body}\n"
        f")\n"
    )
    with tempfile.NamedTemporaryFile(
        "w", suffix=".lisp", delete=False, dir=TMP_BASE
    ) as tf:
        tf.write(script)
        tf_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
            )
        kv: dict[str, str] = {}
        for line in proc.stdout.splitlines():
            if line.startswith("KV:"):
                _, k, v = line.split(":", 2)
                kv[k] = v
        return kv
    finally:
        try:
            os.unlink(tf_path)
        except OSError:
            pass


class TestPgFailedCommitAutoRollbackPgwire(unittest.TestCase):
    def setUp(self) -> None:
        self._tmp = tempfile.mkdtemp(prefix="asql_s281_", dir=TMP_BASE)
        self._db_path = os.path.join(self._tmp, "s281.db")
        self._proc, self._port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), ARTERIAL_BIN, self._db_path
        )

    def tearDown(self) -> None:
        _close_proc(self._proc)
        self._proc = None
        shutil.rmtree(self._tmp, ignore_errors=True)

    def _connect(self) -> pg_oracle.PgWireClient:
        return pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self._port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=10.0,
        )

    def _q(self, conn: pg_oracle.PgWireClient, sql: str) -> dict:
        return pg_regress_diff.run_query_safe(conn, sql, timeout_s=5.0)

    def _simple_query_frames(self, conn: pg_oracle.PgWireClient, sql: str) -> list[tuple[bytes, bytes]]:
        conn._send_msg(b"Q", sql.encode("utf-8") + b"\x00")
        frames: list[tuple[bytes, bytes]] = []
        while True:
            tag, payload = conn._recv_msg()
            frames.append((tag, payload))
            if tag == b"Z":
                break
        return frames

    @staticmethod
    def _parse_param_status(payload: bytes) -> tuple[str, str]:
        i = payload.index(0)
        j = payload.index(0, i + 1)
        return payload[:i].decode("utf-8"), payload[i + 1 : j].decode("utf-8")

    @staticmethod
    def _parse_error_sqlstate(payload: bytes) -> str | None:
        i = 0
        while i < len(payload) and payload[i] != 0:
            ftype = payload[i : i + 1]
            j = payload.index(0, i + 1)
            if ftype == b"C":
                return payload[i + 1 : j].decode("utf-8", "replace")
            i = j + 1
        return None

    def test_failed_commit_returns_idle_reverts_gucs_and_rolls_back_writes(self) -> None:
        c = self._connect()
        try:
            for sql in (
                "CREATE TABLE p (id INT4 PRIMARY KEY)",
                "CREATE TABLE c (id INT4 PRIMARY KEY, a INT4 REFERENCES p DEFERRABLE INITIALLY DEFERRED)",
                "CREATE TABLE c_imm (id INT4 PRIMARY KEY, a INT4 REFERENCES p DEFERRABLE INITIALLY IMMEDIATE)",
            ):
                res = self._q(c, sql)
                self.assertIsNone(res["sqlstate"], f"{sql}: {res}")

            base_tz = self._q(c, "SHOW TimeZone")
            self.assertIsNone(base_tz["sqlstate"], base_tz)
            orig_tz = base_tz["rows"][0][0]

            for sql in (
                "BEGIN",
                "SET LOCAL TimeZone = 'Asia/Tokyo'",
                "SET CONSTRAINTS ALL DEFERRED",
                "INSERT INTO p VALUES (100)",
                "INSERT INTO c VALUES (1, 999)",
            ):
                res = self._q(c, sql)
                self.assertIsNone(res["sqlstate"], f"{sql}: {res}")
            self.assertEqual(self._q(c, "SHOW TimeZone")["rows"], [["Asia/Tokyo"]])

            commit_res = self._q(c, "COMMIT")
            self.assertEqual(commit_res["sqlstate"], "23503", commit_res)
            self.assertEqual(commit_res["tx_status"], "I", commit_res)

            # Next statement executes normally (NOT 25P02), GUCs reverted, writes undone
            after_tz = self._q(c, "SHOW TimeZone")
            self.assertIsNone(after_tz["sqlstate"], after_tz)
            self.assertEqual(after_tz["tx_status"], "I", after_tz)
            self.assertEqual(after_tz["rows"], [[orig_tz]])

            self.assertEqual(self._q(c, "SELECT id FROM p")["rows"], [])
            self.assertEqual(self._q(c, "SELECT id FROM c")["rows"], [])

            # SET CONSTRAINTS ALL DEFERRED was cleared by failed COMMIT:
            # INITIALLY IMMEDIATE FK must fail immediately inside next tx.
            self.assertIsNone(self._q(c, "BEGIN")["sqlstate"])
            imm_res = self._q(c, "INSERT INTO c_imm VALUES (1, 999)")
            self.assertEqual(imm_res["sqlstate"], "23503", imm_res)
            self.assertEqual(imm_res["tx_status"], "E", imm_res)
            rb = self._q(c, "ROLLBACK")
            self.assertIsNone(rb["sqlstate"], rb)
            self.assertEqual(rb["tx_status"], "I", rb)
        finally:
            c.close()

    def test_failed_commit_reverts_non_local_set_and_scs(self) -> None:
        c = self._connect()
        try:
            self.assertIsNone(self._q(c, "CREATE TABLE p2 (id INT4 PRIMARY KEY)")["sqlstate"])
            self.assertIsNone(
                self._q(
                    c,
                    "CREATE TABLE c2 (id INT4 PRIMARY KEY, a INT4 REFERENCES p2 DEFERRABLE INITIALLY DEFERRED)",
                )["sqlstate"]
            )
            orig_tz = self._q(c, "SHOW TimeZone")["rows"][0][0]
            orig_scs = self._q(c, "SHOW standard_conforming_strings")["rows"][0][0]

            for sql in (
                "BEGIN",
                "SET TimeZone = 'Asia/Tokyo'",
                "SET LOCAL standard_conforming_strings = off",
                "INSERT INTO c2 VALUES (1, 42)",
            ):
                res = self._q(c, sql)
                self.assertIsNone(res["sqlstate"], f"{sql}: {res}")

            self.assertEqual(self._q(c, "SHOW TimeZone")["rows"], [["Asia/Tokyo"]])
            self.assertEqual(self._q(c, "SHOW standard_conforming_strings")["rows"], [["off"]])

            frames = self._simple_query_frames(c, "COMMIT")
            tags = [t for t, _ in frames]
            self.assertIn(b"E", tags, frames)
            self.assertEqual(tags[-1], b"Z", frames)
            err_idx = tags.index(b"E")
            self.assertEqual(self._parse_error_sqlstate(frames[err_idx][1]), "23503")
            self.assertEqual(frames[-1][1].decode("ascii"), "I")

            # No TimeZone / standard_conforming_strings ParameterStatus frames before ErrorResponse
            ps_before_err = [
                self._parse_param_status(p)
                for t, p in frames[:err_idx]
                if t == b"S"
            ]
            ps_names_before_err = {k for k, _ in ps_before_err}
            self.assertNotIn("TimeZone", ps_names_before_err, frames)
            self.assertNotIn(
                "standard_conforming_strings", ps_names_before_err, frames
            )

            # ParameterStatus updates must arrive AFTER ErrorResponse and BEFORE ReadyForQuery (exactly once each)
            ps_after_err = [
                self._parse_param_status(p)
                for t, p in frames[err_idx + 1 : -1]
                if t == b"S"
            ]
            self.assertEqual(
                [p for p in ps_after_err if p[0] == "TimeZone"],
                [("TimeZone", orig_tz)],
                frames,
            )
            self.assertEqual(
                [p for p in ps_after_err if p[0] == "standard_conforming_strings"],
                [("standard_conforming_strings", orig_scs)],
                frames,
            )
            self.assertEqual(self._q(c, "SHOW TimeZone")["rows"], [[orig_tz]])
            self.assertEqual(self._q(c, "SHOW standard_conforming_strings")["rows"], [[orig_scs]])
        finally:
            c.close()

    def test_failed_commit_and_chain_returns_idle(self) -> None:
        c = self._connect()
        try:
            self.assertIsNone(self._q(c, "CREATE TABLE p3 (id INT4 PRIMARY KEY)")["sqlstate"])
            self.assertIsNone(
                self._q(
                    c,
                    "CREATE TABLE c3 (id INT4 PRIMARY KEY, a INT4 REFERENCES p3 DEFERRABLE INITIALLY DEFERRED)",
                )["sqlstate"]
            )
            orig_tz = self._q(c, "SHOW TimeZone")["rows"][0][0]
            # Successful COMMIT AND CHAIN keeps the session in a new transaction ('T')
            self.assertIsNone(self._q(c, "BEGIN")["sqlstate"])
            self.assertIsNone(self._q(c, "INSERT INTO p3 VALUES (10)")["sqlstate"])
            ok_chain = self._q(c, "COMMIT AND CHAIN")
            self.assertIsNone(ok_chain["sqlstate"], ok_chain)
            self.assertEqual(ok_chain["tx_status"], "T", ok_chain)
            self.assertIsNone(self._q(c, "COMMIT")["sqlstate"])
            self.assertEqual(self._q(c, "SELECT id FROM p3")["rows"], [["10"]])

            # Failed COMMIT AND CHAIN auto-rolls back to idle ('I')
            for sql in (
                "BEGIN",
                "SET LOCAL TimeZone = 'Asia/Tokyo'",
                "INSERT INTO c3 VALUES (1, 88)",
            ):
                self.assertIsNone(self._q(c, sql)["sqlstate"], sql)

            res = self._q(c, "COMMIT AND CHAIN")
            self.assertEqual(res["sqlstate"], "23503", res)
            self.assertEqual(res["tx_status"], "I", res)

            tz = self._q(c, "SHOW TimeZone")
            self.assertIsNone(tz["sqlstate"], tz)
            self.assertEqual(tz["tx_status"], "I", tz)
            self.assertEqual(tz["rows"], [[orig_tz]])
            self.assertEqual(self._q(c, "SELECT id FROM c3")["rows"], [])
        finally:
            c.close()

    def test_concurrent_parent_delete_failed_commit_returns_idle(self) -> None:
        c1 = self._connect()
        c2 = self._connect()
        try:
            for sql in (
                "CREATE TABLE p4 (id INT4 PRIMARY KEY)",
                "CREATE TABLE c4 (id INT4 PRIMARY KEY, a INT4 REFERENCES p4 DEFERRABLE)",
                "INSERT INTO p4 VALUES (15)",
            ):
                self.assertIsNone(self._q(c1, sql)["sqlstate"], sql)

            for sql in (
                "BEGIN",
                "SET LOCAL TimeZone = 'Asia/Tokyo'",
                "SET CONSTRAINTS ALL DEFERRED",
                "INSERT INTO c4 VALUES (30, 15)",
            ):
                self.assertIsNone(self._q(c1, sql)["sqlstate"], sql)

            del_res = self._q(c2, "DELETE FROM p4 WHERE id = 15")
            self.assertIsNone(del_res["sqlstate"], del_res)

            commit_res = self._q(c1, "COMMIT")
            self.assertEqual(commit_res["sqlstate"], "23503", commit_res)
            self.assertEqual(commit_res["tx_status"], "I", commit_res)

            sel = self._q(c1, "SELECT id FROM c4")
            self.assertIsNone(sel["sqlstate"], sel)
            self.assertEqual(sel["tx_status"], "I", sel)
            self.assertEqual(sel["rows"], [])
            self.assertEqual(self._q(c2, "SELECT id FROM c4")["rows"], [])
        finally:
            c1.close()
            c2.close()

    def _extended_exec(self, conn: pg_oracle.PgWireClient, sql: str) -> dict:
        # Parse (empty stmt name, sql, 0 param oids)
        conn._send_msg(b"P", b"\x00" + sql.encode("utf-8") + b"\x00\x00\x00")
        # Bind (empty portal, empty stmt, 0 fmt, 0 params, 0 res fmts)
        conn._send_msg(b"B", b"\x00\x00\x00\x00\x00\x00\x00\x00")
        # Execute (empty portal, max_rows=0)
        conn._send_msg(b"E", b"\x00" + struct.pack("!i", 0))
        # Sync
        conn._send_msg(b"S", b"")
        sqlstate = None
        tx_status = None
        while True:
            tag, payload = conn._recv_msg()
            if tag == b"E":
                i = 0
                while i < len(payload) and payload[i] != 0:
                    ftype = payload[i : i + 1]
                    j = payload.index(0, i + 1)
                    if ftype == b"C":
                        sqlstate = payload[i + 1 : j].decode("utf-8", "replace")
                    i = j + 1
            elif tag == b"Z":
                tx_status = payload.decode("ascii")
                break
        return {"sqlstate": sqlstate, "tx_status": tx_status}

    def test_begin_and_start_transaction_deferrable(self) -> None:
        c = self._connect()
        try:
            self.assertEqual(self._q(c, "SHOW transaction_deferrable")["rows"], [["off"]])
            for begin_sql in (
                "BEGIN DEFERRABLE",
                "START TRANSACTION DEFERRABLE",
            ):
                res = self._q(c, begin_sql)
                self.assertIsNone(res["sqlstate"], f"{begin_sql}: {res}")
                self.assertEqual(res["tx_status"], "T", begin_sql)
                self.assertEqual(
                    self._q(c, "SHOW transaction_deferrable")["rows"],
                    [["on"]],
                    begin_sql,
                )
                end_res = self._q(c, "COMMIT")
                self.assertIsNone(end_res["sqlstate"], end_res)
                self.assertEqual(
                    self._q(c, "SHOW transaction_deferrable")["rows"],
                    [["off"]],
                    begin_sql,
                )
            res = self._q(c, "BEGIN NOT DEFERRABLE")
            self.assertIsNone(res["sqlstate"], res)
            self.assertEqual(self._q(c, "SHOW transaction_deferrable")["rows"], [["off"]])
            self.assertIsNone(self._q(c, "ROLLBACK")["sqlstate"])
        finally:
            c.close()

    def test_extended_query_failed_commit_returns_idle(self) -> None:
        c = self._connect()
        try:
            self.assertIsNone(self._q(c, "CREATE TABLE p5 (id INT4 PRIMARY KEY)")["sqlstate"])
            self.assertIsNone(
                self._q(
                    c,
                    "CREATE TABLE c5 (id INT4 PRIMARY KEY, a INT4 REFERENCES p5 DEFERRABLE INITIALLY DEFERRED)",
                )["sqlstate"]
            )
            self.assertIsNone(self._q(c, "BEGIN")["sqlstate"])
            self.assertIsNone(self._q(c, "INSERT INTO c5 VALUES (1, 777)")["sqlstate"])

            ext = self._extended_exec(c, "COMMIT")
            self.assertEqual(ext["sqlstate"], "23503", ext)
            self.assertEqual(ext["tx_status"], "I", ext)

            sel = self._q(c, "SELECT 1")
            self.assertIsNone(sel["sqlstate"], sel)
            self.assertEqual(sel["tx_status"], "I", sel)
            self.assertEqual(sel["rows"], [["1"]])
        finally:
            c.close()

    def test_failed_commit_40001_returns_idle_and_rolls_back(self) -> None:
        c1 = self._connect()
        c2 = self._connect()
        try:
            for sql in (
                "CREATE TABLE doctors (id INT4 PRIMARY KEY, on_call INT4)",
                "INSERT INTO doctors VALUES (1, 1)",
                "INSERT INTO doctors VALUES (2, 1)",
            ):
                self.assertIsNone(self._q(c1, sql)["sqlstate"], sql)

            orig_tz = self._q(c2, "SHOW TimeZone")["rows"][0][0]
            alt_tz = "Pacific/Auckland" if orig_tz == "Asia/Tokyo" else "Asia/Tokyo"
            self.assertNotEqual(orig_tz, alt_tz)
            self.assertIsNone(self._q(c1, "BEGIN ISOLATION LEVEL SERIALIZABLE")["sqlstate"])
            self.assertIsNone(self._q(c2, "BEGIN ISOLATION LEVEL SERIALIZABLE")["sqlstate"])
            self.assertIsNone(self._q(c2, f"SET LOCAL TimeZone = '{alt_tz}'")["sqlstate"])

            # Classic write skew: both see 2 on call and each flips a different doctor off call.
            self.assertEqual(
                self._q(c1, "SELECT count(*) FROM doctors WHERE on_call = 1")["rows"], [["2"]]
            )
            self.assertEqual(
                self._q(c2, "SELECT count(*) FROM doctors WHERE on_call = 1")["rows"], [["2"]]
            )
            self.assertIsNone(self._q(c1, "UPDATE doctors SET on_call = 0 WHERE id = 1")["sqlstate"])
            self.assertIsNone(self._q(c2, "UPDATE doctors SET on_call = 0 WHERE id = 2")["sqlstate"])
            self.assertIsNone(self._q(c1, "COMMIT")["sqlstate"])

            frames = self._simple_query_frames(c2, "COMMIT")
            tags = [t for t, _ in frames]
            self.assertIn(b"E", tags, frames)
            self.assertEqual(tags[-1], b"Z", frames)
            err_idx = tags.index(b"E")
            self.assertEqual(self._parse_error_sqlstate(frames[err_idx][1]), "40001")
            self.assertEqual(frames[-1][1].decode("ascii"), "I")
            ps_before_err = [
                self._parse_param_status(p) for t, p in frames[:err_idx] if t == b"S"
            ]
            self.assertEqual(
                [p for p in ps_before_err if p[0] == "TimeZone"], [], frames
            )
            ps_after_err = [
                self._parse_param_status(p)
                for t, p in frames[err_idx + 1 : -1]
                if t == b"S"
            ]
            self.assertEqual(
                [p for p in ps_after_err if p[0] == "TimeZone"],
                [("TimeZone", orig_tz)],
                frames,
            )

            # Next statement runs normally (NOT 25P02); both sessions see (1,0) and (2,1).
            tz = self._q(c2, "SHOW TimeZone")
            self.assertIsNone(tz["sqlstate"], tz)
            self.assertEqual(tz["tx_status"], "I", tz)
            self.assertEqual(tz["rows"], [[orig_tz]])
            self.assertEqual(
                self._q(c1, "SELECT id, on_call FROM doctors ORDER BY id")["rows"],
                [["1", "0"], ["2", "1"]],
            )
            self.assertEqual(
                self._q(c2, "SELECT id, on_call FROM doctors ORDER BY id")["rows"],
                [["1", "0"], ["2", "1"]],
            )
        finally:
            c1.close()
            c2.close()


class TestFailedCommitDialectContractUnit(unittest.TestCase):
    def test_pg_failed_commit_resets_tx_state_and_gucs(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  (execute-sql db "CREATE TABLE p (id INT4 PRIMARY KEY)" nil)
  (execute-sql db "CREATE TABLE c (id INT4 PRIMARY KEY, pid INT4 REFERENCES p DEFERRABLE INITIALLY DEFERRED)" nil)
  (execute-sql db "BEGIN" nil)
  (execute-sql db "SET TRANSACTION ISOLATION LEVEL SERIALIZABLE, READ WRITE, DEFERRABLE" nil)
  (execute-sql db "SET CONSTRAINTS ALL DEFERRED" nil)
  (execute-sql db "SAVEPOINT sp1" nil)
  (execute-sql db "INSERT INTO c VALUES (1, 999)" nil)
  (let ((got-err nil))
    (handler-case (execute-sql db "COMMIT" nil)
      (sql-runtime-error (e) (setq got-err (asql-error-code e))))
    (format t "KV:err:~A~%" got-err)
    (format t "KV:tx_active:~A~%" (asql-db-tx-active db))
    (format t "KV:pend:~A~%" (asql-db-deferred-fk-pending db))
    (format t "KV:defer_all:~A~%" (asql-db-defer-fk-all db))
    (format t "KV:savepoints:~A~%" (asql-db-savepoints db))
    (format t "KV:tx_iso:~A~%" (asql-db-tx-isolation db))
    (format t "KV:guc_iso:~A~%" (setting-get db "transaction_isolation"))
    (format t "KV:guc_ro:~A~%" (setting-get db "transaction_read_only"))
    (format t "KV:guc_def:~A~%" (setting-get db "transaction_deferrable"))
    (format t "KV:sc_present:~A~%" (nth-value 1 (gethash db *db-deferred-constraints*)))
    (format t "KV:rows:~A~%" (length (exec-result-rows (execute-sql db "SELECT id FROM c" nil))))))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["err"], "23503")
        self.assertEqual(kv["tx_active"], "NIL")
        self.assertEqual(kv["pend"], "NIL")
        self.assertEqual(kv["defer_all"], "NIL")
        self.assertEqual(kv["savepoints"], "NIL")
        self.assertEqual(kv["tx_iso"], "NIL")
        self.assertEqual(kv["guc_iso"], "read committed")
        self.assertEqual(kv["guc_ro"], "off")
        self.assertEqual(kv["guc_def"], "off")
        self.assertEqual(kv["sc_present"], "NIL")
        self.assertEqual(kv["rows"], "0")

    def test_pg_failed_commit_40001_resets_tx_state(self) -> None:
        body = r"""
(labels ((make-sess (shared)
           (let ((s (%make-asql-db
                     :tables (asql-db-tables shared)
                     :indexes (asql-db-indexes shared)
                     :dirty-tables (make-hash-table :test 'equal)
                     :dirty-indexes (make-hash-table :test 'equal)
                     :layout (make-hash-table :test 'equal)
                     :btree-roots (make-hash-table :test 'equal)
                     :path (asql-db-path shared))))
             (setf (asql-db-shared s) shared
                   (asql-db-txm s) (asql.wal::make-tx-manager))
             s)))
  (let ((shared (open-db ":memory:")))
    (execute-sql shared "CREATE TABLE doctors (id INT4 PRIMARY KEY, on_call INT4)" nil)
    (execute-sql shared "INSERT INTO doctors VALUES (1, 1)" nil)
    (execute-sql shared "INSERT INTO doctors VALUES (2, 1)" nil)
    (let ((s1 (make-sess shared))
          (s2 (make-sess shared)))
      (execute-sql s1 "BEGIN ISOLATION LEVEL SERIALIZABLE" nil)
      (execute-sql s2 "BEGIN ISOLATION LEVEL SERIALIZABLE" nil)
      (execute-sql s1 "SELECT count(*) FROM doctors WHERE on_call = 1" nil)
      (execute-sql s2 "SELECT count(*) FROM doctors WHERE on_call = 1" nil)
      (execute-sql s1 "UPDATE doctors SET on_call = 0 WHERE id = 1" nil)
      (execute-sql s2 "UPDATE doctors SET on_call = 0 WHERE id = 2" nil)
      (execute-sql s1 "COMMIT" nil)
      (let ((got-err nil))
        (handler-case (execute-sql s2 "COMMIT" nil)
          (sql-runtime-error (e) (setq got-err (asql-error-code e))))
        (format t "KV:err:~A~%" got-err)
        (format t "KV:tx_active:~A~%" (asql-db-tx-active s2))
        (format t "KV:tx_iso:~A~%" (asql-db-tx-isolation s2))
        (format t "KV:guc_iso:~A~%" (setting-get s2 "transaction_isolation"))
        (format t "KV:guc_ro:~A~%" (setting-get s2 "transaction_read_only"))
        (format t "KV:guc_def:~A~%" (setting-get s2 "transaction_deferrable"))
        (format t "KV:docs_shared:~S~%" (exec-result-rows (execute-sql shared "SELECT id, on_call FROM doctors ORDER BY id" nil)))
        (format t "KV:docs_s2:~S~%" (exec-result-rows (execute-sql s2 "SELECT id, on_call FROM doctors ORDER BY id" nil)))))))
"""
        kv = _run_lisp(body, dialect="pg")
        self.assertEqual(kv["err"], "40001")
        self.assertEqual(kv["tx_active"], "NIL")
        self.assertEqual(kv["tx_iso"], "NIL")
        self.assertEqual(kv["guc_iso"], "read committed")
        self.assertEqual(kv["guc_ro"], "off")
        self.assertEqual(kv["guc_def"], "off")
        self.assertEqual(kv["docs_shared"], "((1 0) (2 1))")
        self.assertEqual(kv["docs_s2"], "((1 0) (2 1))")

    def test_sqlite_failed_commit_keeps_tx_open(self) -> None:
        body = r"""
(let ((db (open-db ":memory:")))
  (execute-sql db "PRAGMA foreign_keys = ON" nil)
  (execute-sql db "CREATE TABLE p (id INTEGER PRIMARY KEY)" nil)
  (execute-sql db "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p DEFERRABLE INITIALLY DEFERRED)" nil)
  (execute-sql db "BEGIN" nil)
  (execute-sql db "INSERT INTO c VALUES (1, 999)" nil)
  (let ((got-err nil))
    (handler-case (execute-sql db "COMMIT" nil)
      (sql-runtime-error (e) (setq got-err (asql-error-code e))))
    (format t "KV:err:~A~%" got-err)
    (format t "KV:tx_active:~A~%" (asql-db-tx-active db))
    (format t "KV:pend:~A~%" (asql-db-deferred-fk-pending db))
    (execute-sql db "INSERT INTO p VALUES (999)" nil)
    (execute-sql db "COMMIT" nil)
    (format t "KV:tx_after_retry:~A~%" (asql-db-tx-active db))
    (format t "KV:rows:~A~%" (length (exec-result-rows (execute-sql db "SELECT id FROM c" nil))))))
"""
        kv = _run_lisp(body, dialect="sqlite")
        self.assertEqual(kv["err"], "23503")
        self.assertEqual(kv["tx_active"], "T")
        self.assertEqual(kv["pend"], "T")
        self.assertEqual(kv["tx_after_retry"], "NIL")
        self.assertEqual(kv["rows"], "1")


if __name__ == "__main__":
    unittest.main()
