#!/usr/bin/env python3
"""Slice S37: PK-DELETE fast path correctness, index consistency, persistence, and FK checks."""
import os
import resource
import shutil
import signal
import subprocess
import tempfile
import time
import unittest

from tests.test_pgwire_wave2 import (
    _PgConn,
    _arterial_bin,
    _parse_messages,
)


def _err_sqlstate(err):
    if err is None:
        return None
    if isinstance(err, dict):
        return err.get("C")
    for part in err.split(b"\x00"):
        if part.startswith(b"C"):
            return part[1:].decode("utf-8", errors="replace")
    return None


def _start_server(repo, db_path, dialect="pg"):
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "server"
    env["ASQL_DIALECT"] = dialect
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = "127.0.0.1"
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = "1"

    def _preexec():
        soft, hard = resource.getrlimit(resource.RLIMIT_NOFILE)
        target = min(65536, hard)
        if soft < target:
            resource.setrlimit(resource.RLIMIT_NOFILE, (target, hard))

    proc = subprocess.Popen(
        [_arterial_bin(), "run", os.path.join(repo, "load.lisp")],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
        preexec_fn=_preexec,
    )
    deadline = time.monotonic() + 60.0
    port = None
    while time.monotonic() < deadline:
        line = proc.stdout.readline()
        if not line:
            stderr = proc.stderr.read().decode("utf-8", errors="replace")
            raise RuntimeError(f"server exited early: rc={proc.poll()} stderr={stderr}")
        text = line.decode("utf-8", errors="replace").strip()
        if text.startswith("READY "):
            port = int(text.split()[1])
            break
    if port is None:
        proc.kill()
        raise RuntimeError("server did not emit READY <port>")
    return proc, port


def _stop_server(proc):
    if proc and proc.poll() is None:
        proc.send_signal(signal.SIGTERM)
        try:
            proc.wait(timeout=15)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=5)
    for stream in (proc.stdout, proc.stderr) if proc else ():
        if stream is not None:
            try:
                stream.close()
            except OSError:
                pass


def _decode_rows(rows):
    return [
        [None if cell is None else (cell.decode("utf-8") if isinstance(cell, (bytes, bytearray)) else cell)
         for cell in row]
        for row in rows
    ]


def _query(port, sql):
    c = _PgConn("127.0.0.1", port)
    try:
        cols, rows, err = _parse_messages(c.simple_query(sql))
        return cols, _decode_rows(rows), err
    finally:
        c.close()


def _exec_ok(port, sql):
    _, rows, err = _query(port, sql)
    if err is not None:
        raise AssertionError(f"SQL failed ({sql!r}): {err}")
    return rows


def _exec_batch_tx(port, stmts):
    c = _PgConn("127.0.0.1", port)
    try:
        _, _, err = _parse_messages(c.simple_query("BEGIN"))
        if err is not None:
            raise AssertionError(f"BEGIN failed: {err}")
        for sql in stmts:
            _, _, err = _parse_messages(c.simple_query(sql))
            if err is not None:
                raise AssertionError(f"SQL failed ({sql!r}): {err}")
        _, _, err = _parse_messages(c.simple_query("COMMIT"))
        if err is not None:
            raise AssertionError(f"COMMIT failed: {err}")
    finally:
        c.close()


class TestPerfPkDelete(unittest.TestCase):
    def setUp(self):
        self.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        self.tmpdir = tempfile.mkdtemp(prefix="asql_s37_", dir=os.environ.get("TMPDIR", "/tmp"))
        self.db_path = os.path.join(self.tmpdir, "s37.db")

    def tearDown(self):
        shutil.rmtree(self.tmpdir, ignore_errors=True)

    def test_pk_delete_unindexed_and_persist_across_reopen(self):
        proc, port = _start_server(self.repo, self.db_path, "pg")
        try:
            _exec_ok(port, "CREATE TABLE t_plain (id INTEGER PRIMARY KEY, val TEXT)")
            _exec_batch_tx(
                port,
                [f"INSERT INTO t_plain (id, val) VALUES ({i}, 'v{i}')" for i in range(1, 6)],
            )

            # Delete middle, head, last, missing, repeated
            _exec_ok(port, "DELETE FROM t_plain WHERE id = 3")
            _exec_ok(port, "DELETE FROM t_plain WHERE id = 1")
            _exec_ok(port, "DELETE FROM t_plain WHERE id = 5")
            _exec_ok(port, "DELETE FROM t_plain WHERE id = 999")
            _exec_ok(port, "DELETE FROM t_plain WHERE id = 3")

            rows = _exec_ok(port, "SELECT id, val FROM t_plain ORDER BY id ASC")
            self.assertEqual(rows, [["2", "v2"], ["4", "v4"]])

            # Update a remaining row after tombstone deletes
            _exec_ok(port, "UPDATE t_plain SET val = 'updated' WHERE id = 2")
            rows = _exec_ok(port, "SELECT id, val FROM t_plain WHERE id = 2")
            self.assertEqual(rows, [["2", "updated"]])
        finally:
            _stop_server(proc)

        # Reopen and verify persistence
        proc2, port2 = _start_server(self.repo, self.db_path, "pg")
        try:
            rows = _exec_ok(port2, "SELECT id, val FROM t_plain ORDER BY id ASC")
            self.assertEqual(rows, [["2", "updated"], ["4", "v4"]])

            # Delete remaining rows down to empty and re-insert
            _exec_ok(port2, "DELETE FROM t_plain WHERE id = 2")
            _exec_ok(port2, "DELETE FROM t_plain WHERE id = 4")
            self.assertEqual(_exec_ok(port2, "SELECT COUNT(*) FROM t_plain"), [["0"]])

            _exec_ok(port2, "INSERT INTO t_plain (id, val) VALUES (10, 'fresh')")
            self.assertEqual(
                _exec_ok(port2, "SELECT id, val FROM t_plain ORDER BY id ASC"),
                [["10", "fresh"]],
            )
        finally:
            _stop_server(proc2)

    def test_pk_delete_secondary_index_consistency_and_reopen(self):
        proc, port = _start_server(self.repo, self.db_path, "pg")
        try:
            _exec_ok(port, "CREATE TABLE t_idx (id INTEGER PRIMARY KEY, k INTEGER, payload TEXT)")
            _exec_ok(port, "CREATE INDEX idx_t_idx_k ON t_idx (k)")
            _exec_batch_tx(
                port,
                [f"INSERT INTO t_idx (id, k, payload) VALUES ({i}, {i % 5}, 'p{i}')" for i in range(1, 51)],
            )

            # Delete a mix of head, middle, last, and duplicate-key rows
            for did in (1, 6, 11, 2, 25, 49, 50):
                _exec_ok(port, f"DELETE FROM t_idx WHERE id = {did}")

            self.assertEqual(_exec_ok(port, "SELECT COUNT(*) FROM t_idx"), [["43"]])
            k1_rows = _exec_ok(port, "SELECT id FROM t_idx WHERE k = 1 ORDER BY id ASC")
            k1_ids = [int(r[0]) for r in k1_rows]
            self.assertNotIn(1, k1_ids)
            self.assertNotIn(6, k1_ids)
            self.assertNotIn(11, k1_ids)
            self.assertEqual(k1_ids, [i for i in range(1, 51) if i % 5 == 1 and i not in (1, 6, 11)])
        finally:
            _stop_server(proc)

        # Reopen and verify both heap and secondary index match
        proc2, port2 = _start_server(self.repo, self.db_path, "pg")
        try:
            self.assertEqual(_exec_ok(port2, "SELECT COUNT(*) FROM t_idx"), [["43"]])
            k0_rows = _exec_ok(port2, "SELECT id FROM t_idx WHERE k = 0 ORDER BY id ASC")
            self.assertEqual(
                [int(r[0]) for r in k0_rows],
                [i for i in range(1, 51) if i % 5 == 0 and i not in (25, 50)],
            )
            k1_rows = _exec_ok(port2, "SELECT id FROM t_idx WHERE k = 1 ORDER BY id ASC")
            self.assertEqual(
                [int(r[0]) for r in k1_rows],
                [i for i in range(1, 51) if i % 5 == 1 and i not in (1, 6, 11)],
            )
        finally:
            _stop_server(proc2)

    def test_pk_delete_respects_fk_parent_check_in_pg_mode(self):
        proc, port = _start_server(self.repo, self.db_path, "pg")
        try:
            _exec_ok(port, "CREATE TABLE p_s37 (id INTEGER PRIMARY KEY, name TEXT)")
            _exec_ok(port, "CREATE TABLE c_s37 (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p_s37 (id))")
            _exec_ok(port, "INSERT INTO p_s37 (id, name) VALUES (1, 'keep')")
            _exec_ok(port, "INSERT INTO p_s37 (id, name) VALUES (2, 'free')")
            _exec_ok(port, "INSERT INTO c_s37 (id, pid) VALUES (10, 1)")

            # Referenced parent row MUST fail with 23503
            _, _, err = _query(port, "DELETE FROM p_s37 WHERE id = 1")
            self.assertIsNotNone(err, "expected FK violation deleting referenced parent row")
            self.assertEqual(_err_sqlstate(err), "23503")

            # Unreferenced parent row can be deleted
            _exec_ok(port, "DELETE FROM p_s37 WHERE id = 2")
            self.assertEqual(
                _exec_ok(port, "SELECT id FROM p_s37 ORDER BY id ASC"),
                [["1"]],
            )
        finally:
            _stop_server(proc)


if __name__ == "__main__":
    unittest.main()
