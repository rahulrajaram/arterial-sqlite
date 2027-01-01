#!/usr/bin/env python3
"""Slice S31: PostgreSQL enforces foreign keys by default; SQLite defaults OFF."""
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


def _start_server(repo, db_path, dialect):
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


def _run_eval(repo, sql, dialect):
    env = os.environ.copy()
    env["ASQL_ROOT"] = repo
    env["ASQL_MODE"] = "eval"
    env["ASQL_DIALECT"] = dialect
    env["ASQL_DB"] = ":memory:"
    env["ASQL_SQL"] = sql
    return subprocess.run(
        [_arterial_bin(), "run", os.path.join(repo, "load.lisp")],
        env=env,
        capture_output=True,
        text=True,
        timeout=30,
    )


class TestPgFkDefault(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
        cls.tmpdir = tempfile.mkdtemp(prefix="asql_s31_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls.pg_db = os.path.join(cls.tmpdir, "pg_fk.db")
        cls.pg_proc, cls.pg_port = _start_server(cls.repo, cls.pg_db, "pg")

    @classmethod
    def tearDownClass(cls):
        _stop_server(cls.pg_proc)
        shutil.rmtree(cls.tmpdir, ignore_errors=True)

    def _query(self, sql):
        c = _PgConn("127.0.0.1", self.pg_port)
        try:
            return _parse_messages(c.simple_query(sql))
        finally:
            c.close()

    def test_pg_rejects_orphan_insert_with_23503_by_default(self):
        _, _, err = self._query("CREATE TABLE s31_parent (id INTEGER PRIMARY KEY, name TEXT NOT NULL)")
        self.assertIsNone(err)
        _, _, err = self._query(
            "CREATE TABLE s31_child (id INTEGER PRIMARY KEY, parent_id INTEGER NOT NULL REFERENCES s31_parent (id))"
        )
        self.assertIsNone(err)

        _, _, err = self._query("INSERT INTO s31_child VALUES (1, 999)")
        self.assertIsNotNone(err)
        self.assertEqual(_err_sqlstate(err), "23503")

        _, rows, err = self._query("SELECT COUNT(*) FROM s31_child")
        self.assertIsNone(err)
        self.assertEqual(rows, [[b"0"]])

    def test_pg_valid_insert_and_on_delete_behavior(self):
        _, _, err = self._query("CREATE TABLE s31_casc_p (id INTEGER PRIMARY KEY)")
        self.assertIsNone(err)
        _, _, err = self._query(
            "CREATE TABLE s31_casc_c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES s31_casc_p (id) ON DELETE CASCADE)"
        )
        self.assertIsNone(err)
        _, _, err = self._query("CREATE TABLE s31_rest_p (id INTEGER PRIMARY KEY)")
        self.assertIsNone(err)
        _, _, err = self._query(
            "CREATE TABLE s31_rest_c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES s31_rest_p (id) ON DELETE RESTRICT)"
        )
        self.assertIsNone(err)

        _, _, err = self._query("INSERT INTO s31_casc_p VALUES (1), (2)")
        self.assertIsNone(err)
        _, _, err = self._query("INSERT INTO s31_casc_c VALUES (10, 1), (11, 2)")
        self.assertIsNone(err)

        _, _, err = self._query("DELETE FROM s31_casc_p WHERE id = 1")
        self.assertIsNone(err)
        _, rows, err = self._query("SELECT id, pid FROM s31_casc_c ORDER BY id")
        self.assertIsNone(err)
        self.assertEqual(rows, [[b"11", b"2"]])

        _, _, err = self._query("INSERT INTO s31_rest_p VALUES (1)")
        self.assertIsNone(err)
        _, _, err = self._query("INSERT INTO s31_rest_c VALUES (10, 1)")
        self.assertIsNone(err)
        _, _, err = self._query("DELETE FROM s31_rest_p WHERE id = 1")
        self.assertIsNotNone(err)
        self.assertEqual(_err_sqlstate(err), "23503")

    def test_pg_pragma_foreign_keys_off_opt_out(self):
        c = _PgConn("127.0.0.1", self.pg_port)
        try:
            _, _, err = _parse_messages(c.simple_query("CREATE TABLE s31_opt_p (id INTEGER PRIMARY KEY)"))
            self.assertIsNone(err)
            _, _, err = _parse_messages(
                c.simple_query("CREATE TABLE s31_opt_c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES s31_opt_p (id))")
            )
            self.assertIsNone(err)
            _, rows, err = _parse_messages(c.simple_query("PRAGMA foreign_keys"))
            self.assertIsNone(err)
            self.assertEqual(rows, [[b"1"]])

            _, _, err = _parse_messages(c.simple_query("PRAGMA foreign_keys = OFF"))
            self.assertIsNone(err)
            _, _, err = _parse_messages(c.simple_query("INSERT INTO s31_opt_c VALUES (1, 999)"))
            self.assertIsNone(err)
            _, rows, err = _parse_messages(c.simple_query("SELECT COUNT(*) FROM s31_opt_c"))
            self.assertIsNone(err)
            self.assertEqual(rows, [[b"1"]])
        finally:
            c.close()

    def test_sqlite_keeps_foreign_keys_off_by_default(self):
        res_off = _run_eval(
            self.repo,
            "PRAGMA foreign_keys;"
            "CREATE TABLE p (id INTEGER PRIMARY KEY);"
            "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p (id));"
            "INSERT INTO c VALUES (1, 999);"
            "SELECT COUNT(*) FROM c;",
            "sqlite",
        )
        self.assertEqual(res_off.returncode, 0, msg=res_off.stderr)
        self.assertIn("0", res_off.stdout.splitlines())
        self.assertIn("1", res_off.stdout.splitlines())

        res_on = _run_eval(
            self.repo,
            "PRAGMA foreign_keys = ON;"
            "CREATE TABLE p (id INTEGER PRIMARY KEY);"
            "CREATE TABLE c (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p (id));"
            "INSERT INTO c VALUES (1, 999);",
            "sqlite",
        )
        self.assertNotEqual(res_on.returncode, 0)
        self.assertIn("23503", res_on.stderr)

    def test_pg_on_conflict_do_update_with_fk(self):
        sql = (
            "CREATE TABLE s31_up_p (id INTEGER PRIMARY KEY);"
            "CREATE TABLE s31_up_c ("
            "  id INTEGER PRIMARY KEY,"
            "  pid INTEGER NOT NULL REFERENCES s31_up_p (id),"
            "  k TEXT NOT NULL UNIQUE,"
            "  val TEXT NOT NULL"
            ");"
            "INSERT INTO s31_up_p VALUES (1);"
            "INSERT INTO s31_up_c VALUES (10, 1, 'k1', 'old');"
            "INSERT INTO s31_up_c VALUES (11, 1, 'k1', 'new') "
            "  ON CONFLICT (k) DO UPDATE SET val = EXCLUDED.val "
            "  RETURNING id, pid, k, val;"
        )
        _, rows, err = self._query(sql)
        self.assertIsNone(err)
        self.assertEqual(rows, [[b"10", b"1", b"k1", b"new"]])


if __name__ == "__main__":
    unittest.main()
