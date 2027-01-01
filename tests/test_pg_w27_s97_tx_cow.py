"""Wave 27 Slice S97: CoW table row-list isolation & SELECT-list generate_series parity."""

from __future__ import annotations

import os
import pathlib
import shutil
import socket
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _find_arterial() -> str:
    bin_path = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial")
    if not bin_path:
        raise unittest.SkipTest("ARTERIAL_BIN not set and arterial not on PATH")
    return bin_path


def _find_pg_bin() -> str | None:
    cand = os.environ.get("PG_BIN")
    if cand and os.path.isfile(os.path.join(cand, "initdb")):
        return cand
    found = shutil.which("initdb")
    return os.path.dirname(os.path.realpath(found)) if found else None


def _run_lisp(expr: str) -> str:
    arterial = _find_arterial()
    load_lisp = str(REPO_ROOT / "load.lisp")
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(f'(load "{load_lisp}")\n')
        tf.write(expr + "\n")
        script_path = tf.name
    try:
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        env["ASQL_DIALECT"] = "pg"
        proc = subprocess.run(
            [arterial, "run", script_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
            )
        return proc.stdout
    finally:
        try:
            os.unlink(script_path)
        except OSError:
            pass


def _exec(client: pg_oracle.PgWireClient, sql: str) -> dict:
    return client.simple_query(sql)


def _must_exec(client: pg_oracle.PgWireClient, sql: str) -> dict:
    res = client.simple_query(sql)
    if res["sqlstate"] is not None:
        raise AssertionError(
            f"SQL failed [{res['sqlstate']}] {res.get('error_message')}: {sql}"
        )
    return res


def _connect(port: int) -> pg_oracle.PgWireClient:
    return pg_oracle.PgWireClient(
        "127.0.0.1", port, user="postgres", database="postgres", timeout=30.0
    )


class TestTxCowIsolation(unittest.TestCase):
    def setUp(self) -> None:
        self.tmpdir = tempfile.TemporaryDirectory()
        self.db_path = os.path.join(self.tmpdir.name, "cow.db")
        self.art_bin = _find_arterial()
        self.proc, self.port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), self.art_bin, self.db_path
        )

    def tearDown(self) -> None:
        if self.proc is not None:
            self.proc.terminate()
            try:
                self.proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                self.proc.kill()
                self.proc.wait(timeout=5)
            if self.proc.stdout is not None:
                self.proc.stdout.close()
            if self.proc.stderr is not None:
                self.proc.stderr.close()
        self.tmpdir.cleanup()

    def test_cow_multi_session_snapshot_isolation(self) -> None:
        c1 = _connect(self.port)
        c2 = _connect(self.port)
        try:
            _must_exec(c1, "CREATE TABLE ro (id int PRIMARY KEY, v text)")
            _must_exec(c1, "CREATE TABLE rw (id int PRIMARY KEY, n int)")
            _must_exec(c1, "INSERT INTO ro VALUES (1, 'orig'), (2, 'two')")
            _must_exec(c1, "INSERT INTO rw VALUES (1, 10), (2, 20)")

            # c1 opens TX and snapshots both tables via CoW
            _must_exec(c1, "BEGIN")
            self.assertEqual(
                _must_exec(c1, "SELECT id, v FROM ro ORDER BY id")["rows"],
                [["1", "orig"], ["2", "two"]],
            )

            # c2 modifies BOTH tables and commits while c1 is open
            _must_exec(c2, "BEGIN")
            _must_exec(c2, "INSERT INTO ro VALUES (3, 'new')")
            _must_exec(c2, "UPDATE ro SET v = 'mutated' WHERE id = 1")
            _must_exec(c2, "DELETE FROM ro WHERE id = 2")
            _must_exec(c2, "UPDATE rw SET n = 999 WHERE id = 1")
            _must_exec(c2, "INSERT INTO rw VALUES (3, 30)")
            # c1 must not see c2's uncommitted writes
            self.assertEqual(
                _must_exec(c1, "SELECT id, n FROM rw ORDER BY id")["rows"],
                [["1", "10"], ["2", "20"]],
            )
            _must_exec(c2, "COMMIT")

            # c1 STILL sees its pre-commit snapshot for both tables
            self.assertEqual(
                _must_exec(c1, "SELECT id, v FROM ro ORDER BY id")["rows"],
                [["1", "orig"], ["2", "two"]],
            )
            self.assertEqual(
                _must_exec(c1, "SELECT id, n FROM rw ORDER BY id")["rows"],
                [["1", "10"], ["2", "20"]],
            )

            # c1 writes to rw only; ro must stay untouched on c1 and c2
            _must_exec(c1, "INSERT INTO rw VALUES (4, 40)")
            _must_exec(c1, "COMMIT")

            # Now both sessions see the merged state
            expected_ro = [["1", "mutated"], ["3", "new"]]
            expected_rw = [["1", "999"], ["2", "20"], ["3", "30"], ["4", "40"]]
            self.assertEqual(
                _must_exec(c1, "SELECT id, v FROM ro ORDER BY id")["rows"], expected_ro
            )
            self.assertEqual(
                _must_exec(c2, "SELECT id, v FROM ro ORDER BY id")["rows"], expected_ro
            )
            self.assertEqual(
                _must_exec(c1, "SELECT id, n FROM rw ORDER BY id")["rows"], expected_rw
            )
            self.assertEqual(
                _must_exec(c2, "SELECT id, n FROM rw ORDER BY id")["rows"], expected_rw
            )
        finally:
            c1.close()
            c2.close()

    def test_cow_savepoint_repeated_rollback_to(self) -> None:
        c = _connect(self.port)
        try:
            _must_exec(c, "CREATE TABLE sp (id int PRIMARY KEY, v int)")
            _must_exec(c, "INSERT INTO sp VALUES (1, 100), (2, 200)")
            _must_exec(c, "BEGIN")
            _must_exec(c, "UPDATE sp SET v = 101 WHERE id = 1")
            _must_exec(c, "SAVEPOINT s1")
            _must_exec(c, "INSERT INTO sp VALUES (3, 300)")
            _must_exec(c, "UPDATE sp SET v = 999 WHERE id = 1")
            _must_exec(c, "DELETE FROM sp WHERE id = 2")
            _must_exec(c, "ROLLBACK TO s1")
            self.assertEqual(
                _must_exec(c, "SELECT id, v FROM sp ORDER BY id")["rows"],
                [["1", "101"], ["2", "200"]],
            )
            # Second mutation + ROLLBACK TO same savepoint s1 (tests CoW idempotency)
            _must_exec(c, "INSERT INTO sp VALUES (4, 400)")
            _must_exec(c, "DELETE FROM sp WHERE id = 1")
            _must_exec(c, "UPDATE sp SET v = 777 WHERE id = 2")
            _must_exec(c, "ROLLBACK TO s1")
            self.assertEqual(
                _must_exec(c, "SELECT id, v FROM sp ORDER BY id")["rows"],
                [["1", "101"], ["2", "200"]],
            )
            _must_exec(c, "COMMIT")
            self.assertEqual(
                _must_exec(c, "SELECT id, v FROM sp ORDER BY id")["rows"],
                [["1", "101"], ["2", "200"]],
            )
        finally:
            c.close()

    def test_cow_concurrent_unique_conflict_and_rollback(self) -> None:
        c1 = _connect(self.port)
        c2 = _connect(self.port)
        try:
            _must_exec(c1, "CREATE TABLE uq (id int PRIMARY KEY, tag text UNIQUE)")
            _must_exec(c1, "INSERT INTO uq VALUES (1, 'a')")

            _must_exec(c1, "BEGIN")
            _must_exec(c2, "BEGIN")
            _must_exec(c1, "INSERT INTO uq VALUES (10, 'dup')")
            _must_exec(c2, "INSERT INTO uq VALUES (10, 'other')")
            _must_exec(c2, "COMMIT")

            err = _exec(c1, "COMMIT")
            self.assertEqual(err["sqlstate"], "23505")
            _must_exec(c1, "ROLLBACK")

            self.assertEqual(
                _must_exec(c2, "SELECT id, tag FROM uq ORDER BY id")["rows"],
                [["1", "a"], ["10", "other"]],
            )
            self.assertEqual(
                _must_exec(c1, "SELECT id, tag FROM uq ORDER BY id")["rows"],
                [["1", "a"], ["10", "other"]],
            )
        finally:
            c1.close()
            c2.close()

    def test_cow_fk_cascade_and_triggers_isolation(self) -> None:
        c1 = _connect(self.port)
        c2 = _connect(self.port)
        try:
            _must_exec(c1, "CREATE TABLE parent (id int PRIMARY KEY)")
            _must_exec(
                c1,
                "CREATE TABLE child (id int PRIMARY KEY, pid int REFERENCES parent(id) ON DELETE CASCADE)",
            )
            _must_exec(c1, "INSERT INTO parent VALUES (1), (2)")
            _must_exec(c1, "INSERT INTO child VALUES (10, 1), (20, 2)")

            _must_exec(c1, "BEGIN")
            self.assertEqual(
                _must_exec(c1, "SELECT id, pid FROM child ORDER BY id")["rows"],
                [["10", "1"], ["20", "2"]],
            )
            # c2 deletes parent=1 (cascades to child=10)
            _must_exec(c2, "DELETE FROM parent WHERE id = 1")
            # c1 must still see its original snapshot across parent and child
            self.assertEqual(
                _must_exec(c1, "SELECT id FROM parent ORDER BY id")["rows"],
                [["1"], ["2"]],
            )
            self.assertEqual(
                _must_exec(c1, "SELECT id, pid FROM child ORDER BY id")["rows"],
                [["10", "1"], ["20", "2"]],
            )
            _must_exec(c1, "COMMIT")

            self.assertEqual(
                _must_exec(c1, "SELECT id, pid FROM child ORDER BY id")["rows"],
                [["20", "2"]],
            )
        finally:
            c1.close()
            c2.close()

        # Also verify trigger cross-table mutation isolation on CoW-shared views
        out = _run_lisp(
            """
            (let* ((shared (asql.exec:open-db ":memory:"))
                   (s1 (asql.exec::%make-asql-db
                        :tables (asql.exec::asql-db-tables shared)
                        :indexes (asql.exec::asql-db-indexes shared)
                        :dirty-tables (make-hash-table :test 'equal)
                        :dirty-indexes (make-hash-table :test 'equal)
                        :layout (make-hash-table :test 'equal)
                        :btree-roots (make-hash-table :test 'equal)
                        :shared shared
                        :txm (asql.wal::make-tx-manager :wal nil))))
              (asql.exec:execute-sql shared "CREATE TABLE main_t (id int PRIMARY KEY)")
              (asql.exec:execute-sql shared "CREATE TABLE audit_t (msg text)")
              (asql.exec:execute-sql shared "CREATE TRIGGER trg_m_ins AFTER INSERT ON main_t BEGIN INSERT INTO audit_t VALUES ('ins'); END;")
              (asql.exec:execute-sql s1 "BEGIN")
              (asql.exec:execute-sql shared "INSERT INTO main_t VALUES (1)")
              (format t "s1-audit=~D~%" (length (asql.exec:result-rows (asql.exec:execute-sql s1 "SELECT msg FROM audit_t"))))
              (format t "sh-audit=~D~%" (length (asql.exec:result-rows (asql.exec:execute-sql shared "SELECT msg FROM audit_t"))))
              (asql.exec:execute-sql s1 "ROLLBACK")
              (format t "after-rb-s1-audit=~D~%" (length (asql.exec:result-rows (asql.exec:execute-sql s1 "SELECT msg FROM audit_t")))))
            """
        )
        kv = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(kv["s1-audit"], "0")
        self.assertEqual(kv["sh-audit"], "1")
        self.assertEqual(kv["after-rb-s1-audit"], "1")

    def test_cow_serial_rollback_and_alter_table(self) -> None:
        c1 = _connect(self.port)
        c2 = _connect(self.port)
        try:
            _must_exec(c1, "CREATE TABLE ser (id serial PRIMARY KEY, v text)")
            _must_exec(c1, "INSERT INTO ser (v) VALUES ('one')")
            _must_exec(c1, "BEGIN")
            _must_exec(c1, "INSERT INTO ser (v) VALUES ('rolled')")
            _must_exec(c1, "ROLLBACK")
            _must_exec(c1, "INSERT INTO ser (v) VALUES ('after')")
            self.assertEqual(
                _must_exec(c1, "SELECT id, v FROM ser ORDER BY id")["rows"],
                [["1", "one"], ["3", "after"]],
            )

            _must_exec(c1, "BEGIN")
            self.assertEqual(
                _must_exec(c1, "SELECT id, v FROM ser ORDER BY id")["rows"],
                [["1", "one"], ["3", "after"]],
            )
            _must_exec(c2, "ALTER TABLE ser ADD COLUMN extra int DEFAULT 7")
            self.assertEqual(
                _must_exec(c1, "SELECT id, v FROM ser ORDER BY id")["rows"],
                [["1", "one"], ["3", "after"]],
            )
            _must_exec(c1, "ROLLBACK")
            self.assertEqual(
                _must_exec(c1, "SELECT id, v, extra FROM ser ORDER BY id")["rows"],
                [["1", "one", "7"], ["3", "after", "7"]],
            )
        finally:
            c1.close()
            c2.close()

    def test_cow_lisp_spine_sharing_invariant(self) -> None:
        out = _run_lisp(
            """
            (let* ((shared (asql.exec:open-db ":memory:"))
                   (sess (asql.exec::%make-asql-db
                          :tables (asql.exec::asql-db-tables shared)
                          :indexes (asql.exec::asql-db-indexes shared)
                          :dirty-tables (make-hash-table :test 'equal)
                          :dirty-indexes (make-hash-table :test 'equal)
                          :layout (make-hash-table :test 'equal)
                          :btree-roots (make-hash-table :test 'equal)
                          :shared shared
                          :txm (asql.wal::make-tx-manager :wal nil))))
              (asql.exec:execute-sql shared "CREATE TABLE ro (id int PRIMARY KEY, v int)")
              (asql.exec:execute-sql shared "CREATE TABLE rw (id int PRIMARY KEY, v int)")
              (asql.exec:execute-sql shared "INSERT INTO ro VALUES (1, 10), (2, 20)")
              (asql.exec:execute-sql shared "INSERT INTO rw VALUES (1, 100), (2, 200)")
              (asql.exec:execute-sql sess "BEGIN")
              (let ((s-ro (gethash "ro" (asql.exec::asql-db-tables shared)))
                    (v-ro (gethash "ro" (asql.exec::asql-db-tables sess)))
                    (s-rw (gethash "rw" (asql.exec::asql-db-tables shared)))
                    (v-rw (gethash "rw" (asql.exec::asql-db-tables sess))))
                (format t "begin-ro-eq=~A~%" (eq (asql.exec::asql-table-rows s-ro) (asql.exec::asql-table-rows v-ro)))
                (format t "begin-ro-shared=~A~%" (asql.exec::asql-table-rows-shared-p v-ro))
                (format t "begin-rw-eq=~A~%" (eq (asql.exec::asql-table-rows s-rw) (asql.exec::asql-table-rows v-rw)))
                (asql.exec:execute-sql sess "INSERT INTO rw VALUES (3, 300)")
                (format t "after-write-ro-eq=~A~%" (eq (asql.exec::asql-table-rows s-ro) (asql.exec::asql-table-rows v-ro)))
                (format t "after-write-rw-eq=~A~%" (eq (asql.exec::asql-table-rows s-rw) (asql.exec::asql-table-rows v-rw)))
                (format t "after-write-rw-owned=~A~%" (not (asql.exec::asql-table-rows-shared-p v-rw)))
                (format t "shared-rw-len=~D~%" (length (asql.exec::asql-table-rows s-rw)))
                (format t "sess-rw-len=~D~%" (length (asql.exec::asql-table-rows v-rw)))
                (asql.exec:execute-sql sess "COMMIT")
                (format t "commit-shared-rw-len=~D~%" (length (asql.exec::asql-table-rows (gethash "rw" (asql.exec::asql-db-tables shared)))))))
            """
        )
        kv = dict(line.split("=", 1) for line in out.strip().splitlines() if "=" in line)
        self.assertEqual(kv["begin-ro-eq"], "T")
        self.assertEqual(kv["begin-ro-shared"], "T")
        self.assertEqual(kv["begin-rw-eq"], "T")
        self.assertEqual(kv["after-write-ro-eq"], "T")
        self.assertEqual(kv["after-write-rw-eq"], "NIL")
        self.assertEqual(kv["after-write-rw-owned"], "T")
        self.assertEqual(kv["shared-rw-len"], "2")
        self.assertEqual(kv["sess-rw-len"], "3")
        self.assertEqual(kv["commit-shared-rw-len"], "3")


class TestSelectGenerateSeriesParity(unittest.TestCase):
    def setUp(self) -> None:
        self.tmpdir = tempfile.TemporaryDirectory()
        self.db_path = os.path.join(self.tmpdir.name, "gs.db")
        self.art_bin = _find_arterial()
        self.proc, self.port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), self.art_bin, self.db_path
        )
        self.pg_proc_started = False
        self.pg_bin = _find_pg_bin()
        self.pg_port = None
        self.pg_env = os.environ.copy()
        self.pg_env["LC_ALL"] = "C"
        pg_lib = os.environ.get("PG_LIB")
        if pg_lib:
            existing = self.pg_env.get("LD_LIBRARY_PATH", "")
            self.pg_env["LD_LIBRARY_PATH"] = f"{pg_lib}:{existing}" if existing else pg_lib
        if self.pg_bin:
            self.pgdata = os.path.join(self.tmpdir.name, "pgdata")
            sockdir = os.path.join(self.tmpdir.name, "sock")
            os.mkdir(sockdir)
            s = socket.socket()
            s.bind(("127.0.0.1", 0))
            self.pg_port = s.getsockname()[1]
            s.close()
            subprocess.run(
                [
                    os.path.join(self.pg_bin, "initdb"),
                    "-D",
                    self.pgdata,
                    "-U",
                    "postgres",
                    "--auth=trust",
                    "--no-sync",
                ],
                env=self.pg_env,
                check=True,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
            subprocess.run(
                [
                    os.path.join(self.pg_bin, "pg_ctl"),
                    "-D",
                    self.pgdata,
                    "-l",
                    os.path.join(self.tmpdir.name, "pg.log"),
                    "-o",
                    f"-h 127.0.0.1 -p {self.pg_port} -k {sockdir} -c ssl=off",
                    "-w",
                    "start",
                ],
                env=self.pg_env,
                check=True,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
            self.pg_proc_started = True

    def tearDown(self) -> None:
        if self.pg_proc_started and self.pg_bin:
            subprocess.run(
                [os.path.join(self.pg_bin, "pg_ctl"), "-D", self.pgdata, "-m", "fast", "-w", "stop"],
                env=self.pg_env,
                check=False,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if self.proc is not None:
            self.proc.terminate()
            try:
                self.proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                self.proc.kill()
                self.proc.wait(timeout=5)
            if self.proc.stdout is not None:
                self.proc.stdout.close()
            if self.proc.stderr is not None:
                self.proc.stderr.close()
        self.tmpdir.cleanup()

    def test_select_generate_series_vs_pg(self) -> None:
        art = _connect(self.port)
        pg = _connect(self.pg_port) if self.pg_port else None
        try:
            setup = [
                "CREATE TABLE t (a int)",
                "INSERT INTO t VALUES (0), (2), (NULL), (3)",
                "CREATE TABLE y (x int)",
                "INSERT INTO y SELECT generate_series(1, 10)",
            ]
            for s in setup:
                _must_exec(art, s)
                if pg:
                    _must_exec(pg, s)

            queries = [
                "SELECT x FROM y ORDER BY x",
                "SELECT generate_series(1, 3)",
                "SELECT generate_series(1, 5, 2)",
                "SELECT generate_series(5, 1, -1)",
                "SELECT generate_series(1, 0)",
                "SELECT generate_series(NULL::int, 3)",
                "SELECT generate_series(1, 3), generate_series(1, 2)",
                "SELECT generate_series(1, 3) AS g, 99 AS c",
                "SELECT generate_series(1, 0) AS g, 99 AS c",
                "SELECT generate_series(1, 3) + 10 AS x",
                "SELECT generate_series(1, 2) + generate_series(10, 20, 10) AS s",
                "SELECT a, generate_series(1, a) AS g FROM t ORDER BY a, g",
                "SELECT a, generate_series(1, a) * 2 AS d FROM t ORDER BY a, d",
                "SELECT generate_series(1, 3) FROM (VALUES (10), (20)) v(a)",
                "SELECT generate_series(1, 5) AS g WHERE false",
                "SELECT generate_series(1, 3, 0) AS g WHERE false",
                "SELECT generate_series(1, 5) AS g ORDER BY 1 DESC LIMIT 2 OFFSET 1",
                "SELECT DISTINCT generate_series(1, 4) % 2 AS m ORDER BY m",
                "WITH c AS (SELECT generate_series(1, 5) AS n) SELECT n FROM c ORDER BY n",
            ]
            for q in queries:
                ar = _must_exec(art, q)
                if pg:
                    pr = _must_exec(pg, q)
                    self.assertEqual(ar["columns"], pr["columns"], f"cols mismatch for {q}")
                    self.assertEqual(ar["rows"], pr["rows"], f"rows mismatch for {q}")
                else:
                    self.assertIsNone(ar["sqlstate"], f"failed {q}")

            # Error parity
            self.assertEqual(_exec(art, "SELECT generate_series(1, 3, 0)")["sqlstate"], "22023")
            self.assertEqual(_exec(art, "SELECT generate_series(1)")["sqlstate"], "42883")
            self.assertEqual(
                _exec(art, "SELECT generate_series(1, generate_series(1, 3))")["sqlstate"],
                "0A000",
            )
            # Astra P2: CASE containing generate_series must be rejected
            for q_case, exp_state in [
                ("SELECT CASE WHEN false THEN generate_series(1,3) ELSE 0 END", "0A000"),
                ("SELECT CASE generate_series(1,3) WHEN 1 THEN 1 ELSE 0 END", "0A000"),
                ("SELECT CASE WHEN true THEN 0 ELSE generate_series(1,3) END", "0A000"),
                ("SELECT CASE WHEN generate_series(1,3) = 1 THEN 1 ELSE 0 END", "42804"),
            ]:
                self.assertEqual(_exec(art, q_case)["sqlstate"], exp_state, q_case)
                if pg:
                    self.assertEqual(_exec(pg, q_case)["sqlstate"], exp_state, q_case)

            # Astra P1: :plain expressions evaluate per emitted expanded row (volatile + empty range)
            vr = _must_exec(art, "SELECT random(), generate_series(1, 3)")
            self.assertEqual(len(vr["rows"]), 3)
            self.assertEqual(len({r[0] for r in vr["rows"]}), 3)
            er = _must_exec(art, "SELECT 1/0, generate_series(1, 0)")
            self.assertEqual(er["rows"], [])

            # Astra P2: plain LIMIT stops before evaluating later rows
            lr = _must_exec(art, "SELECT 1/(generate_series(1, 3)-2) LIMIT 1")
            self.assertEqual(lr["rows"], [["-1"]])
            if pg:
                self.assertEqual(
                    _must_exec(pg, "SELECT 1/(generate_series(1, 3)-2) LIMIT 1")["rows"],
                    [["-1"]],
                )
            # OFFSET=1 must still evaluate row 2 (k=1) and raise 22012
            self.assertEqual(
                _exec(art, "SELECT 1/(generate_series(1, 3)-1) LIMIT 1 OFFSET 1")["sqlstate"],
                "22012",
            )
            # LIMIT 2 across multiple input rows stops cleanly
            self.assertEqual(
                _must_exec(art, "SELECT generate_series(1, 3) FROM (VALUES (10), (20)) v(a) LIMIT 2")["rows"],
                [["1"], ["2"]],
            )
            # LIMIT 0 skips evaluation
            self.assertEqual(
                _must_exec(art, "SELECT 1/0, generate_series(1, 3) LIMIT 0")["rows"],
                [],
            )
            if pg:
                self.assertEqual(_exec(pg, "SELECT generate_series(1, 3, 0)")["sqlstate"], "22023")
                self.assertEqual(_exec(pg, "SELECT generate_series(1)")["sqlstate"], "42883")
                self.assertEqual(
                    _exec(pg, "SELECT 1/(generate_series(1, 3)-1) LIMIT 1 OFFSET 1")["sqlstate"],
                    "22012",
                )
        finally:
            art.close()
            if pg:
                pg.close()


if __name__ == "__main__":
    unittest.main()
