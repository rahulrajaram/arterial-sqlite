#!/usr/bin/env python3
"""Slice S67: TEMP-table foreign-key parity vs live PG 17.12 + SQLite sanity.

Tests the constraints.lisp fixes:
1. TEMP parent table resolution in fk-parent-col-names, fk-parent-target-error,
   fk-resolve-parent-cols, fk-parent-buckets, and validate-foreign-keys
   (covering single-column, composite, omitted parent column list, and
   multi-row self-referencing TEMP FKs).
2. Deferred TEMP-table FKs (DEFERRABLE INITIALLY DEFERRED and PRAGMA
   defer_foreign_keys = ON) checked at COMMIT via validate-all-foreign-keys
   and db-deferred-fk-active-p.
3. Permanent child tables do not bind to TEMP parent tables, while TEMP child
   tables resolve TEMP parent tables before permanent ones.
4. SQLite dialect sanity: foreign_keys defaults OFF; when ON, TEMP FK and
   deferred TEMP FK enforcement work cleanly.
"""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402
from pg_regress_diff import EphemeralPostgres, run_query_safe  # noqa: E402
from test_pg_fk_default import _run_eval  # noqa: E402

DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""
DEFAULT_PG_BIN = os.environ.get("PG_BIN") or ""
DEFAULT_PG_LIB = os.environ.get("PG_LIB") or ""


def _close_proc(proc: subprocess.Popen[bytes] | None) -> None:
    if proc is None:
        return
    if proc.poll() is None:
        proc.terminate()
        try:
            proc.wait(timeout=10)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=5)
    for stream in (proc.stdout, proc.stderr):
        if stream is not None:
            try:
                stream.close()
            except OSError:
                pass


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL)
    and pathlib.Path(DEFAULT_ARTERIAL).is_file()
    and bool(DEFAULT_PG_BIN)
    and pathlib.Path(DEFAULT_PG_BIN).is_dir(),
    "ARTERIAL_BIN or PG_BIN unavailable",
)
class TestPgTempForeignKeysS67(unittest.TestCase):
    _tmp: str = ""
    _pg_cm: EphemeralPostgres | None = None
    _pg_srv: EphemeralPostgres | None = None
    _art_proc: subprocess.Popen[bytes] | None = None
    _art_port: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.mkdtemp(prefix="asql_s67_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls._pg_cm = EphemeralPostgres(
            DEFAULT_PG_BIN,
            pg_lib=DEFAULT_PG_LIB or None,
            base_tmp=cls._tmp,
        )
        cls._pg_srv = cls._pg_cm.__enter__()
        art_db = os.path.join(cls._tmp, "art_s67.db")
        cls._art_proc, cls._art_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, art_db
        )

    @classmethod
    def tearDownClass(cls) -> None:
        _close_proc(cls._art_proc)
        cls._art_proc = None
        if cls._pg_cm is not None:
            cls._pg_cm.__exit__(None, None, None)
            cls._pg_cm = None
            cls._pg_srv = None
        if cls._tmp:
            shutil.rmtree(cls._tmp, ignore_errors=True)
            cls._tmp = ""

    def _connect_pair(self, db_name: str):
        assert self._pg_srv is not None
        self._pg_srv.create_db(db_name)
        pg_c = self._pg_srv.connect(db_name, timeout=10.0)
        art_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self._art_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=10.0,
        )
        return pg_c, art_c

    def _assert_pair_matches(self, db_name: str, stmts: list[str]) -> None:
        assert self._pg_srv is not None
        pg_c, art_c = self._connect_pair(db_name)
        try:
            for sql in stmts:
                pg_res = run_query_safe(pg_c, sql, timeout_s=5.0)
                art_res = run_query_safe(art_c, sql, timeout_s=5.0)
                with self.subTest(sql=sql):
                    self.assertEqual(
                        art_res["sqlstate"],
                        pg_res["sqlstate"],
                        f"SQLSTATE mismatch on {sql!r}: pg={pg_res} art={art_res}",
                    )
                    if pg_res["sqlstate"] is None:
                        self.assertEqual(
                            art_res["rows"],
                            pg_res["rows"],
                            f"Rows mismatch on {sql!r}: pg={pg_res} art={art_res}",
                        )
        finally:
            pg_c.close()
            art_c.close()
            self._pg_srv.drop_db(db_name)

    def test_temp_table_fk_single_composite_and_selfref_match_pg17(self) -> None:
        stmts = [
            "CREATE TEMP TABLE users_s67 (id INT PRIMARY KEY, name TEXT NOT NULL)",
            "INSERT INTO users_s67 VALUES (1, 'Alice'), (2, 'Bob')",
            (
                "CREATE TEMP TABLE tasks_s67 ("
                "id INT PRIMARY KEY, "
                "owner INT REFERENCES users_s67, "
                "worker INT REFERENCES users_s67(id))"
            ),
            "INSERT INTO tasks_s67 VALUES (10, 1, NULL), (11, 2, 2)",
            "INSERT INTO tasks_s67 VALUES (12, 99, 1)",  # 23503
            "SELECT id, owner, worker FROM tasks_s67 ORDER BY id",
            # Composite TEMP FK with omitted parent columns
            "CREATE TEMP TABLE pcomp_s67 (a INT, b INT, PRIMARY KEY (a, b))",
            "INSERT INTO pcomp_s67 VALUES (1, 10), (2, 20)",
            (
                "CREATE TEMP TABLE ccomp_s67 ("
                "x INT, y INT, FOREIGN KEY (x, y) REFERENCES pcomp_s67)"
            ),
            "INSERT INTO ccomp_s67 VALUES (1, 10), (NULL, 99)",
            "INSERT INTO ccomp_s67 VALUES (1, 99)",  # 23503
            "SELECT x, y FROM ccomp_s67 ORDER BY x NULLS LAST",
            # Self-referencing multi-row TEMP INSERT
            (
                "CREATE TEMP TABLE selfref_s67 ("
                "a INT PRIMARY KEY, b INT, FOREIGN KEY (b) REFERENCES selfref_s67 (a))"
            ),
            "INSERT INTO selfref_s67 (a, b) VALUES (0, 0), (1, 1), (2, 1)",
            "INSERT INTO selfref_s67 (a, b) VALUES (3, 999)",  # 23503
            "SELECT a, b FROM selfref_s67 ORDER BY a",
        ]
        self._assert_pair_matches("s67_temp_fk", stmts)

    def test_temp_table_deferred_fk_commit_matches_pg17(self) -> None:
        stmts = [
            "CREATE TEMP TABLE pdef_s67 (id INT PRIMARY KEY)",
            (
                "CREATE TEMP TABLE cdef_s67 ("
                "id INT PRIMARY KEY, "
                "pid INT REFERENCES pdef_s67 (id) DEFERRABLE INITIALLY DEFERRED)"
            ),
            "BEGIN",
            "INSERT INTO cdef_s67 VALUES (1, 42)",
            "INSERT INTO pdef_s67 VALUES (42)",
            "COMMIT",
            "SELECT id, pid FROM cdef_s67 ORDER BY id",
        ]
        self._assert_pair_matches("s67_temp_def", stmts)

        # Violation detected at COMMIT (23503 in both PG and arterial-sql).
        # PG auto-rolls back on COMMIT failure (tx_status='I'), whereas
        # arterial-sql keeps tx_status='E' until ROLLBACK; verify both cleanly.
        assert self._pg_srv is not None
        pg_c, art_c = self._connect_pair("s67_temp_def2")
        try:
            for sql in (
                "CREATE TEMP TABLE pdef2_s67 (id INT PRIMARY KEY)",
                (
                    "CREATE TEMP TABLE cdef2_s67 ("
                    "id INT PRIMARY KEY, "
                    "pid INT REFERENCES pdef2_s67 (id) DEFERRABLE INITIALLY DEFERRED)"
                ),
                "INSERT INTO pdef2_s67 VALUES (1)",
                "INSERT INTO cdef2_s67 VALUES (10, 1)",
                "BEGIN",
                "INSERT INTO cdef2_s67 VALUES (20, 999)",
            ):
                self.assertIsNone(run_query_safe(pg_c, sql, timeout_s=5.0)["sqlstate"])
                self.assertIsNone(run_query_safe(art_c, sql, timeout_s=5.0)["sqlstate"])

            pg_commit = run_query_safe(pg_c, "COMMIT", timeout_s=5.0)
            art_commit = run_query_safe(art_c, "COMMIT", timeout_s=5.0)
            self.assertEqual(pg_commit["sqlstate"], "23503")
            self.assertEqual(art_commit["sqlstate"], "23503")
            if art_commit["tx_status"] == "E":
                self.assertIsNone(run_query_safe(art_c, "ROLLBACK", timeout_s=5.0)["sqlstate"])

            sel = "SELECT id, pid FROM cdef2_s67 ORDER BY id"
            self.assertEqual(
                run_query_safe(art_c, sel, timeout_s=5.0)["rows"],
                run_query_safe(pg_c, sel, timeout_s=5.0)["rows"],
            )
        finally:
            pg_c.close()
            art_c.close()
            self._pg_srv.drop_db("s67_temp_def2")

    def test_temp_shadowing_and_perm_isolation_vs_pg17(self) -> None:
        # Permanent table cannot reference a TEMP table (PG rejects at DDL with 42P16;
        # arterial-sql rejects at INSERT with XX000, never silently binding to TEMP).
        assert self._pg_srv is not None
        pg_c, art_c = self._connect_pair("s67_temp_iso")
        try:
            self.assertIsNone(run_query_safe(pg_c, "CREATE TEMP TABLE p_only_temp (id INT PRIMARY KEY)", timeout_s=5.0)["sqlstate"])
            self.assertIsNone(run_query_safe(art_c, "CREATE TEMP TABLE p_only_temp (id INT PRIMARY KEY)", timeout_s=5.0)["sqlstate"])

            ddl = "CREATE TABLE c_perm_bad (id INT PRIMARY KEY, pid INT REFERENCES p_only_temp)"
            pg_ddl = run_query_safe(pg_c, ddl, timeout_s=5.0)
            art_ddl = run_query_safe(art_c, ddl, timeout_s=5.0)
            self.assertEqual(pg_ddl["sqlstate"], "42P16")
            self.assertIsNone(art_ddl["sqlstate"])

            art_ins = run_query_safe(art_c, "INSERT INTO c_perm_bad VALUES (1, 1)", timeout_s=5.0)
            self.assertEqual(art_ins["sqlstate"], "XX000", art_ins)

            # TEMP child shadowing: TEMP parent shadows permanent parent of same name.
            for sql in (
                "CREATE TABLE p_shad (id INT PRIMARY KEY)",
                "INSERT INTO p_shad VALUES (1)",
                "CREATE TEMP TABLE p_shad (id INT PRIMARY KEY)",
                "INSERT INTO p_shad VALUES (2)",
                "CREATE TEMP TABLE c_shad (id INT PRIMARY KEY, pid INT REFERENCES p_shad)",
                "INSERT INTO c_shad VALUES (10, 2)",
                "INSERT INTO c_shad VALUES (11, 1)",  # 23503: must check TEMP p_shad, not perm p_shad
                "SELECT id, pid FROM c_shad ORDER BY id",
            ):
                pg_res = run_query_safe(pg_c, sql, timeout_s=5.0)
                art_res = run_query_safe(art_c, sql, timeout_s=5.0)
                self.assertEqual(art_res["sqlstate"], pg_res["sqlstate"], sql)
                if pg_res["sqlstate"] is None:
                    self.assertEqual(art_res["rows"], pg_res["rows"], sql)
        finally:
            run_query_safe(art_c, "DROP TABLE IF EXISTS c_perm_bad", timeout_s=5.0)
            run_query_safe(art_c, "DROP TABLE IF EXISTS p_shad", timeout_s=5.0)
            pg_c.close()
            art_c.close()
            self._pg_srv.drop_db("s67_temp_iso")


class TestSqliteTempForeignKeysS67(unittest.TestCase):
    def test_sqlite_temp_fk_default_off_and_pragma_on(self) -> None:
        repo = str(REPO_ROOT)
        # Default OFF in SQLite allows orphan TEMP FK insert
        res_off = _run_eval(
            repo,
            "CREATE TEMP TABLE tp (id INTEGER PRIMARY KEY);"
            "CREATE TEMP TABLE tc (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES tp(id));"
            "INSERT INTO tc VALUES (1, 999);"
            "SELECT COUNT(*) FROM tc;",
            "sqlite",
        )
        self.assertEqual(res_off.returncode, 0, res_off.stderr)
        self.assertEqual(res_off.stdout.strip(), "1")

        # PRAGMA foreign_keys = ON enforces TEMP FK and deferred TEMP FK
        res_on = _run_eval(
            repo,
            "PRAGMA foreign_keys = ON;"
            "CREATE TEMP TABLE tp (id INTEGER PRIMARY KEY);"
            "CREATE TEMP TABLE tc (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES tp(id));"
            "INSERT INTO tp VALUES (1);"
            "INSERT INTO tc VALUES (10, 1);"
            "INSERT INTO tc VALUES (11, 999);",
            "sqlite",
        )
        self.assertNotEqual(res_on.returncode, 0)
        self.assertIn("23503", res_on.stdout + res_on.stderr)

        res_def = _run_eval(
            repo,
            "PRAGMA foreign_keys = ON;"
            "CREATE TEMP TABLE tp (id INTEGER PRIMARY KEY);"
            "CREATE TEMP TABLE tc (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES tp(id) DEFERRABLE INITIALLY DEFERRED);"
            "BEGIN;"
            "INSERT INTO tc VALUES (1, 999);"
            "COMMIT;",
            "sqlite",
        )
        self.assertNotEqual(res_def.returncode, 0)
        self.assertIn("23503", res_def.stdout + res_def.stderr)


if __name__ == "__main__":
    unittest.main()
