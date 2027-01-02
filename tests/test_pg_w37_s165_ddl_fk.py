#!/usr/bin/env python3
"""Wave 37 S165: CREATE TABLE FOREIGN KEY validation parity vs live PG 17.12 + SQLite sanity.

Covers:
1. Parent table does not exist (42P01).
2. Referenced parent column does not exist (42703).
3. Referencing child column does not exist in table-level FK (42703).
4. System column in parent FK column list (0A000).
5. Omitted parent column list when parent has no PRIMARY KEY (42704).
6. Referencing vs referenced column count mismatch (42830).
7. Referenced parent columns lack matching PRIMARY KEY / UNIQUE constraint (42830).
8. Valid self-referencing FKs (explicit and omitted parent column list) succeed,
   and invalid self-referencing FKs fail without leaving a table in the catalog.
9. Failed CREATE TABLE does not leak into the catalog (subsequent DROP TABLE -> 42P01).
10. SQLite dialect sanity: CREATE TABLE continues to allow forward/unindexed FKs.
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
class TestPgCreateTableFkValidationS165(unittest.TestCase):
    _tmp: str = ""
    _pg_cm: EphemeralPostgres | None = None
    _pg_srv: EphemeralPostgres | None = None
    _art_proc: subprocess.Popen[bytes] | None = None
    _art_port: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.mkdtemp(prefix="asql_s165_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls._pg_cm = EphemeralPostgres(
            DEFAULT_PG_BIN,
            pg_lib=DEFAULT_PG_LIB or None,
            base_tmp=cls._tmp,
        )
        cls._pg_srv = cls._pg_cm.__enter__()
        art_db = os.path.join(cls._tmp, "art_s165.db")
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

    def _assert_pair_matches(self, db_name: str, stmts: list[str]) -> None:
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

    def test_invalid_fk_definitions_match_pg17(self) -> None:
        stmts = [
            "CREATE TABLE pktable_s165 (ptest1 int PRIMARY KEY, someoid oid)",
            # Missing child column (42703)
            "CREATE TABLE fk_fail1_s165 (ftest1 int, CONSTRAINT fkfail1 FOREIGN KEY (ftest2) REFERENCES pktable_s165)",
            # Missing parent column (42703)
            "CREATE TABLE fk_fail2_s165 (ftest1 int, CONSTRAINT fkfail1 FOREIGN KEY (ftest1) REFERENCES pktable_s165(ptest2))",
            "DROP TABLE fk_fail2_s165",  # must not exist (42P01)
            # Parent system column (0A000)
            "CREATE TABLE fk_fail4_s165 (ftest1 oid, CONSTRAINT fkfail1 FOREIGN KEY (ftest1) REFERENCES pktable_s165(tableoid))",
            # Missing parent table (42P01)
            "CREATE TABLE fk_noparent_s165 (ftest1 int REFERENCES no_such_parent_s165(id))",
            "CREATE TABLE fk_noparent2_s165 (ftest1 int REFERENCES no_such_parent_s165)",
            # Partial match of composite UNIQUE (42830) and omitted cols with no PK (42704)
            "CREATE TABLE pkcomp_s165 (ptest1 int, ptest2 int, UNIQUE(ptest1, ptest2))",
            "CREATE TABLE fk_fail_comp_s165 (ftest1 int REFERENCES pkcomp_s165(ptest1))",
            "DROP TABLE fk_fail_comp_s165",  # must not exist (42P01)
            "CREATE TABLE fk_nopk_s165 (ftest1 int REFERENCES pkcomp_s165)",
            # Omitted parent column count mismatch (2 child cols vs 1-col PK -> 42830)
            "CREATE TABLE fk_cnt_omitted_s165 (a int, b int, FOREIGN KEY (a, b) REFERENCES pktable_s165)",
            "DROP TABLE fk_cnt_omitted_s165",  # must not exist (42P01)
            # Parent with no key at all (42830 / 42704)
            "CREATE TABLE pknokey_s165 (a int, b int)",
            "CREATE TABLE fk_nokey_s165 (a int REFERENCES pknokey_s165(a))",
            "CREATE TABLE fk_nokey2_s165 (a int REFERENCES pknokey_s165)",
            "DROP TABLE pknokey_s165",
            "DROP TABLE pkcomp_s165",
            "DROP TABLE pktable_s165",
        ]
        self._assert_pair_matches("s165_invalid_fk", stmts)

    def test_self_ref_and_actions_match_pg17(self) -> None:
        stmts = [
            # Valid self-ref (explicit and omitted parent column list)
            "CREATE TABLE self_ok1_s165 (a int PRIMARY KEY, b int REFERENCES self_ok1_s165(a) ON DELETE SET DEFAULT ON UPDATE CASCADE)",
            "INSERT INTO self_ok1_s165 VALUES (1, 1), (2, 1)",
            "SELECT a, b FROM self_ok1_s165 ORDER BY a",
            "CREATE TABLE self_ok2_s165 (a int PRIMARY KEY, b int REFERENCES self_ok2_s165)",
            "INSERT INTO self_ok2_s165 VALUES (10, NULL), (11, 10)",
            "SELECT a, b FROM self_ok2_s165 ORDER BY a",
            # Invalid self-ref (non-unique target 42830, missing column 42703)
            "CREATE TABLE self_bad1_s165 (a int, b int REFERENCES self_bad1_s165(a))",
            "DROP TABLE self_bad1_s165",  # 42P01
            "CREATE TABLE self_bad2_s165 (a int PRIMARY KEY, b int REFERENCES self_bad2_s165(no_col))",
            "DROP TABLE self_bad2_s165",  # 42P01
            "DROP TABLE self_ok2_s165",
            "DROP TABLE self_ok1_s165",
        ]
        self._assert_pair_matches("s165_self_ref", stmts)

    def test_temp_perm_restriction_and_quoted_system_col_name_match_pg17(self) -> None:
        stmts = [
            # P1: TEMP table cannot reference a permanent table (42P16)
            "CREATE TABLE perm_p_s165 (id int PRIMARY KEY)",
            "CREATE TEMP TABLE temp_c_s165 (x int REFERENCES perm_p_s165(id))",
            "DROP TABLE temp_c_s165",  # must not exist (42P01)
            # P2: quoted user column "CTID" is allowed as FK target (not rejected as 0A000)
            'CREATE TABLE qcol_p_s165 (id int PRIMARY KEY, "CTID" int UNIQUE)',
            'CREATE TABLE qcol_c_s165 (x int REFERENCES qcol_p_s165("CTID"))',
            'CREATE TABLE qcol_self_s165 (id int PRIMARY KEY, "CTID" int UNIQUE, x int REFERENCES qcol_self_s165("CTID"))',
            "DROP TABLE qcol_self_s165",
            "DROP TABLE qcol_c_s165",
            "DROP TABLE qcol_p_s165",
            "DROP TABLE perm_p_s165",
        ]
        self._assert_pair_matches("s165_astra_fixes", stmts)

        # P1: permanent child referencing TEMP-only table preserves S67's
        # deferred-XX000 contract for valid defs, while still validating
        # columns (42703) and PK/UNIQUE keys (42830) against the TEMP table.
        assert self._pg_srv is not None
        self._pg_srv.create_db("s165_perm_temp_val")
        pg_c = self._pg_srv.connect("s165_perm_temp_val", timeout=10.0)
        art_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self._art_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=10.0,
        )
        try:
            for sql, expected_art, expected_pg in (
                ("CREATE TEMP TABLE temp_only_s165 (id int PRIMARY KEY)", None, None),
                ("CREATE TABLE perm_badcol_s165 (x int REFERENCES temp_only_s165(no_col))", "42703", "42P16"),
                ("DROP TABLE perm_badcol_s165", "42P01", "42P01"),
                ("CREATE TEMP TABLE temp_nokey_s165 (a int)", None, None),
                ("CREATE TABLE perm_badkey_s165 (x int REFERENCES temp_nokey_s165(a))", "42830", "42P16"),
                ("DROP TABLE perm_badkey_s165", "42P01", "42P01"),
            ):
                pg_res = run_query_safe(pg_c, sql, timeout_s=5.0)
                art_res = run_query_safe(art_c, sql, timeout_s=5.0)
                self.assertEqual(pg_res["sqlstate"], expected_pg, sql)
                self.assertEqual(art_res["sqlstate"], expected_art, sql)
        finally:
            pg_c.close()
            art_c.close()
            self._pg_srv.drop_db("s165_perm_temp_val")


class TestSqliteCreateTableFkUnchangedS165(unittest.TestCase):
    def test_sqlite_allows_forward_and_unindexed_fk_ddl(self) -> None:
        res = _run_eval(
            str(REPO_ROOT),
            "CREATE TABLE child_sq (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES missing_parent(id));"
            "CREATE TABLE parent_sq (a INTEGER, b INTEGER);"
            "CREATE TABLE child_unidx (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES parent_sq(a));"
            "SELECT name FROM sqlite_master WHERE type='table' ORDER BY name;",
            "sqlite",
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(
            res.stdout.strip().splitlines(),
            ["child_sq", "child_unidx", "parent_sq"],
        )


if __name__ == "__main__":
    unittest.main()
