#!/usr/bin/env python3
"""Wave 60 S286: ALTER TABLE / runtime FOREIGN KEY SQLSTATE parity (42804/42830/42704).

Covers:
1. TEMP-table ALTER TABLE ... ADD CONSTRAINT ... FOREIGN KEY resolves TEMP parent
   tables even when invoked on a synthetic validation probe struct (foreign_key.sql:826-895).
2. Incompatible referencing/referenced column types raise SQLSTATE 42804 (matching PG 17.12),
   both on TEMP and permanent tables, single and composite, including out-of-order columns.
3. Compatible PG type promotions (int4->real, text->varchar, int2->int4) and matching
   permutations succeed.
4. Existing referenced table lacking a matching PK/UNIQUE constraint raises SQLSTATE 42830
   (non-unique column, composite subset, partial UNIQUE index); omitted referenced columns
   with no PK raise SQLSTATE 42704.
5. Permanent child referencing a TEMP-only parent preserves S67's deferred XX000 contract
   (never silently binding to TEMP).
6. SQLite dialect keeps XX000 / 'foreign key mismatch - "child" referencing "parent"' unchanged.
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
class TestPgFkAlterConstraint42804S286(unittest.TestCase):
    _tmp: str = ""
    _pg_cm: EphemeralPostgres | None = None
    _pg_srv: EphemeralPostgres | None = None
    _art_proc: subprocess.Popen[bytes] | None = None
    _art_port: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        base_dir = os.environ.get("TMPDIR", "/fast/tmp")
        if not os.path.isdir(base_dir):
            base_dir = "/tmp"
        cls._tmp = tempfile.mkdtemp(prefix="asql_s286_", dir=base_dir)
        cls._pg_cm = EphemeralPostgres(
            DEFAULT_PG_BIN,
            pg_lib=DEFAULT_PG_LIB or None,
            base_tmp=cls._tmp,
        )
        cls._pg_srv = cls._pg_cm.__enter__()
        art_db = os.path.join(cls._tmp, "art_s286.db")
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

    def test_temp_table_alter_fk_type_matrix_vs_pg17(self) -> None:
        assert self._pg_srv is not None
        pg_c, art_c = self._connect_pair("s286_temp_fk")
        try:
            stmts = [
                (
                    "CREATE TEMP TABLE pktable_s286 ("
                    "id1 INT4 PRIMARY KEY, id2 VARCHAR(4) UNIQUE, "
                    "id3 REAL UNIQUE, UNIQUE(id1, id2, id3))",
                    None,
                ),
                (
                    "CREATE TEMP TABLE fktable_s286 ("
                    "x1 INT4 REFERENCES pktable_s286(id1), "
                    "x2 VARCHAR(4) REFERENCES pktable_s286(id2), "
                    "x3 REAL REFERENCES pktable_s286(id3), "
                    "x4 TEXT, x5 INT2)",
                    None,
                ),
                # 6 incompatible pairs -> 42804
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_2_3 FOREIGN KEY (x2) REFERENCES pktable_s286(id3)", "42804"),
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_2_1 FOREIGN KEY (x2) REFERENCES pktable_s286(id1)", "42804"),
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_3_1 FOREIGN KEY (x3) REFERENCES pktable_s286(id1)", "42804"),
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_1_2 FOREIGN KEY (x1) REFERENCES pktable_s286(id2)", "42804"),
                # 6 compatible pairs / permutations -> OK
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_1_3 FOREIGN KEY (x1) REFERENCES pktable_s286(id3)", None),
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_4_2 FOREIGN KEY (x4) REFERENCES pktable_s286(id2)", None),
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_5_1 FOREIGN KEY (x5) REFERENCES pktable_s286(id1)", None),
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_123_123 FOREIGN KEY (x1,x2,x3) REFERENCES pktable_s286(id1,id2,id3)", None),
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_213_213 FOREIGN KEY (x2,x1,x3) REFERENCES pktable_s286(id2,id1,id3)", None),
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_253_213 FOREIGN KEY (x2,x5,x3) REFERENCES pktable_s286(id2,id1,id3)", None),
                # 2 incompatible composite permutations -> 42804
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_123_231 FOREIGN KEY (x1,x2,x3) REFERENCES pktable_s286(id2,id3,id1)", "42804"),
                ("ALTER TABLE fktable_s286 ADD CONSTRAINT fk_241_132 FOREIGN KEY (x2,x4,x1) REFERENCES pktable_s286(id1,id3,id2)", "42804"),
                ("DROP TABLE fktable_s286", None),
                ("DROP TABLE pktable_s286", None),
            ]
            for sql, expected in stmts:
                pg_res = run_query_safe(pg_c, sql, timeout_s=5.0)
                art_res = run_query_safe(art_c, sql, timeout_s=5.0)
                self.assertEqual(pg_res["sqlstate"], expected, f"PG mismatch on {sql}: {pg_res}")
                self.assertEqual(art_res["sqlstate"], expected, f"ART mismatch on {sql}: {art_res}")
        finally:
            pg_c.close()
            art_c.close()
            self._pg_srv.drop_db("s286_temp_fk")

    def test_perm_fk_42804_42830_42704_and_s67_xx000(self) -> None:
        assert self._pg_srv is not None
        pg_c, art_c = self._connect_pair("s286_perm_fk")
        try:
            stmts = [
                ("CREATE TABLE p_int_s286 (a INT4 PRIMARY KEY)", None),
                ("CREATE TABLE f_txt_s286 (a TEXT)", None),
                ("ALTER TABLE f_txt_s286 ADD CONSTRAINT fk_ti FOREIGN KEY (a) REFERENCES p_int_s286(a)", "42804"),
                ("CREATE TABLE f_i2_s286 (a INT2)", None),
                ("ALTER TABLE f_i2_s286 ADD CONSTRAINT fk_i2 FOREIGN KEY (a) REFERENCES p_int_s286(a)", None),
                ("CREATE TABLE p_nu_s286 (a INT4)", None),
                ("CREATE TABLE f_nu_s286 (a INT4)", None),
                ("ALTER TABLE f_nu_s286 ADD CONSTRAINT fk_nu FOREIGN KEY (a) REFERENCES p_nu_s286(a)", "42830"),
                # Omitted parent columns with no PK on CREATE TABLE -> 42704
                # (NOTE: ALTER TABLE path in unowned engine-ddl-core.lisp:9973 still signals 42830.)
                ("CREATE TABLE f_nn_s286 (a INT4 REFERENCES p_nu_s286)", "42704"),
                ("CREATE TABLE p_comp_s286 (a INT4, b TEXT, UNIQUE(a, b))", None),
                ("CREATE TABLE f_sub_s286 (a INT4)", None),
                ("ALTER TABLE f_sub_s286 ADD CONSTRAINT fk_sub FOREIGN KEY (a) REFERENCES p_comp_s286(a)", "42830"),
                ("CREATE TABLE p_part_s286 (a INT4)", None),
                ("CREATE UNIQUE INDEX p_part_s286_ix ON p_part_s286(a) WHERE a > 0", None),
                ("CREATE TABLE f_part_s286 (a INT4)", None),
                ("ALTER TABLE f_part_s286 ADD CONSTRAINT fk_part FOREIGN KEY (a) REFERENCES p_part_s286(a)", "42830"),
            ]
            for sql, expected in stmts:
                pg_res = run_query_safe(pg_c, sql, timeout_s=5.0)
                art_res = run_query_safe(art_c, sql, timeout_s=5.0)
                self.assertEqual(pg_res["sqlstate"], expected, f"PG mismatch on {sql}: {pg_res}")
                self.assertEqual(art_res["sqlstate"], expected, f"ART mismatch on {sql}: {art_res}")

            # Preserve S67 contract: permanent child referencing TEMP-only parent raises XX000 at INSERT.
            self.assertIsNone(
                run_query_safe(art_c, "CREATE TEMP TABLE p_only_temp_s286 (id INT PRIMARY KEY)", timeout_s=5.0)["sqlstate"]
            )
            self.assertIsNone(
                run_query_safe(art_c, "CREATE TABLE c_perm_bad_s286 (id INT PRIMARY KEY, pid INT REFERENCES p_only_temp_s286)", timeout_s=5.0)["sqlstate"]
            )
            ins_res = run_query_safe(art_c, "INSERT INTO c_perm_bad_s286 VALUES (1, 1)", timeout_s=5.0)
            self.assertEqual(ins_res["sqlstate"], "XX000", ins_res)
            self.assertIn('foreign key mismatch - "c_perm_bad_s286" referencing "p_only_temp_s286"', ins_res["error_message"])
        finally:
            pg_c.close()
            art_c.close()
            self._pg_srv.drop_db("s286_perm_fk")

    def test_shadowed_temp_table_probe_does_not_leak_to_perm(self) -> None:
        assert self._pg_srv is not None
        pg_c, art_c = self._connect_pair("s286_shadow")
        try:
            for sql in (
                "CREATE TABLE sh_p_s286 (id INT PRIMARY KEY)",
                "INSERT INTO sh_p_s286 VALUES (1)",
                "CREATE TABLE sh_c_s286 (id INT PRIMARY KEY, pid INT)",
                "INSERT INTO sh_c_s286 VALUES (10, 1)",
                "CREATE TEMP TABLE sh_p_s286 (id INT PRIMARY KEY)",
                "INSERT INTO sh_p_s286 VALUES (2)",
                "CREATE TEMP TABLE sh_c_s286 (id INT PRIMARY KEY, pid INT)",
                "INSERT INTO sh_c_s286 VALUES (20, 2)",
            ):
                self.assertIsNone(run_query_safe(pg_c, sql, timeout_s=5.0)["sqlstate"], sql)
                self.assertIsNone(run_query_safe(art_c, sql, timeout_s=5.0)["sqlstate"], sql)

            # ALTER TABLE on unqualified sh_c_s286 targets TEMP sh_c_s286 -> TEMP sh_p_s286 (has 2).
            sql = "ALTER TABLE sh_c_s286 ADD CONSTRAINT fk_sh FOREIGN KEY (pid) REFERENCES sh_p_s286(id)"
            pg_res = run_query_safe(pg_c, sql, timeout_s=5.0)
            art_res = run_query_safe(art_c, sql, timeout_s=5.0)
            self.assertIsNone(pg_res["sqlstate"], pg_res)
            self.assertIsNone(art_res["sqlstate"], art_res)
        finally:
            pg_c.close()
            art_c.close()
            self._pg_srv.drop_db("s286_shadow")


class TestSqliteFkMismatchUnchangedS286(unittest.TestCase):
    def test_sqlite_keeps_xx000_foreign_key_mismatch(self) -> None:
        res = _run_eval(
            str(REPO_ROOT),
            "PRAGMA foreign_keys = ON;"
            "CREATE TABLE p_sq (a INTEGER);"
            "CREATE TABLE c_sq (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p_sq(a));"
            "INSERT INTO c_sq VALUES (1, 1);",
            "sqlite",
        )
        self.assertNotEqual(res.returncode, 0)
        self.assertIn('foreign key mismatch - "c_sq" referencing "p_sq"', res.stderr)
        self.assertNotIn("42830", res.stderr)
        self.assertNotIn("42804", res.stderr)


if __name__ == "__main__":
    unittest.main()
