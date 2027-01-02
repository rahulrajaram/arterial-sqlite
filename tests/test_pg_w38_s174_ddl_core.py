#!/usr/bin/env python3
"""Wave 38 S174: CREATE TABLE / ALTER TABLE DDL core parity vs live PG 17.12 + SQLite sanity.

Covers:
1. PG FOREIGN KEY column type compatibility validation (SQLSTATE 42804):
   - Incompatible single-column FKs (inet->int, numeric->int) fail with 42804.
   - Compatible cross-integer FK (int8->int, int->int) succeeds.
   - Composite swapped types ((inet, int)->(int, inet)) fail with 42804.
   - Composite mismatched types ((cidr, timestamp)->(int, inet)) fail with 42804.
   - Self-referencing swapped composite FK fails with 42804.
   - Failed CREATE TABLE does not leak into the catalog.
2. PG CHECK constraint system column restriction (SQLSTATE 42P10):
   - Table-level CHECK referencing ctid or xmin fails with 42P10.
   - Column-level CHECK referencing cmin fails with 42P10.
   - ALTER TABLE ... ADD CHECK referencing xmax fails with 42P10.
3. SQLite dialect sanity: CREATE TABLE continues to allow mismatched declared types on FKs.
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
class TestPgDdlCoreS174(unittest.TestCase):
    _tmp: str = ""
    _pg_cm: EphemeralPostgres | None = None
    _pg_srv: EphemeralPostgres | None = None
    _art_proc: subprocess.Popen[bytes] | None = None
    _art_port: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.mkdtemp(prefix="asql_s174_", dir=os.environ.get("TMPDIR", "/tmp"))
        cls._pg_cm = EphemeralPostgres(
            DEFAULT_PG_BIN,
            pg_lib=DEFAULT_PG_LIB or None,
            base_tmp=cls._tmp,
        )
        cls._pg_srv = cls._pg_cm.__enter__()
        art_db = os.path.join(cls._tmp, "art_s174.db")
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
        finally:
            art_c.close()
            pg_c.close()

    def test_fk_single_column_type_compat(self) -> None:
        self._assert_pair_matches(
            "s174_fk_single",
            [
                "CREATE TABLE s174_pk1 (ptest1 int PRIMARY KEY)",
                "CREATE TABLE s174_fk1 (ftest1 inet REFERENCES s174_pk1)",
                "CREATE TABLE s174_fk1 (ftest1 inet REFERENCES s174_pk1(ptest1))",
                "CREATE TABLE s174_fk1 (ftest1 numeric REFERENCES s174_pk1)",
                "DROP TABLE s174_fk1",
                "CREATE TABLE s174_fk1 (ftest1 int8 REFERENCES s174_pk1)",
                "DROP TABLE s174_fk1",
                "CREATE TABLE s174_fk1 (ftest1 int REFERENCES s174_pk1)",
                "DROP TABLE s174_fk1",
                "DROP TABLE s174_pk1",
            ],
        )

    def test_fk_composite_and_self_type_compat(self) -> None:
        self._assert_pair_matches(
            "s174_fk_comp",
            [
                "CREATE TABLE s174_pk2 (ptest1 int, ptest2 inet, PRIMARY KEY(ptest1, ptest2))",
                "CREATE TABLE s174_fk2 (ftest1 cidr, ftest2 timestamp, FOREIGN KEY(ftest1, ftest2) REFERENCES s174_pk2)",
                "CREATE TABLE s174_fk2 (ftest1 int, ftest2 inet, FOREIGN KEY(ftest2, ftest1) REFERENCES s174_pk2)",
                "CREATE TABLE s174_fk2 (ftest1 int, ftest2 inet, FOREIGN KEY(ftest2, ftest1) REFERENCES s174_pk2(ptest1, ptest2))",
                "CREATE TABLE s174_fk2 (ftest1 int, ftest2 inet, FOREIGN KEY(ftest1, ftest2) REFERENCES s174_pk2(ptest2, ptest1))",
                "CREATE TABLE s174_fk2 (ftest1 int, ftest2 inet, FOREIGN KEY(ftest2, ftest1) REFERENCES s174_pk2(ptest2, ptest1))",
                "DROP TABLE s174_fk2",
                "DROP TABLE s174_pk2",
                "CREATE TABLE s174_self (ptest1 int, ptest2 inet, ptest3 int, ptest4 inet, PRIMARY KEY(ptest1, ptest2), FOREIGN KEY(ptest3, ptest4) REFERENCES s174_self(ptest2, ptest1))",
                "CREATE TABLE s174_self (ptest1 int, ptest2 inet, ptest3 int, ptest4 inet, PRIMARY KEY(ptest1, ptest2), FOREIGN KEY(ptest4, ptest3) REFERENCES s174_self(ptest1, ptest2))",
                "CREATE TABLE s174_self (ptest1 int, ptest2 inet, ptest3 int, ptest4 inet, PRIMARY KEY(ptest1, ptest2), FOREIGN KEY(ptest3, ptest4) REFERENCES s174_self(ptest1, ptest2))",
                "DROP TABLE s174_self",
            ],
        )

    def test_check_forbidden_system_columns(self) -> None:
        self._assert_pair_matches(
            "s174_check_syscol",
            [
                "CREATE TABLE s174_chk1 (city text, is_capital bool, CHECK (NOT (is_capital AND ctid::text = 's174_chk1')))",
                "DROP TABLE s174_chk1",
                "CREATE TABLE s174_chk2 (a int, CHECK (xmin > 0))",
                "CREATE TABLE s174_chk3 (a int CHECK (cmin = 0))",
                "CREATE TABLE s174_chk4 (a int)",
                "ALTER TABLE s174_chk4 ADD CHECK (xmax = 0)",
                "DROP TABLE s174_chk4",
            ],
        )


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "ARTERIAL_BIN unavailable",
)
class TestSqliteDdlCoreSanityS174(unittest.TestCase):
    def test_sqlite_allows_unmatched_fk_types(self) -> None:
        res = _run_eval(
            str(REPO_ROOT),
            "CREATE TABLE pk_sq (id int PRIMARY KEY);"
            "CREATE TABLE fk_sq (x inet REFERENCES pk_sq(id));"
            "SELECT name FROM sqlite_master WHERE type='table' ORDER BY name;",
            "sqlite",
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertEqual(res.stdout.strip().splitlines(), ["fk_sq", "pk_sq"])

    def test_pg_fk_type_compat_and_check_syscol_eval(self) -> None:
        cases = [
            (
                "CREATE TABLE p1 (a int PRIMARY KEY);"
                "CREATE TABLE c1 (x inet REFERENCES p1);",
                "42804",
            ),
            (
                "CREATE TABLE p1 (a int PRIMARY KEY);"
                "CREATE TABLE c1 (x numeric REFERENCES p1);",
                "42804",
            ),
            (
                "CREATE TABLE p1 (a int PRIMARY KEY);"
                "CREATE TABLE c1 (x int8 REFERENCES p1);"
                "SELECT 1;",
                None,
            ),
            (
                "CREATE TABLE p2 (a int, b inet, PRIMARY KEY(a, b));"
                "CREATE TABLE c2 (x cidr, y timestamp, FOREIGN KEY(x, y) REFERENCES p2);",
                "42804",
            ),
            (
                "CREATE TABLE p2 (a int, b inet, PRIMARY KEY(a, b));"
                "CREATE TABLE c2 (x int, y inet, FOREIGN KEY(y, x) REFERENCES p2);",
                "42804",
            ),
            (
                "CREATE TABLE p2 (a int, b inet, PRIMARY KEY(a, b));"
                "CREATE TABLE c2 (x int, y inet, FOREIGN KEY(y, x) REFERENCES p2(b, a));"
                "SELECT 1;",
                None,
            ),
            (
                "CREATE TABLE s1 (a int, b inet, c int, d inet, PRIMARY KEY(a, b), FOREIGN KEY(d, c) REFERENCES s1(a, b));",
                "42804",
            ),
            (
                "CREATE TABLE s2 (a int, b inet, c int, d inet, PRIMARY KEY(a, b), FOREIGN KEY(c, d) REFERENCES s2(a, b));"
                "SELECT 1;",
                None,
            ),
            (
                "CREATE TABLE k1 (city text, is_capital bool, CHECK (NOT (is_capital AND ctid::text = 'k1')));",
                "42P10",
            ),
            (
                "CREATE TABLE k2 (a int, CHECK (xmin > 0));",
                "42P10",
            ),
            (
                "CREATE TABLE k3 (a int CHECK (cmin = 0));",
                "42P10",
            ),
            (
                "CREATE TABLE k4 (a int);"
                "ALTER TABLE k4 ADD CHECK (xmax = 0);",
                "42P10",
            ),
            (
                "CREATE TABLE k5 (a int, CHECK (k5.ctid IS NOT NULL));",
                "42P10",
            ),
            (
                "CREATE TABLE k6 (a int);"
                "ALTER TABLE k6 ADD CHECK (k6.xmin > 0);",
                "42P10",
            ),
            (
                "CREATE TABLE pn (a numeric PRIMARY KEY);"
                "CREATE TABLE cn (x int REFERENCES pn);"
                "SELECT 1;",
                None,
            ),
            (
                "CREATE TABLE pf (a float8 PRIMARY KEY);"
                "CREATE TABLE cf1 (x int REFERENCES pf);"
                "CREATE TABLE cf2 (x numeric REFERENCES pf);"
                "SELECT 1;",
                None,
            ),
            (
                "CREATE TABLE pi_f (a int PRIMARY KEY);"
                "CREATE TABLE ci_f (x float8 REFERENCES pi_f);",
                "42804",
            ),
            (
                "CREATE TABLE pn_f (a numeric PRIMARY KEY);"
                "CREATE TABLE cn_f (x float8 REFERENCES pn_f);",
                "42804",
            ),
            (
                "CREATE TABLE pdt (a timestamp PRIMARY KEY);"
                "CREATE TABLE cdt (x date REFERENCES pdt);"
                "CREATE TABLE pd2 (a date PRIMARY KEY);"
                "CREATE TABLE cd2 (x timestamp REFERENCES pd2);"
                "SELECT 1;",
                None,
            ),
            (
                "CREATE TABLE pdi (a inet PRIMARY KEY);"
                "CREATE TABLE cdi (x cidr REFERENCES pdi);"
                "SELECT 1;",
                None,
            ),
        ]
        for sql, expected_err in cases:
            with self.subTest(sql=sql):
                res = _run_eval(str(REPO_ROOT), sql, "pg")
                if expected_err is None:
                    self.assertEqual(res.returncode, 0, res.stderr)
                else:
                    self.assertNotEqual(res.returncode, 0, f"expected {expected_err} for {sql!r}, got stdout={res.stdout!r}")
                    self.assertIn(expected_err, res.stderr, f"expected {expected_err} in stderr for {sql!r}, got {res.stderr!r}")


if __name__ == "__main__":
    unittest.main()
