#!/usr/bin/env python3
"""Parity and AST tests for Wave 30 S111 (Parser Unlocks):
1. INTERSECT ALL / EXCEPT ALL unlocked in PG dialect (exact bag execution in select.lisp),
   preserving SQLite dialect parity.
2. Data-modifying WITH (INSERT/UPDATE/DELETE inside CTEs) unlocked in PG dialect,
   keeping MERGE and non-top-level DML WITH at 0A000.
3. PG infix `^` (power, left-associative precedence 85) and unary `@` (abs).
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
DEFAULT_ARTERIAL = (
    os.environ.get("ARTERIAL_BIN")
    or shutil.which("arterial")
    or "/fast/tmp/arterial-c56/arterial"
)
DEFAULT_PG_BIN = os.environ.get("PG_BIN") or (
    os.path.dirname(os.path.realpath(shutil.which("initdb")))
    if shutil.which("initdb")
    else "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin"
)
DEFAULT_PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _stop_server(proc: subprocess.Popen[bytes]) -> None:
    if proc.poll() is None:
        proc.terminate()
        try:
            proc.wait(timeout=5)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=5)
    if proc.stdout is not None:
        proc.stdout.close()
    if proc.stderr is not None:
        proc.stderr.close()


def _run_lisp(code: str, dialect: str = "pg") -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_DIALECT"] = dialect
    program = (
        f'(load "{REPO_ROOT / "load.lisp"}") '
        '(let ((asql.util:*sql-dialect* '
        '(or (asql.util:parse-dialect-name (asql.util:get-env "ASQL_DIALECT")) :sqlite))) '
        f"{code})"
    )
    return subprocess.run(
        [DEFAULT_ARTERIAL, "eval", "-p", program],
        env=env,
        text=True,
        capture_output=True,
        timeout=30,
    )


def _norm_rows(rows: list[list[str | None]]) -> list[list[str | None]]:
    out: list[list[str | None]] = []
    for row in rows:
        nr: list[str | None] = []
        for v in row:
            if v is None:
                nr.append(None)
            else:
                try:
                    if "." in v and float(v).is_integer():
                        nr.append(str(int(float(v))))
                        continue
                except ValueError:
                    pass
                nr.append(v)
        out.append(nr)
    return out


def _err_sqlstate(res) -> str | None:
    return res["sqlstate"]


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL)
    and pathlib.Path(DEFAULT_ARTERIAL).is_file()
    and os.path.isdir(DEFAULT_PG_BIN),
    "arterial binary or PostgreSQL 17 binaries unavailable",
)
class TestPgW30S111Parser(unittest.TestCase):
    pg_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    pg_env: dict[str, str] = {}
    pg_port: int = 0
    art_pg_proc: subprocess.Popen[bytes] | None = None
    art_pg_port: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s111_pg_", dir="/fast/tmp")
        pgdata = os.path.join(cls.pg_tmpdir.name, "pgdata")
        cls.pg_env = os.environ.copy()
        cls.pg_env["LC_ALL"] = "C"
        if DEFAULT_PG_LIB:
            existing = cls.pg_env.get("LD_LIBRARY_PATH", "")
            cls.pg_env["LD_LIBRARY_PATH"] = (
                f"{DEFAULT_PG_LIB}:{existing}" if existing else DEFAULT_PG_LIB
            )
        subprocess.run(
            [
                os.path.join(DEFAULT_PG_BIN, "initdb"),
                "-D",
                pgdata,
                "-U",
                pg_oracle.PG_DEFAULT_USER,
                "--auth=trust",
                "-E",
                "UTF8",
                "--locale=C",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        cls.pg_port = pg_oracle._pick_free_port()
        subprocess.run(
            [
                os.path.join(DEFAULT_PG_BIN, "pg_ctl"),
                "-D",
                pgdata,
                "-l",
                os.path.join(cls.pg_tmpdir.name, "pg.log"),
                "-o",
                f"-p {cls.pg_port} -k {cls.pg_tmpdir.name} -h {pg_oracle.PG_DEFAULT_HOST}",
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s111_art_", dir="/fast/tmp")
        cls.art_pg_proc, cls.art_pg_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT),
            DEFAULT_ARTERIAL,
            os.path.join(cls.art_tmpdir.name, "art_pg.db"),
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.art_pg_proc is not None:
            _stop_server(cls.art_pg_proc)
        if cls.art_tmpdir is not None:
            cls.art_tmpdir.cleanup()
        if cls.pg_tmpdir is not None:
            pgdata = os.path.join(cls.pg_tmpdir.name, "pgdata")
            if os.path.isdir(pgdata):
                subprocess.run(
                    [os.path.join(DEFAULT_PG_BIN, "pg_ctl"), "-D", pgdata, "stop", "-m", "fast"],
                    env=cls.pg_env,
                    stdout=subprocess.DEVNULL,
                    stderr=subprocess.DEVNULL,
                )
            cls.pg_tmpdir.cleanup()

    def _client(self, port: int) -> pg_oracle.PgWireClient:
        return pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )

    def _run_both(self, sql: str):
        pg_c = self._client(self.pg_port)
        art_c = self._client(self.art_pg_port)
        try:
            return pg_c.simple_query(sql), art_c.simple_query(sql)
        finally:
            pg_c.close()
            art_c.close()

    def _exec_both(self, sql: str) -> None:
        pg_res, art_res = self._run_both(sql)
        self.assertIsNone(pg_res["sqlstate"], f"PG setup error on {sql}: {pg_res}")
        self.assertIsNone(art_res["sqlstate"], f"ART setup error on {sql}: {art_res}")

    def test_intersect_all_and_except_all_parity(self) -> None:
        self._exec_both("DROP TABLE IF EXISTS s111_a, s111_b, s111_c")
        self._exec_both("CREATE TABLE s111_a (id int, grp int)")
        self._exec_both("CREATE TABLE s111_b (id int, grp int)")
        self._exec_both("CREATE TABLE s111_c (id int, flag bool)")
        self._exec_both(
            "INSERT INTO s111_a VALUES (1, 10), (2, 10), (2, 20), (3, NULL), (4, 10)"
        )
        self._exec_both(
            "INSERT INTO s111_b VALUES (1, 10), (2, 20), (2, 20), (3, NULL), (5, 30)"
        )
        self._exec_both(
            "INSERT INTO s111_c VALUES (1, false), (2, true), (3, false)"
        )

        queries = [
            # Basic bag INTERSECT ALL
            "SELECT * FROM ((VALUES (1),(1),(1),(2),(NULL),(NULL)) INTERSECT ALL (VALUES (1),(1),(2),(2),(NULL))) t(v) ORDER BY 1 NULLS LAST",
            # Basic bag EXCEPT ALL
            "SELECT * FROM ((VALUES (1),(1),(1),(2),(NULL),(NULL)) EXCEPT ALL (VALUES (1),(2),(2),(NULL))) t(v) ORDER BY 1 NULLS LAST",
            # Complex nested setops matching s9_10
            "((SELECT id FROM s111_a WHERE id IS NOT NULL UNION ALL SELECT id FROM s111_b WHERE id <= 4) "
            "INTERSECT ALL "
            "(SELECT id FROM s111_b UNION SELECT 1)) "
            "EXCEPT "
            "(SELECT id FROM s111_c WHERE flag IS FALSE) "
            "ORDER BY id",
            # EXCEPT ALL with NULLs matching s9_11
            "(SELECT grp::int AS g FROM s111_a UNION ALL SELECT grp::int FROM s111_b) "
            "EXCEPT ALL "
            "(SELECT 10 UNION ALL SELECT 20) "
            "ORDER BY g NULLS LAST",
        ]
        for q in queries:
            pg_res, art_res = self._run_both(q)
            self.assertIsNone(pg_res["sqlstate"], f"PG failed on {q}: {pg_res}")
            self.assertIsNone(art_res["sqlstate"], f"ART failed on {q}: {art_res}")
            self.assertEqual(art_res["rows"], pg_res["rows"], f"Mismatch on {q}")

    def test_sqlite_dialect_preserves_setops_ast(self) -> None:
        for sql in (
            "SELECT 1 INTERSECT ALL SELECT 1",
            "SELECT 1 EXCEPT ALL SELECT 1",
        ):
            proc = _run_lisp(f'(asql.sql:parse-sql "{sql}")', dialect="sqlite")
            self.assertNotEqual(proc.returncode, 0, proc.stdout + proc.stderr)
            self.assertIn("42601", proc.stdout + proc.stderr)

    def test_dml_with_ctes_parity(self) -> None:
        self._exec_both("DROP TABLE IF EXISTS s111_inv, s111_audit")
        self._exec_both(
            "CREATE TABLE s111_inv (id int PRIMARY KEY, sku text, qty int)"
        )
        self._exec_both(
            "CREATE TABLE s111_audit (id int, action text, sku text, delta int)"
        )
        self._exec_both(
            "INSERT INTO s111_inv VALUES (1, 'A', 10), (2, 'B', 5), (3, 'C', 8)"
        )

        # s5_05 pattern: UPDATE in WITH feeding INSERT ... RETURNING
        q_s5_05 = (
            "WITH moved AS ("
            "  UPDATE s111_inv SET qty = qty - 3 WHERE qty >= 8 RETURNING sku, -3 AS delta"
            ") "
            "INSERT INTO s111_audit (action, sku, delta) "
            "SELECT 'ship', sku, delta FROM moved RETURNING action, sku, delta"
        )
        pg_res, art_res = self._run_both(q_s5_05)
        self.assertIsNone(pg_res["sqlstate"], pg_res)
        self.assertIsNone(art_res["sqlstate"], art_res)
        self.assertEqual(sorted(art_res["rows"]), sorted(pg_res["rows"]))

        # Verify table state matches
        pg_inv, art_inv = self._run_both("SELECT id, sku, qty FROM s111_inv ORDER BY id")
        self.assertEqual(art_inv["rows"], pg_inv["rows"])

        # s5_07a pattern: DELETE ... USING in WITH feeding SELECT
        q_s5_07a = (
            "WITH purged AS ("
            "  DELETE FROM s111_inv USING s111_audit a "
            "  WHERE s111_inv.sku = a.sku AND s111_inv.qty < 6 "
            "  RETURNING s111_inv.id, s111_inv.sku"
            ") SELECT * FROM purged ORDER BY id"
        )
        pg_res, art_res = self._run_both(q_s5_07a)
        self.assertIsNone(pg_res["sqlstate"], pg_res)
        self.assertIsNone(art_res["sqlstate"], art_res)
        self.assertEqual(art_res["rows"], pg_res["rows"])

        # INSERT in WITH feeding SELECT
        q_ins = (
            "WITH added AS ("
            "  INSERT INTO s111_inv VALUES (4, 'D', 12) RETURNING id, sku, qty"
            ") SELECT id, sku, qty FROM added"
        )
        pg_res, art_res = self._run_both(q_ins)
        self.assertIsNone(pg_res["sqlstate"], pg_res)
        self.assertIsNone(art_res["sqlstate"], art_res)
        self.assertEqual(art_res["rows"], pg_res["rows"])

    def test_dml_with_merge_and_subquery_still_0a000(self) -> None:
        self._exec_both("DROP TABLE IF EXISTS s111_m")
        self._exec_both("CREATE TABLE s111_m (id int)")

        art_c = self._client(self.art_pg_port)
        try:
            art_merge = art_c.simple_query(
                "WITH m AS (MERGE INTO s111_m USING (SELECT 1 AS id) s ON s111_m.id = s.id WHEN NOT MATCHED THEN INSERT VALUES (s.id)) SELECT 1"
            )
            self.assertEqual(_err_sqlstate(art_merge), "0A000")

            art_sub = art_c.simple_query(
                "SELECT * FROM (WITH d AS (DELETE FROM s111_m RETURNING id) SELECT * FROM d) s"
            )
            self.assertEqual(_err_sqlstate(art_sub), "0A000")
        finally:
            art_c.close()

    def test_pg_caret_pow_and_unary_at_abs_parity(self) -> None:
        queries = [
            "SELECT 2 ^ 3",
            "SELECT 2 ^ 3 ^ 2",
            "SELECT 2 ^ 3 + 1",
            "SELECT 1004.3::float8 ^ '2.0'::float8",
            "SELECT NULL::float8 ^ 2",
            "SELECT 1::float8 ^ 'NaN'::float8",
            "SELECT @(-5)",
            "SELECT @(-3.5)",
            "SELECT @0",
            "SELECT @(NULL::int)",
            "SELECT @(-10) + @(-2)",
            "SELECT (@(-10)) + (@(-2))",
        ]
        for q in queries:
            pg_res, art_res = self._run_both(q)
            self.assertIsNone(pg_res["sqlstate"], f"PG failed on {q}: {pg_res}")
            self.assertIsNone(art_res["sqlstate"], f"ART failed on {q}: {art_res}")
            self.assertEqual(
                _norm_rows(art_res["rows"]),
                _norm_rows(pg_res["rows"]),
                f"Mismatch on {q}: PG={pg_res['rows']} ART={art_res['rows']}",
            )


if __name__ == "__main__":
    unittest.main()
