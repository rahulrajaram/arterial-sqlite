#!/usr/bin/env python3
"""W26 S90 tests: recursive CTE validation, col-expr-p fix, USING+GROUP BY 42803, and empty-set 42703."""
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

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _resolve_pg() -> tuple[str | None, str | None]:
    pg_bin = os.environ.get("PG_BIN")
    if not pg_bin:
        found = shutil.which("initdb")
        pg_bin = os.path.dirname(os.path.realpath(found)) if found else None
    pg_lib = os.environ.get("PG_LIB")
    return pg_bin, pg_lib


def _start_server(db_path: str, dialect: str) -> tuple[subprocess.Popen[bytes], int]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_MODE"] = "server"
    env["ASQL_DIALECT"] = dialect
    env["ASQL_DB"] = db_path
    env["ASQL_HOST"] = pg_oracle.PG_DEFAULT_HOST
    env["ASQL_PORT"] = "0"
    env["ASQL_WORKERS"] = "1"
    proc = subprocess.Popen(
        [DEFAULT_ARTERIAL, "run", str(REPO_ROOT / "load.lisp")],
        env=env,
        stdout=subprocess.PIPE,
        stderr=subprocess.PIPE,
    )
    assert proc.stdout is not None and proc.stderr is not None
    while True:
        line = proc.stdout.readline()
        if not line:
            err = proc.stderr.read().decode("utf-8", "replace")
            raise RuntimeError(f"arterial-sql exited early ({proc.returncode}): {err}")
        text = line.decode("utf-8", "replace").strip()
        if text.startswith("READY "):
            return proc, int(text.split()[1])


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestW26S90Select(unittest.TestCase):
    tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_pg_proc: subprocess.Popen[bytes] | None = None
    art_pg: pg_oracle.PgWireClient | None = None
    art_sq_proc: subprocess.Popen[bytes] | None = None
    art_sq: pg_oracle.PgWireClient | None = None
    pg_dir: str | None = None
    pg_bin: str | None = None
    pg_env: dict[str, str] | None = None
    pg_client: pg_oracle.PgWireClient | None = None

    @classmethod
    def setUpClass(cls) -> None:
        pg_bin, pg_lib = _resolve_pg()
        if not pg_bin or not os.path.isfile(os.path.join(pg_bin, "initdb")):
            raise unittest.SkipTest("PostgreSQL 17 binaries unavailable (set PG_BIN)")
        cls.pg_bin = pg_bin
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s90_", dir="/fast/tmp")

        cls.art_pg_proc, pg_port_art = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.tmpdir.name, "art_pg.db")
        )
        cls.art_pg = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            pg_port_art,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

        cls.art_sq_proc, sq_port_art = _start_server(
            os.path.join(cls.tmpdir.name, "art_sq.db"), "sqlite"
        )
        cls.art_sq = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            sq_port_art,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

        cls.pg_dir = os.path.join(cls.tmpdir.name, "pgdata")
        cls.pg_env = os.environ.copy()
        cls.pg_env["LC_ALL"] = "C"
        if pg_lib:
            existing = cls.pg_env.get("LD_LIBRARY_PATH", "")
            cls.pg_env["LD_LIBRARY_PATH"] = f"{pg_lib}:{existing}" if existing else pg_lib
        subprocess.run(
            [
                os.path.join(pg_bin, "initdb"),
                "-D",
                cls.pg_dir,
                "-U",
                pg_oracle.PG_DEFAULT_USER,
                "--auth=trust",
                "-E",
                "UTF8",
                "--no-sync",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        pg_port = pg_oracle._pick_free_port()
        subprocess.run(
            [
                os.path.join(pg_bin, "pg_ctl"),
                "-D",
                cls.pg_dir,
                "-l",
                os.path.join(cls.tmpdir.name, "pg.log"),
                "-o",
                f'-h {pg_oracle.PG_DEFAULT_HOST} -p {pg_port} -k "" -F',
                "start",
            ],
            env=cls.pg_env,
            check=True,
            stdout=subprocess.DEVNULL,
            stderr=subprocess.DEVNULL,
        )
        cls.pg_client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

        # Shared fixtures created on both PG and Arterial-PG
        setup_stmts = [
            "CREATE TEMP TABLE y (a integer)",
            "INSERT INTO y VALUES (1), (2), (3)",
            "CREATE TEMP TABLE department (id integer, parent_department integer, name text)",
            "INSERT INTO department VALUES (1, NULL, 'A'), (2, 1, 'B'), (3, 1, 'C')",
            "CREATE TEMP TABLE t1 (f1 integer, f2 integer)",
            "CREATE TEMP TABLE t2 (f1 bigint, f2 integer)",
            "CREATE TEMP TABLE s1 (f1 integer)",
            "CREATE TEMP TABLE s2 (f1 integer)",
            "INSERT INTO s1 VALUES (1), (2)",
            "INSERT INTO s2 VALUES (2), (3)",
            "CREATE TEMP TABLE j1 (a integer, b integer)",
            "CREATE TEMP TABLE j3 (x integer, y integer)",
        ]
        for s in setup_stmts:
            pr = cls.pg_client.simple_query(s)
            ar = cls.art_pg.simple_query(s)
            assert pr["sqlstate"] is None, f"PG setup failed: {s} -> {pr}"
            assert ar["sqlstate"] is None, f"ART setup failed: {s} -> {ar}"

    @classmethod
    def tearDownClass(cls) -> None:
        for attr in ("art_pg", "art_sq", "pg_client"):
            c = getattr(cls, attr, None)
            if c is not None:
                try:
                    c.close()
                except Exception:
                    pass
        for attr in ("art_pg_proc", "art_sq_proc"):
            p = getattr(cls, attr, None)
            if p is not None:
                p.terminate()
                try:
                    p.wait(timeout=5)
                except subprocess.TimeoutExpired:
                    p.kill()
        if cls.pg_bin and cls.pg_dir and cls.pg_env:
            subprocess.run(
                [os.path.join(cls.pg_bin, "pg_ctl"), "-D", cls.pg_dir, "-m", "immediate", "stop"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()

    def _assert_matches_pg(self, sql: str, *, unordered: bool = False) -> tuple[dict, dict]:
        assert self.pg_client is not None and self.art_pg is not None
        pr = self.pg_client.simple_query(sql)
        ar = self.art_pg.simple_query(sql)
        if pr["sqlstate"] is not None:
            self.assertEqual(
                ar["sqlstate"],
                pr["sqlstate"],
                f"SQLSTATE mismatch for {sql!r}\n  PG:  {pr}\n  ART: {ar}",
            )
        else:
            self.assertIsNone(
                ar["sqlstate"],
                f"ART errored when PG succeeded for {sql!r}\n  PG:  {pr}\n  ART: {ar}",
            )
            prows = sorted(pr["rows"]) if unordered else pr["rows"]
            arows = sorted(ar["rows"]) if unordered else ar["rows"]
            self.assertEqual(
                arows,
                prows,
                f"Row mismatch for {sql!r}\n  PG:  {pr}\n  ART: {ar}",
            )
        return pr, ar

    def test_recursive_cte_col_expr_and_lazy_limit(self) -> None:
        self._assert_matches_pg(
            "WITH RECURSIVE t(n) AS (VALUES (1) UNION ALL SELECT n+1 FROM t WHERE n < 100) SELECT sum(n) FROM t"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE t(n) AS (VALUES (1) UNION ALL SELECT n+1 FROM t) SELECT n FROM t LIMIT 5"
        )
        # Nested WITH inside recursive term (with.sql:269/277 parity)
        self._assert_matches_pg(
            "WITH RECURSIVE q AS ("
            "  SELECT * FROM department"
            "  UNION ALL"
            "  (WITH x AS (SELECT * FROM q) SELECT * FROM x)"
            ") SELECT * FROM q LIMIT 12"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE q AS ("
            "  SELECT * FROM department"
            "  UNION ALL"
            "  (WITH RECURSIVE x AS ("
            "     SELECT * FROM department"
            "     UNION ALL"
            "     (SELECT * FROM q UNION ALL SELECT * FROM x)"
            "   ) SELECT * FROM x)"
            ") SELECT * FROM q LIMIT 16"
        )

    def test_recursive_cte_outer_join_rules(self) -> None:
        # Nullable sides must fail with 42P19
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT a FROM y WHERE a = 1 UNION ALL "
            "SELECT x.n+1 FROM y LEFT JOIN x ON x.n = y.a WHERE n < 3) SELECT * FROM x"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT a FROM y WHERE a = 1 UNION ALL "
            "SELECT x.n+1 FROM x RIGHT JOIN y ON x.n = y.a WHERE n < 3) SELECT * FROM x"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT a FROM y WHERE a = 1 UNION ALL "
            "SELECT x.n+1 FROM x FULL JOIN y ON x.n = y.a WHERE n < 3) SELECT * FROM x"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL "
            "SELECT x.n+1 FROM y LEFT JOIN (SELECT * FROM x) s ON s.n = y.a WHERE x.n < 3) SELECT * FROM x"
        )
        # Preserving sides must succeed and match PG
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT a FROM y WHERE a = 1 UNION ALL "
            "SELECT x.n+1 FROM x LEFT JOIN y ON x.n = y.a WHERE n < 3) SELECT * FROM x",
            unordered=True,
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT a FROM y WHERE a = 1 UNION ALL "
            "SELECT x.n+1 FROM y RIGHT JOIN x ON x.n = y.a WHERE n < 3) SELECT * FROM x",
            unordered=True,
        )

    def test_recursive_cte_mutual_multiple_setop_and_subquery_rules(self) -> None:
        # Mutual recursion -> 0A000
        self._assert_matches_pg(
            "WITH RECURSIVE "
            "x(id) AS (SELECT 1 UNION ALL SELECT id+1 FROM y WHERE id < 5), "
            "y(id) AS (SELECT 1 UNION ALL SELECT id+1 FROM x WHERE id < 5) "
            "SELECT * FROM x"
        )
        # Acyclic multi-CTE -> OK
        self._assert_matches_pg(
            "WITH RECURSIVE "
            "a(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM a WHERE n < 3), "
            "b(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM a WHERE n < 3) "
            "SELECT * FROM b",
            unordered=True,
        )
        # Multiple recursive references -> 42P19
        self._assert_matches_pg(
            "WITH RECURSIVE foo(i) AS (VALUES (1) UNION ALL "
            "(SELECT i+1 FROM foo WHERE i < 10 UNION ALL SELECT i+1 FROM foo WHERE i < 5)) "
            "SELECT * FROM foo"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE foo(i) AS (VALUES (1) UNION ALL SELECT * FROM "
            "(SELECT i+1 FROM foo WHERE i < 10 UNION ALL SELECT i+1 FROM foo WHERE i < 5) AS t) "
            "SELECT * FROM foo"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE foo(i) AS (VALUES (1) UNION ALL "
            "(SELECT i+1 FROM foo WHERE i < 10 INTERSECT SELECT i+1 FROM foo WHERE i < 5)) "
            "SELECT * FROM foo"
        )
        # EXCEPT RHS -> 42P19 mentioning EXCEPT
        _, ar = self._assert_matches_pg(
            "WITH RECURSIVE foo(i) AS (VALUES (1) UNION ALL "
            "(SELECT i+1 FROM foo WHERE i < 10 EXCEPT SELECT i+1 FROM foo WHERE i < 5)) "
            "SELECT * FROM foo"
        )
        self.assertIn("EXCEPT", ar["error_message"])
        # EXCEPT LHS (single ref) -> OK
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL "
            "(SELECT n+1 FROM x WHERE n < 2 EXCEPT SELECT 99)) SELECT * FROM x",
            unordered=True,
        )
        # Subqueries & aggregates -> 42P19
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM x WHERE n IN (SELECT * FROM x)) "
            "SELECT * FROM x"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(id) AS (VALUES (1) UNION ALL SELECT (SELECT * FROM x) FROM x WHERE id < 5) "
            "SELECT * FROM x"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL SELECT count(*) FROM x) SELECT * FROM x"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL SELECT sum(n) FROM x) SELECT * FROM x"
        )
        # ORDER BY / OFFSET / LIMIT on recursive compound query -> 0A000
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM x ORDER BY 1) SELECT * FROM x"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL SELECT n+1 FROM x LIMIT 10 OFFSET 1) SELECT * FROM x"
        )
        # Non-recursive UNION ALL ... ORDER BY inside WITH RECURSIVE -> OK
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 2 UNION ALL SELECT 1 ORDER BY 1) SELECT * FROM x"
        )

    def test_using_group_by_validation(self) -> None:
        # Type-coerced USING (int vs bigint)
        self._assert_matches_pg("SELECT f1 FROM t1 LEFT JOIN t2 USING (f1) GROUP BY f1")
        self._assert_matches_pg("SELECT f1 FROM t1 LEFT JOIN t2 USING (f1) GROUP BY t1.f1")
        self._assert_matches_pg("SELECT t1.f1 FROM t1 LEFT JOIN t2 USING (f1) GROUP BY t1.f1")
        self._assert_matches_pg("SELECT t1.f1 FROM t1 LEFT JOIN t2 USING (f1) GROUP BY f1")
        self._assert_matches_pg("SELECT count(t1.f1) FROM t1 LEFT JOIN t2 USING (f1) GROUP BY f1")
        # Same-type USING: preserving vs nullable sides
        self._assert_matches_pg("SELECT s1.f1 FROM s1 LEFT JOIN s2 USING (f1) GROUP BY f1", unordered=True)
        self._assert_matches_pg("SELECT s2.f1 FROM s1 LEFT JOIN s2 USING (f1) GROUP BY f1")
        self._assert_matches_pg("SELECT s1.f1 FROM s1 RIGHT JOIN s2 USING (f1) GROUP BY f1")
        self._assert_matches_pg("SELECT s2.f1 FROM s1 RIGHT JOIN s2 USING (f1) GROUP BY f1", unordered=True)
        self._assert_matches_pg("SELECT s1.f1 FROM s1 FULL JOIN s2 USING (f1) GROUP BY f1")
        self._assert_matches_pg("SELECT s1.f1 FROM s1 INNER JOIN s2 USING (f1) GROUP BY f1", unordered=True)

    def test_empty_result_set_unresolved_column(self) -> None:
        self._assert_matches_pg("SELECT j1.x FROM j1 JOIN j3 ON (j1.a = j3.x)")
        self._assert_matches_pg("SELECT j1.a FROM j1 WHERE j1.no_such_col = 1")
        self._assert_matches_pg("SELECT j1.a FROM j1 JOIN j3 ON (j1.a = j3.x)")
        # Astra P1 #5: ORDER BY, aggregate arg, FILTER, window PARTITION/ORDER,
        # HAVING, and GROUP BY on empty inputs must report 42703 while output aliases stay valid.
        self._assert_matches_pg("SELECT j1.a FROM j1 ORDER BY j1.bad_col")
        self._assert_matches_pg("SELECT a AS alias_a FROM j1 ORDER BY alias_a")
        self._assert_matches_pg("SELECT count(bad_col) FROM j1")
        self._assert_matches_pg("SELECT count(*) FILTER (WHERE bad_col = 1) FROM j1")
        self._assert_matches_pg("SELECT row_number() OVER (PARTITION BY bad_col) FROM j1")
        self._assert_matches_pg("SELECT row_number() OVER (ORDER BY bad_col) FROM j1")
        self._assert_matches_pg("SELECT count(*) FROM j1 HAVING bad_col > 0")
        self._assert_matches_pg("SELECT count(*) FROM j1 GROUP BY bad_col")
        self._assert_matches_pg("SELECT count(bad_col) FROM j1 GROUP BY a")
        # Astra round-2 P1 #1 & P2 #4: aliases only as bare top-level exprs in GROUP BY/ORDER BY/DISTINCT ON, never in HAVING or nested.
        self._assert_matches_pg("SELECT a AS z FROM j1 ORDER BY z")
        self._assert_matches_pg("SELECT a AS z FROM j1 ORDER BY z + 1")
        self._assert_matches_pg("SELECT a AS z, count(*) FROM j1 GROUP BY z")
        self._assert_matches_pg("SELECT a AS z, count(*) FROM j1 GROUP BY z + 1")
        self._assert_matches_pg("SELECT a AS z, count(*) FROM j1 GROUP BY a HAVING z > 0")
        self._assert_matches_pg("SELECT DISTINCT ON (z) a AS z FROM j1 ORDER BY z")
        self._assert_matches_pg("SELECT DISTINCT ON (z + 1) a AS z FROM j1 ORDER BY z + 1")
        # Astra round-2 P1 #2: populated table filtered to 0 rows by WHERE false still reports 42703.
        self._assert_matches_pg("SELECT missing FROM y WHERE false")
        self._assert_matches_pg("SELECT a FROM y WHERE false ORDER BY missing")
        # Astra round-2 P1 #3: aggregate solely in a recursive arm's ORDER BY -> 42P19.
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL "
            "SELECT * FROM (SELECT n FROM x WHERE n < 2 GROUP BY n ORDER BY count(*)) s) "
            "SELECT * FROM x"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL "
            "SELECT * FROM (SELECT 1 FROM x WHERE n < 2 ORDER BY count(*)) s) "
            "SELECT * FROM x"
        )

    def test_astra_p1_recursive_cte_and_using_refinements(self) -> None:
        # Astra P1 #1: aggregate check is direct query-level self-ref only.
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL "
            "SELECT count(*)::int FROM (SELECT * FROM x WHERE n < 0) s HAVING count(*) > 0) "
            "SELECT * FROM x"
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL "
            "SELECT s.c FROM (SELECT count(*) AS c FROM x) s) SELECT * FROM x"
        )
        # Astra P1 #3: nested WITH RECURSIVE simultaneous sibling scoping.
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL "
            "(WITH RECURSIVE a(n) AS (SELECT * FROM x), x(n) AS (SELECT 2) SELECT * FROM x)) "
            "SELECT * FROM x LIMIT 4",
            unordered=True,
        )
        self._assert_matches_pg(
            "WITH RECURSIVE x(n) AS (SELECT 1 UNION ALL "
            "SELECT n+1 FROM (WITH RECURSIVE a(n) AS (SELECT n FROM x), x(n) AS (SELECT 1) SELECT n FROM x) s "
            "WHERE s.n < 0) SELECT * FROM x"
        )
        # Astra P1 #4: uncoerced USING side stays valid; coerced or nullable side reports 42803.
        assert self.pg_client is not None and self.art_pg is not None
        for ddl in (
            "CREATE TEMP TABLE u_big (k bigint, v integer)",
            "CREATE TEMP TABLE u_int (k integer, v integer)",
            "CREATE TEMP TABLE u_num (k numeric, v integer)",
        ):
            self.assertIsNone(self.pg_client.simple_query(ddl)["sqlstate"])
            self.assertIsNone(self.art_pg.simple_query(ddl)["sqlstate"])
        self._assert_matches_pg("SELECT u_big.k FROM u_big JOIN u_int USING (k) GROUP BY k")
        self._assert_matches_pg("SELECT u_int.k FROM u_big JOIN u_int USING (k) GROUP BY k")
        self._assert_matches_pg("SELECT u_big.k FROM u_big LEFT JOIN u_int USING (k) GROUP BY k")
        self._assert_matches_pg("SELECT u_int.k FROM u_int LEFT JOIN u_big USING (k) GROUP BY k")
        self._assert_matches_pg("SELECT u_big.k FROM u_big RIGHT JOIN u_int USING (k) GROUP BY k")
        self._assert_matches_pg("SELECT u_num.k FROM u_big JOIN u_num USING (k) GROUP BY k")
        self._assert_matches_pg("SELECT u_big.k FROM u_big JOIN u_num USING (k) GROUP BY k")
        # Astra P1 #2: verify :except-all (both sides) and :intersect-all (both sides)
        # directly in %validate-recursive-cte-term (parser currently rejects ALL forms with 0A000).
        lisp_probe = """
(in-package #:asql.exec)
(let* ((ref-x (make-stmt-select :columns (list (make-select-item :expr (make-col-expr :name "n")))
                                :from (make-table-ref :name "x")))
       (lit-99 (make-stmt-select :columns (list (make-select-item :expr (make-lit-expr :value 99))))))
  (flet ((expect-42p19 (op left right substr label)
           (let* ((arm (make-stmt-setop :op op :left left :right right))
                  (body (make-stmt-setop :op :union-all :left lit-99 :right arm)))
             (handler-case
                 (progn (%validate-recursive-cte-term body arm "x")
                        (error "expected 42P19 for ~A" label))
               (sql-runtime-error (c)
                 (unless (and (string= (asql-error-code c) "42P19")
                              (search substr (asql-error-message c)))
                   (error "wrong error for ~A: ~A ~A" label (asql-error-code c) (asql-error-message c))))))))
    (expect-42p19 :except-all ref-x lit-99 "EXCEPT" "except-all-lhs")
    (expect-42p19 :except-all lit-99 ref-x "EXCEPT" "except-all-rhs")
    (expect-42p19 :intersect-all ref-x lit-99 "INTERSECT" "intersect-all-lhs")
    (expect-42p19 :intersect-all lit-99 ref-x "INTERSECT" "intersect-all-rhs"))
  ;; Verify simultaneous sibling scoping in %cte-stmt-refs for nested WITH RECURSIVE.
  (let* ((inner-a (make-cte-def :name "a" :recursive t
                                :query (make-stmt-select :columns (list (make-select-item :expr (make-star-expr)))
                                                         :from (make-table-ref :name "x"))))
         (inner-x (make-cte-def :name "x" :recursive t :query lit-99))
         (nested (make-stmt-with :ctes (list inner-a inner-x)
                                 :query (make-stmt-select :columns (list (make-select-item :expr (make-star-expr)))
                                                          :from (make-table-ref :name "a")))))
    (when (%cte-stmt-refs nested '("x"))
      (error "expected nested WITH RECURSIVE sibling x to shadow outer x")))
  (format t "AST_CHECKS_OK~%"))
"""
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        with tempfile.NamedTemporaryFile("w", suffix=".lisp", dir=self.tmpdir.name, delete=False) as tf:
            tf.write(f'(load "{REPO_ROOT / "load.lisp"}")\n')
            tf.write(lisp_probe)
            probe_path = tf.name
        proc = subprocess.run(
            [DEFAULT_ARTERIAL, "run", probe_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
        self.assertEqual(proc.returncode, 0, f"AST probe failed:\nstdout={proc.stdout}\nstderr={proc.stderr}")
        self.assertIn("AST_CHECKS_OK", proc.stdout)

    def test_sqlite_dialect_recursive_cte_smoke(self) -> None:
        assert self.art_sq is not None
        r = self.art_sq.simple_query(
            "WITH RECURSIVE t(n) AS (VALUES (1) UNION ALL SELECT n+1 FROM t WHERE n < 10) SELECT sum(n) FROM t"
        )
        self.assertIsNone(r["sqlstate"], f"SQLite recursive CTE failed: {r}")
        self.assertEqual(r["rows"], [["55"]])


if __name__ == "__main__":
    unittest.main()
