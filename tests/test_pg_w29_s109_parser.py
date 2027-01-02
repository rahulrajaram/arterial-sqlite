#!/usr/bin/env python3
"""Parity and AST tests for Wave 29 S109:
1. UPDATE ... SET j['k'] = v JSONB subscript assignment rewrite (incl. nested paths & S5_06),
   keeping non-string/array subscripts at explicit 0A000.
2. Non-LATERAL generate_series(...) WITH ORDINALITY routed via parse-pg-tvf-ref.
3. Preserve schema. prefix on non-pg_catalog casts (NULL::pg_temp.t).
"""
from __future__ import annotations

from contextlib import contextmanager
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


def _start_sqlite_server(db_path: str) -> tuple[subprocess.Popen[bytes], int]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_MODE"] = "server"
    env["ASQL_DIALECT"] = "sqlite"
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
    assert proc.stdout is not None
    try:
        while True:
            raw = proc.stdout.readline()
            if not raw:
                err = proc.stderr.read().decode("utf-8", "replace") if proc.stderr else ""
                raise RuntimeError(f"sqlite server exited early: {err}")
            text = raw.decode("utf-8", "replace").strip()
            if text.startswith("READY "):
                return proc, int(text.split()[1])
    except BaseException:
        _stop_server(proc)
        raise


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


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL)
    and pathlib.Path(DEFAULT_ARTERIAL).is_file()
    and os.path.isdir(DEFAULT_PG_BIN),
    "arterial binary or PostgreSQL 17 binaries unavailable",
)
class TestPgW29S109Parser(unittest.TestCase):
    pg_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    art_tmpdir: tempfile.TemporaryDirectory[str] | None = None
    pg_env: dict[str, str] = {}
    pg_port: int = 0
    art_pg_proc: subprocess.Popen[bytes] | None = None
    art_pg_port: int = 0
    art_sq_proc: subprocess.Popen[bytes] | None = None
    art_sq_port: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s109_pg_", dir="/fast/tmp")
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
        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s109_art_", dir="/fast/tmp")
        cls.art_pg_proc, cls.art_pg_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, os.path.join(cls.art_tmpdir.name, "art_pg.db")
        )
        cls.art_sq_proc, cls.art_sq_port = _start_sqlite_server(
            os.path.join(cls.art_tmpdir.name, "art_sq.db")
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.art_pg_proc is not None:
            _stop_server(cls.art_pg_proc)
        if cls.art_sq_proc is not None:
            _stop_server(cls.art_sq_proc)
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

    @contextmanager
    def _pair(self):
        pg_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        art_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_pg_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield pg_c, art_c
        finally:
            pg_c.close()
            art_c.close()

    @contextmanager
    def _sq(self):
        c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self.art_sq_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            yield c
        finally:
            c.close()

    def _assert_pg_parity(self, queries: list[str]) -> None:
        with self._pair() as (pg_c, art_c):
            for sql in queries:
                pg_r = pg_c.simple_query(sql)
                art_r = art_c.simple_query(sql)
                self.assertEqual(
                    art_r["sqlstate"],
                    pg_r["sqlstate"],
                    f"sqlstate mismatch for {sql!r}: pg={pg_r} art={art_r}",
                )
                if pg_r["sqlstate"] is None:
                    self.assertEqual(
                        art_r["columns"],
                        pg_r["columns"],
                        f"columns mismatch for {sql!r}: pg={pg_r} art={art_r}",
                    )
                    self.assertEqual(
                        art_r["rows"],
                        pg_r["rows"],
                        f"rows mismatch for {sql!r}: pg={pg_r} art={art_r}",
                    )

    def test_load_zero_warnings(self) -> None:
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        r = subprocess.run(
            [DEFAULT_ARTERIAL, "eval", "-p", f'(load "{REPO_ROOT / "load.lisp"}")'],
            env=env,
            text=True,
            capture_output=True,
            timeout=30,
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        combined = r.stdout + r.stderr
        self.assertNotIn("warning", combined.lower(), f"unexpected load.lisp warning: {combined}")

    def test_parser_ast_subscripts_tvf_and_schema_casts(self) -> None:
        lisp = r"""
(progn
  ;; 1. JSONB subscript assignment rewrite
  (let* ((st (asql.sql:parse-sql "UPDATE inv SET meta['status'] = '\"adjusted\"'::jsonb"))
         (pair (first (asql.sql:stmt-update-sets st)))
         (rhs (cdr pair)))
    (assert (string= (car pair) "meta"))
    (assert (asql.sql:func-expr-p rhs))
    (assert (string= (asql.sql:func-expr-name rhs) "jsonb_set_lax")))

  ;; Chained subscript assignments to the same column collapse into one nested AST
  (let* ((st2 (asql.sql:parse-sql "UPDATE t SET j['a'] = '1', j['b'] = '2'"))
         (sets2 (asql.sql:stmt-update-sets st2)))
    (assert (= (length sets2) 1))
    (assert (string= (caar sets2) "j"))
    (assert (asql.sql:func-expr-p (cdar sets2)))
    (assert (string= (asql.sql:func-expr-name (cdar sets2)) "jsonb_set_lax")))

  ;; Non-string integer array subscript stays 0A000
  (let ((got-0a000 nil))
    (handler-case (asql.sql:parse-sql "UPDATE t SET arr[2] = 99")
      (asql.util:sql-unsupported-error (c)
        (when (string= (asql.util:asql-error-code c) "0A000")
          (setq got-0a000 t))))
    (assert got-0a000))

  ;; Slice subscript in UPDATE: string slice -> 42804, array slice -> 0A000
  (let ((got-42804 nil) (got-slice-0a000 nil))
    (handler-case (asql.sql:parse-sql "UPDATE t SET j['a':'b'] = '1'")
      (asql.util:sql-runtime-error (c)
        (when (string= (asql.util:asql-error-code c) "42804")
          (setq got-42804 t))))
    (handler-case (asql.sql:parse-sql "UPDATE t SET arr[1:2] = ARRAY[1,2]")
      (asql.util:sql-unsupported-error (c)
        (when (string= (asql.util:asql-error-code c) "0A000")
          (setq got-slice-0a000 t))))
    (assert got-42804)
    (assert got-slice-0a000))

  ;; Mixing plain + subscripted assignment on the same column raises 42601
  (dolist (sql '("UPDATE t SET j = '{}', j['k'] = '1'"
                 "UPDATE t SET j['k'] = '1', j = '{}'"))
    (let ((got-42601 nil))
      (handler-case (asql.sql:parse-sql sql)
        (asql.util:sql-runtime-error (c)
          (when (string= (asql.util:asql-error-code c) "42601")
            (setq got-42601 t))))
      (assert got-42601)))

  ;; 2. Non-LATERAL generate_series(...) WITH ORDINALITY routes through parse-pg-tvf-ref
  (let* ((st-gs (asql.sql:parse-sql "SELECT * FROM generate_series(10, 14, 2) WITH ORDINALITY AS g(v, ord)"))
         (ref (asql.sql:stmt-select-from st-gs)))
    (assert (asql.sql:tvf-ref-p ref))
    (assert (equal (asql.sql:tvf-ref-name ref) "generate_series"))
    (assert (eq (asql.sql:tvf-ref-ordinality ref) t))
    (assert (null (asql.sql:tvf-ref-lateral ref)))
    (assert (equal (asql.sql:tvf-ref-alias ref) "g"))
    (assert (equal (asql.sql:tvf-ref-col-aliases ref) '("v" "ord"))))

  ;; 3. Preserve non-pg_catalog schema prefix on casts while stripping pg_catalog.
  (dolist (pair '(("NULL::pg_temp.t" . "pg_temp.T")
                  ("NULL::public.t" . "public.T")
                  ("CAST(NULL AS pg_temp.s65_tmp_el[])" . "pg_temp.S65_TMP_EL[]")
                  ("1::pg_catalog.int4" . "INT4")
                  ("'{12.34}'::NUMERIC(5,2)[]" . "NUMERIC(5,2)[]")))
    (let* ((st (asql.sql:parse-sql (format nil "SELECT ~A" (car pair))))
           (ex (asql.sql:select-item-expr (first (asql.sql:stmt-select-columns st)))))
      (assert (asql.sql:cast-expr-p ex))
      (assert (string= (asql.sql:cast-expr-type ex) (cdr pair)))))

  (princ "S109_AST_OK")
  (terpri))
"""
        r = _run_lisp(lisp, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("S109_AST_OK", r.stdout)

    def test_update_jsonb_subscript_parity_and_s5_06(self) -> None:
        self._assert_pg_parity(
            [
                "CREATE TEMP TABLE s109_j (id INT PRIMARY KEY, j JSONB)",
                "INSERT INTO s109_j VALUES (1, '{}'), (2, NULL), (3, '{\"a\": 1}'), (4, '{\"a\": {\"x\": 9}}')",
                # (a) missing key creates it
                "UPDATE s109_j SET j['k'] = '1' WHERE id = 1 RETURNING id, j",
                # (b) NULL column creates {"k": 1}
                "UPDATE s109_j SET j['k'] = '1' WHERE id = 2 RETURNING id, j",
                # (c) nested path creates missing intermediate objects and preserves existing siblings
                "UPDATE s109_j SET j['x']['y'] = '2' WHERE id = 1 RETURNING id, j",
                "UPDATE s109_j SET j['a']['b'] = '2' WHERE id = 4 RETURNING id, j",
                "UPDATE s109_j SET j['deep'][0]['b'][0]['c'] = '1' WHERE id = 2 RETURNING id, j",
                # scalar intermediate raises 22023
                "UPDATE s109_j SET j['a']['y'] = '2' WHERE id = 3 RETURNING id, j",
                # NULL RHS sets JSON null
                "UPDATE s109_j SET j['another_key'] = NULL WHERE id = 1 RETURNING id, j",
                # multiple subscript assignments to same column in one UPDATE
                "UPDATE s109_j SET j['m1'] = '10', j['m2'] = '\"hi\"'::jsonb WHERE id = 1 RETURNING id, j",
                "UPDATE s109_j SET j['m1'] = '20', j['m1'] = '30' WHERE id = 1 RETURNING id, j",
                # mixing plain and subscripted assignment to same column -> 42601
                "UPDATE s109_j SET j = '{}', j['k'] = '1' WHERE id = 1",
                "UPDATE s109_j SET j['k'] = '1', j = '{}' WHERE id = 1",
                # S5_06 exact UPDATE ... FROM ... RETURNING pattern
                "CREATE TEMP TABLE s109_inv (id INT PRIMARY KEY, sku TEXT UNIQUE, qty INT NOT NULL, meta JSONB DEFAULT '{}')",
                "CREATE TEMP TABLE s109_audit (action TEXT, sku TEXT, delta INT)",
                "INSERT INTO s109_inv VALUES (1, 'A', 10, '{\"loc\":\"ny\",\"tags\":[\"x\"]}'), (2, 'B', 5, '{\"loc\":\"sf\"}')",
                "INSERT INTO s109_audit VALUES ('ship', 'A', -3)",
                (
                    "UPDATE s109_inv SET qty = s109_inv.qty + a.delta, meta['status'] = '\"adjusted\"'::jsonb "
                    "FROM s109_audit a WHERE s109_inv.sku = a.sku "
                    "RETURNING s109_inv.id, s109_inv.qty, s109_inv.meta"
                ),
                # UPSERT DO UPDATE with subscripted column target
                (
                    "INSERT INTO s109_inv VALUES (1, 'A', 1, '{}') "
                    "ON CONFLICT (id) DO UPDATE SET meta['status'] = '\"reconciled\"'::jsonb "
                    "RETURNING id, meta"
                ),
            ]
        )

        # (d) Integer array subscripting stays at explicit 0A000 in arterial
        with self._pair() as (_pg_c, art_c):
            r_arr_ddl = art_c.simple_query("CREATE TEMP TABLE s109_arr (id INT, arr INT[])")
            self.assertIsNone(r_arr_ddl["sqlstate"], r_arr_ddl)
            r_arr_ins = art_c.simple_query("INSERT INTO s109_arr VALUES (1, '{10,20,30}')")
            self.assertIsNone(r_arr_ins["sqlstate"], r_arr_ins)
            r_arr_upd = art_c.simple_query("UPDATE s109_arr SET arr[2] = 99 WHERE id = 1")
            self.assertEqual(r_arr_upd["sqlstate"], "0A000", r_arr_upd)
            r_arr_chk = art_c.simple_query("SELECT arr FROM s109_arr WHERE id = 1")
            self.assertEqual(r_arr_chk["rows"], [["{10,20,30}"]])

    def test_generate_series_with_ordinality_and_pg_temp_cast_parity(self) -> None:
        self._assert_pg_parity(
            [
                # Objective 2: non-LATERAL generate_series(...) WITH ORDINALITY
                "SELECT * FROM generate_series(10, 14, 2) WITH ORDINALITY AS g(v, ord)",
                "SELECT * FROM pg_catalog.generate_series(1, 3) WITH ORDINALITY AS g(v, ord)",
                "SELECT * FROM generate_series(5, 1, -2) WITH ORDINALITY AS g(v, ord)",
                "SELECT * FROM generate_series(5, 1) WITH ORDINALITY AS g(v, ord)",
                # Existing non-ordinality generate_series remains intact
                "SELECT * FROM generate_series(1, 3) AS g",
                "SELECT g.g FROM generate_series(1, 3) AS g",
                # Objective 3: NULL::pg_temp.t resolves strictly against pg_temp
                "CREATE TABLE s109_t (id INT, perm_col TEXT)",
                "CREATE TEMP TABLE s109_t (id INT, tmp_col TEXT)",
                (
                    "SELECT id, tmp_col FROM jsonb_populate_record("
                    "NULL::pg_temp.s109_t, "
                    "'{\"id\":7,\"tmp_col\":\"from_tmp\",\"perm_col\":\"ignored\"}')"
                ),
                (
                    "SELECT id, perm_col FROM jsonb_populate_record("
                    "NULL::public.s109_t, "
                    "'{\"id\":8,\"tmp_col\":\"ignored\",\"perm_col\":\"from_perm\"}')"
                ),
                # pg_temp.perm_only must NOT fall back to permanent table perm_only
                "CREATE TABLE s109_perm_only (id INT, name TEXT)",
                "SELECT * FROM jsonb_populate_record(NULL::pg_temp.s109_perm_only, '{\"id\":1,\"name\":\"x\"}')",
            ]
        )

    def test_sqlite_dialect_preserved(self) -> None:
        r = _run_lisp(
            r"""
(progn
  (let ((e (asql.sql:parse-expr-string "CAST('3.5' AS NUMERIC(5,2))")))
    (assert (asql.sql:binary-expr-p e))
    (assert (eq (asql.sql:binary-expr-op e) :add)))
  (let ((st (asql.sql:parse-sql "UPDATE t SET a = 1, b = 'x' WHERE id = 2")))
    (assert (asql.sql:stmt-update-p st))
    (assert (= (length (asql.sql:stmt-update-sets st)) 2)))
  (princ "S109_SQLITE_OK")
  (terpri))
""",
            dialect="sqlite",
        )
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("S109_SQLITE_OK", r.stdout)

        with self._sq() as sc:
            self.assertIsNone(sc.simple_query("CREATE TABLE sq_s109 (id INT PRIMARY KEY, v TEXT)")["sqlstate"])
            self.assertIsNone(sc.simple_query("INSERT INTO sq_s109 VALUES (1, 'old')")["sqlstate"])
            self.assertIsNone(sc.simple_query("UPDATE sq_s109 SET v = 'new' WHERE id = 1")["sqlstate"])
            res = sc.simple_query("SELECT id, v FROM sq_s109")
            self.assertIsNone(res["sqlstate"], res)
            self.assertEqual(res["rows"], [["1", "new"]])


if __name__ == "__main__":
    unittest.main()
