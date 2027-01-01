#!/usr/bin/env python3
"""Tests for Wave 27 S96: PR #30 LATERAL note, Wave 28 AST/parser scaffolding, and 42601 unlocks."""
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
class TestPgW27S96ParserAst(unittest.TestCase):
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
        cls.pg_tmpdir = tempfile.TemporaryDirectory(prefix="s96_pg_", dir="/fast/tmp")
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
        cls.art_tmpdir = tempfile.TemporaryDirectory(prefix="s96_art_", dir="/fast/tmp")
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

    def test_pr30_lateral_live_pg_behavior(self) -> None:
        with self._pair() as (pg_c, art_c):
            # In live PG 17.12, LATERAL is a reserved keyword:
            # unquoted `CREATE TABLE lateral` is 42601 and `FROM lateral t(x)` is
            # parsed as LATERAL + function call t(x) -> 42703 column "x" does not exist.
            r_unquoted_ddl = pg_c.simple_query("CREATE TABLE lateral (a int)")
            self.assertEqual(r_unquoted_ddl["sqlstate"], "42601", r_unquoted_ddl)
            r_unquoted_sel = pg_c.simple_query("SELECT * FROM lateral t(x)")
            self.assertEqual(r_unquoted_sel["sqlstate"], "42703", r_unquoted_sel)

            # Quoted "lateral" IS a normal table literally named lateral with alias t(x).
            for sql in (
                'CREATE TABLE "lateral" (a int)',
                'INSERT INTO "lateral" VALUES (42)',
                'SELECT * FROM "lateral" t(x)',
            ):
                pg_r = pg_c.simple_query(sql)
                art_r = art_c.simple_query(sql)
                self.assertEqual(art_r["sqlstate"], pg_r["sqlstate"], (sql, pg_r, art_r))
                if pg_r["sqlstate"] is None:
                    self.assertEqual(art_r["columns"], pg_r["columns"])
                    self.assertEqual(art_r["rows"], pg_r["rows"])

            # Schema-qualified LATERAL TVF returns 0A000 instead of 42601.
            r_schema_lat = art_c.simple_query(
                "SELECT * FROM lateral pg_catalog.generate_series(1, 2) t(x)"
            )
            self.assertEqual(r_schema_lat["sqlstate"], "0A000", r_schema_lat)

    def test_wave28_ast_scaffolding_and_standalone_helpers(self) -> None:
        lisp = r"""
(let ((asql.sql:*pg-enable-next-ast* t))
  ;; 1. @@ and @? (jsonpath_match / jsonpath_exists) from wave26.json
  (let* ((st1 (asql.sql:parse-sql "SELECT count(*) FROM testjsonb WHERE j @@ '$.wait == null'"))
         (w1 (asql.sql:stmt-select-where st1)))
    (assert (asql.sql:binary-expr-p w1))
    (assert (eq (asql.sql:binary-expr-op w1) :jsonpath-match))
    (assert (equal (asql.sql:col-expr-name (asql.sql:binary-expr-left w1)) "j"))
    (assert (equal (asql.sql:lit-expr-value (asql.sql:binary-expr-right w1)) "$.wait == null")))
  (let* ((st2 (asql.sql:parse-sql "SELECT count(*) FROM testjsonb WHERE j @? '$ ? (@.array[*] == \"bar\")'"))
         (w2 (asql.sql:stmt-select-where st2)))
    (assert (asql.sql:binary-expr-p w2))
    (assert (eq (asql.sql:binary-expr-op w2) :jsonpath-exists)))

  ;; 2. LATERAL subquery and LATERAL TVFs from wave26.json
  (let* ((st3 (asql.sql:parse-sql
               "select s1, s2, sm from generate_series(1, 3) s1, lateral (select s2, sum(s1 + s2) sm from generate_series(1, 3) s2 group by s2) ss order by 1, 2"))
         (j3 (asql.sql:stmt-select-from st3))
         (rhs3 (asql.sql:join-ref-right j3)))
    (assert (asql.sql:subquery-ref-p rhs3))
    (assert (eq (asql.sql:subquery-ref-lateral rhs3) t))
    (assert (equal (asql.sql:subquery-ref-alias rhs3) "ss")))
  (let* ((st4 (asql.sql:parse-sql "select f1,g from int4_tbl a right join lateral generate_series(0, a.f1) g on true"))
         (j4 (asql.sql:stmt-select-from st4))
         (rhs4 (asql.sql:join-ref-right j4)))
    (assert (asql.sql:tvf-ref-p rhs4))
    (assert (equal (asql.sql:tvf-ref-name rhs4) "generate_series"))
    (assert (eq (asql.sql:tvf-ref-lateral rhs4) t))
    (assert (equal (asql.sql:tvf-ref-alias rhs4) "g")))
  (let* ((st4b (asql.sql:parse-sql "select * from lateral pg_catalog.generate_series(1, 2) t(x)"))
         (ref4b (asql.sql:stmt-select-from st4b)))
    (assert (asql.sql:tvf-ref-p ref4b))
    (assert (equal (asql.sql:tvf-ref-schema ref4b) "pg_catalog"))
    (assert (equal (asql.sql:tvf-ref-name ref4b) "generate_series"))
    (assert (equal (asql.sql:tvf-ref-col-aliases ref4b) '("x")))
    (assert (eq (asql.sql:tvf-ref-lateral ref4b) t)))

  ;; 3. TVFs: json(b)_populate_record(set), json(b)_to_record(set), string_to_table, unnest, WITH ORDINALITY
  (let* ((st5 (asql.sql:parse-sql "SELECT * FROM jsonb_populate_record(NULL::jbpop,'{\"a\":\"blurfl\",\"x\":43.2}') q"))
         (r5 (asql.sql:stmt-select-from st5)))
    (assert (asql.sql:tvf-ref-p r5))
    (assert (equal (asql.sql:tvf-ref-name r5) "jsonb_populate_record"))
    (assert (= (length (asql.sql:tvf-ref-args r5)) 2))
    (assert (equal (asql.sql:tvf-ref-alias r5) "q"))
    (assert (null (asql.sql:tvf-ref-col-aliases r5)))
    (assert (null (asql.sql:tvf-ref-lateral r5))))
  (let* ((st6 (asql.sql:parse-sql "select * from json_to_record('{\"a\":1,\"b\":\"foo\"}') as x(a int, b text, d text)"))
         (r6 (asql.sql:stmt-select-from st6)))
    (assert (asql.sql:tvf-ref-p r6))
    (assert (equal (asql.sql:tvf-ref-name r6) "json_to_record"))
    (assert (equal (asql.sql:tvf-ref-alias r6) "x"))
    (assert (equal (asql.sql:tvf-ref-col-aliases r6) '("a" "b" "d")))
    (assert (equal (asql.sql:tvf-ref-col-types r6) '("INTEGER" "TEXT" "TEXT"))))
  (let* ((st6b (asql.sql:parse-sql "select * from jsonb_to_recordset('[{\"a\":1}]') as (a int, c boolean)"))
         (r6b (asql.sql:stmt-select-from st6b)))
    (assert (asql.sql:tvf-ref-p r6b))
    (assert (null (asql.sql:tvf-ref-alias r6b)))
    (assert (equal (asql.sql:tvf-ref-col-aliases r6b) '("a" "c")))
    (assert (equal (asql.sql:tvf-ref-col-types r6b) '("INTEGER" "BOOLEAN"))))
  (let* ((st7 (asql.sql:parse-sql "select v from string_to_table('1|2|3', '|') WITH ORDINALITY g(v, ord)"))
         (r7 (asql.sql:stmt-select-from st7)))
    (assert (asql.sql:tvf-ref-p r7))
    (assert (eq (asql.sql:tvf-ref-ordinality r7) t))
    (assert (equal (asql.sql:tvf-ref-alias r7) "g"))
    (assert (equal (asql.sql:tvf-ref-col-aliases r7) '("v" "ord")))
    (assert (null (asql.sql:tvf-ref-col-types r7))))

  ;; 4. ALTER TABLE ADD CONSTRAINT variants from wave26.json
  (let ((st8 (asql.sql:parse-sql "ALTER TABLE unique_tbl ADD CONSTRAINT unique_tbl_i_key UNIQUE (i) DEFERRABLE INITIALLY DEFERRED")))
    (assert (asql.sql:stmt-alter-add-constraint-p st8))
    (assert (asql.sql:stmt-node-p st8))
    (assert (equal (asql.sql:stmt-alter-add-constraint-table st8) "unique_tbl"))
    (assert (equal (asql.sql:stmt-alter-add-constraint-cname st8) "unique_tbl_i_key"))
    (assert (eq (asql.sql:stmt-alter-add-constraint-kind st8) :unique))
    (assert (equal (asql.sql:stmt-alter-add-constraint-columns st8) '("i")))
    (assert (eq (asql.sql:stmt-alter-add-constraint-deferrable st8) t))
    (assert (eq (asql.sql:stmt-alter-add-constraint-initially-deferred st8) t)))
  (let ((st9 (asql.sql:parse-sql "ALTER TABLE ONLY fk_partitioned_fk ADD FOREIGN KEY (a, b) REFERENCES fk_notpartitioned_pk NOT VALID")))
    (assert (asql.sql:stmt-alter-add-constraint-p st9))
    (assert (eq (asql.sql:stmt-alter-add-constraint-kind st9) :foreign-key))
    (assert (equal (asql.sql:stmt-alter-add-constraint-columns st9) '("a" "b")))
    (assert (eq (asql.sql:stmt-alter-add-constraint-not-valid st9) t))
    (assert (equal (asql.sql:fk-def-parent (asql.sql:stmt-alter-add-constraint-fk-def st9)) "fk_notpartitioned_pk")))
  (let ((st10 (asql.sql:parse-sql "ALTER TABLE pkpart ADD PRIMARY KEY (a)")))
    (assert (eq (asql.sql:stmt-alter-add-constraint-kind st10) :primary-key))
    (assert (equal (asql.sql:stmt-alter-add-constraint-columns st10) '("a"))))
  (let ((st11 (asql.sql:parse-sql "ALTER TABLE t ADD CONSTRAINT chk_pos CHECK (a > 0) NO INHERIT NOT VALID")))
    (assert (eq (asql.sql:stmt-alter-add-constraint-kind st11) :check))
    (assert (equal (asql.sql:stmt-alter-add-constraint-cname st11) "chk_pos"))
    (assert (asql.sql:binary-expr-p (asql.sql:stmt-alter-add-constraint-check-expr st11)))
    (assert (eq (asql.sql:stmt-alter-add-constraint-not-valid st11) t)))

  ;; 5. DROP TABLE multi-table & CASCADE/RESTRICT
  (let ((st12 (asql.sql:parse-sql "DROP TABLE IF EXISTS pktable1, pktable2, fktable2 CASCADE")))
    (assert (asql.sql:stmt-drop-table-p st12))
    (assert (equal (asql.sql:stmt-drop-table-name st12) "pktable1"))
    (assert (equal (asql.sql:stmt-drop-table-extra-names st12) '("pktable2" "fktable2")))
    (assert (eq (asql.sql:stmt-drop-table-if-exists st12) t))
    (assert (eq (asql.sql:stmt-drop-table-cascade st12) t)))
  (let ((st12b (asql.sql:parse-sql "DROP TABLE t1, t2 RESTRICT")))
    (assert (equal (asql.sql:stmt-drop-table-name st12b) "t1"))
    (assert (equal (asql.sql:stmt-drop-table-extra-names st12b) '("t2")))
    (assert (null (asql.sql:stmt-drop-table-cascade st12b))))

  ;; 6. Array slice AST (omitted vs NULL vs mixed index+slice)
  (let* ((st13 (asql.sql:parse-sql "SELECT a[1:3], a[:3], a[NULL:1], ('{{1,2},{3,4}}'::int[])[1:2][2] FROM arrtest"))
         (cols13 (asql.sql:stmt-select-columns st13))
         (e0 (asql.sql:select-item-expr (nth 0 cols13)))
         (e1 (asql.sql:select-item-expr (nth 1 cols13)))
         (e2 (asql.sql:select-item-expr (nth 2 cols13)))
         (e3 (asql.sql:select-item-expr (nth 3 cols13))))
    (assert (equal (asql.sql:func-expr-name e0) "__asql_pg_array_slice"))
    (assert (equal (asql.sql:func-expr-name (second (asql.sql:func-expr-args e0))) "__asql_pg_slice_range"))
    (let ((omitted (first (asql.sql:func-expr-args (second (asql.sql:func-expr-args e1)))))
          (null-lo (first (asql.sql:func-expr-args (second (asql.sql:func-expr-args e2))))))
      (assert (eq (asql.sql:lit-expr-value omitted) :__asql_omitted__))
      (assert (eq (asql.sql:lit-expr-value null-lo) :null)))
    (assert (equal (asql.sql:func-expr-name (third (asql.sql:func-expr-args e3))) "__asql_pg_slice_index")))

  ;; 7. Data-modifying WITH (including nested WITH in CTE)
  (let* ((st14 (asql.sql:parse-sql "WITH t AS ( INSERT INTO y VALUES (11) RETURNING * ) SELECT * FROM t"))
         (cte14 (first (asql.sql:stmt-with-ctes st14))))
    (assert (asql.sql:stmt-with-p st14))
    (assert (asql.sql:stmt-insert-p (asql.sql:cte-def-query cte14))))
  (let* ((st15 (asql.sql:parse-sql "WITH t1 AS ( DELETE FROM y WHERE a <= 10 RETURNING * ) INSERT INTO y SELECT -a FROM t1 RETURNING *"))
         (cte15 (first (asql.sql:stmt-insert-ctes st15))))
    (assert (asql.sql:stmt-insert-p st15))
    (assert (asql.sql:stmt-delete-p (asql.sql:cte-def-query cte15))))
  (let* ((st16 (asql.sql:parse-sql "WITH RECURSIVE x(n) AS ( WITH sub_cte AS (SELECT * FROM x) DELETE FROM graph RETURNING f) SELECT * FROM x"))
         (cte16 (first (asql.sql:stmt-with-ctes st16))))
    (assert (asql.sql:stmt-delete-p (asql.sql:cte-def-query cte16))))

  ;; 8. Direct standalone calls to exported parse-pg-* helpers
  (asql.sql::with-tokens ("json_to_record('{\"a\":1}') AS x(a int)")
    (asql.sql::next-tok)
    (let ((r (asql.sql:parse-pg-tvf-ref "json_to_record" nil nil)))
      (assert (asql.sql:tvf-ref-p r))
      (assert (equal (asql.sql:tvf-ref-col-types r) '("INTEGER")))))
  (asql.sql::with-tokens ("LATERAL (SELECT 1) s(x)")
    (let ((r (asql.sql:parse-pg-lateral-ref)))
      (assert (asql.sql:subquery-ref-p r))
      (assert (eq (asql.sql:subquery-ref-lateral r) t))))
  (asql.sql::with-tokens ("CONSTRAINT c1 UNIQUE (a)")
    (let ((r (asql.sql:parse-pg-alter-add-constraint "tbl")))
      (assert (asql.sql:stmt-alter-add-constraint-p r))
      (assert (equal (asql.sql:stmt-alter-add-constraint-cname r) "c1"))))
  (asql.sql::with-tokens ("t2, t3 CASCADE")
    (let ((r (asql.sql:parse-pg-drop-table-multi "t1" t)))
      (assert (equal (asql.sql:stmt-drop-table-extra-names r) '("t2" "t3")))
      (assert (eq (asql.sql:stmt-drop-table-cascade r) t))))
  (let ((sl (asql.sql:parse-pg-array-slice-expr
             (asql.sql:make-col-expr :name "a")
             (list (list t nil (asql.sql:make-lit-expr :value 3))))))
    (assert (equal (asql.sql:func-expr-name sl) "__asql_pg_array_slice")))
  (asql.sql::with-tokens ("@@ '$.a == 1'")
    (let ((jp (asql.sql:parse-pg-jsonpath-op
               (asql.sql:make-col-expr :name "j") :jsonb-path-match 40)))
      (assert (eq (asql.sql:binary-expr-op jp) :jsonpath-match))))

  (princ "WAVE28_AST_OK")
  (terpri))
"""
        r = _run_lisp(lisp, dialect="pg")
        self.assertEqual(r.returncode, 0, r.stderr + r.stdout)
        self.assertIn("WAVE28_AST_OK", r.stdout)

    def test_wave28_default_0a000_safety_and_42601_unlocks(self) -> None:
        # Valid PG parity for unlocked 42601s
        self._assert_pg_parity(
            [
                # Transactions: END, START TRANSACTION, DEFERRABLE, SET SESSION CHARACTERISTICS
                "BEGIN",
                "CREATE TABLE s96_tx (a int)",
                "INSERT INTO s96_tx VALUES (1)",
                "END",
                "SELECT a FROM s96_tx",
                "SET SESSION CHARACTERISTICS AS TRANSACTION READ ONLY",
                "INSERT INTO s96_tx VALUES (2)",
                "START TRANSACTION READ WRITE",
                "INSERT INTO s96_tx VALUES (3)",
                "COMMIT",
                "SET SESSION CHARACTERISTICS AS TRANSACTION READ WRITE",
                "START TRANSACTION ISOLATION LEVEL REPEATABLE READ, READ WRITE, DEFERRABLE",
                "INSERT INTO s96_tx VALUES (4)",
                "COMMIT",
                "SELECT a FROM s96_tx ORDER BY a",
                # Strings: newline string continuation, valid/invalid /* comment */ continuation, U&'...' / U&"..."
                "SELECT 'first line'\n' - next line'\n\t' - third line' AS \"three lines to one\"",
                "SELECT 'first line'\n' - next'\n/* bad */\n' - third' AS bad",
                "SELECT 'a' 'b'",
                "SELECT U&'d\\0061t\\+000061' AS U&\"d\\0061t\\+000061\"",
                "SELECT U&'d!0061t\\+000061' UESCAPE '!' AS U&\"d*0061t\\+000061\" UESCAPE '*'",
                "SELECT U&'a\\\\b' AS \"a\\b\"",
                "SELECT U&' \\' UESCAPE '!' AS \"tricky\"",
                "SELECT 'tricky' AS U&\"\\\" UESCAPE '!'",
                "SELECT U&'wrong: \\061'",
                "SELECT U&'wrong: +0061' UESCAPE +",
                "SELECT U&'wrong: +0061' UESCAPE '+'",
                "SELECT U&'wrong: \\db99'",
                "SELECT U&'wrong: \\+2FFFFF'",
                # Subselect: parenthesized subquery in setop + arithmetic with subquery
                "SELECT ((SELECT 2) UNION SELECT 2)",
                "SELECT (((SELECT 2)) UNION SELECT 2)",
                "SELECT ((SELECT 1) + 1)",
                # Float8 prefix sqrt/cbrt
                "SELECT |/ float8 '64' AS eight",
                # Join with nested zero-column subquery
                "select * from (values (1),(2)) v(x) left join (select q from (select 7 as q from (select where false) ss1) ss2 left join (select 8 as z) ss3 on true) ss4 on true",
            ]
        )

        # ||/ prefix cbrt parses and evaluates cleanly to ~3.0
        with self._pair() as (pg_c, art_c):
            sql_cbrt = "SELECT ||/ float8 '27' AS three"
            pg_r = pg_c.simple_query(sql_cbrt)
            art_r = art_c.simple_query(sql_cbrt)
            self.assertIsNone(pg_r["sqlstate"], pg_r)
            self.assertIsNone(art_r["sqlstate"], art_r)
            self.assertEqual(art_r["columns"], pg_r["columns"])
            self.assertAlmostEqual(float(art_r["rows"][0][0]), float(pg_r["rows"][0][0]), places=12)

        # Default *pg-enable-next-ast* = NIL keeps Wave 28 clusters at 0A000,
        # and new 42601 -> 0A000 unlocks return 0A000 cleanly.
        with self._pair() as (_pg_c, art_c):
            for sql in (
                "SELECT '{}'::jsonb @@ '$.a == 1'",
                "SELECT '{}'::jsonb @? '$.a'",
                "SELECT * FROM lateral (SELECT 1) s",
                "SELECT * FROM jsonb_populate_record(NULL::jbpop, '{}') q",
                "ALTER TABLE s96_tx ADD CONSTRAINT pk PRIMARY KEY (a)",
                "DROP TABLE s96_tx, s96_tx2",
                "SELECT (ARRAY[1,2,3])[1:2]",
                "WITH t AS (INSERT INTO s96_tx VALUES (9) RETURNING *) SELECT * FROM t",
                "COMMIT AND CHAIN",
                "ROLLBACK AND CHAIN",
                "DECLARE c1 SCROLL CURSOR FOR SELECT 1",
                "VACUUM (ANALYZE) s96_tx",
                "SELECT FROM generate_series(1, 2) UNION SELECT FROM generate_series(1, 2)",
                "SELECT array_agg(a ORDER BY a USING <) FROM s96_tx",
                "SELECT c2[2].f2 FROM comptable",
                "BEGIN; SET TRANSACTION SNAPSHOT '00000001-00000001-1'; ROLLBACK",
            ):
                if ";" in sql:
                    for part in sql.split(";"):
                        r = art_c.simple_query(part)
                        if "SNAPSHOT" in part:
                            self.assertEqual(r["sqlstate"], "0A000", (part, r))
                else:
                    r = art_c.simple_query(sql)
                    self.assertEqual(r["sqlstate"], "0A000", (sql, r))

            # JSONB slice still raises 42804
            r_jb = art_c.simple_query("SELECT ('[1,2,3]'::jsonb)[1:2]")
            self.assertEqual(r_jb["sqlstate"], "42804", r_jb)

    def test_sqlite_dialect_preserved(self) -> None:
        with self._sq() as sc:
            for sql in (
                "END",
                "START TRANSACTION READ WRITE",
                "SELECT |/ 64",
                "SELECT ||/ 27",
                "SELECT U&'d\\0061t'",
                "SELECT FROM sqlite_master",
                "DECLARE c CURSOR FOR SELECT 1",
            ):
                r = sc.simple_query(sql)
                self.assertEqual(r["sqlstate"], "42601", (sql, r))


if __name__ == "__main__":
    unittest.main()
