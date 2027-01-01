#!/usr/bin/env python3
"""Wave 28 (S101): jsonpath @@ / @?, __asql_pg_array_slice, INTERVAL ORDER BY/comparison,
and TIMESTAMPTZ ISO 'T' formatting in to_json/to_jsonb/json*_build_object."""
from __future__ import annotations

import json
import os
import pathlib
import shutil
import signal
import subprocess
import tempfile
import unittest

from tests.pg_oracle import (
    PG_DEFAULT_DB,
    PG_DEFAULT_HOST,
    PG_DEFAULT_USER,
    PG_SERVER_STOP_TIMEOUT_S,
    PgWireClient,
    _pick_free_port,
    _start_arterial_server,
)

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN") or os.environ.get("ARTERIAL") or "arterial"
PG_BIN = os.environ.get(
    "PG_BIN",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin",
)
PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)


def _start_pg_server(pgdata: str) -> tuple[int, dict[str, str]]:
    env = os.environ.copy()
    if PG_LIB:
        old = env.get("LD_LIBRARY_PATH", "")
        env["LD_LIBRARY_PATH"] = f"{PG_LIB}:{old}" if old else PG_LIB
    subprocess.run(
        [
            os.path.join(PG_BIN, "initdb"),
            "-D",
            pgdata,
            "-U",
            PG_DEFAULT_USER,
            "--auth=trust",
            "-A",
            "trust",
            "--encoding=UTF8",
            "--locale=C",
        ],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    port = _pick_free_port()
    subprocess.run(
        [
            os.path.join(PG_BIN, "pg_ctl"),
            "-D",
            pgdata,
            "-o",
            f"-p {port} -k {pgdata} -h {PG_DEFAULT_HOST}",
            "-l",
            os.path.join(pgdata, "pg.log"),
            "-w",
            "start",
        ],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    return port, env


def _lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def _run_pg_next_ast_batch(
    setup_sqls: list[str], queries: list[str], workdir: str
) -> list[dict[str, object]]:
    """Run SQL queries inside Lisp with `asql.sql:*pg-enable-next-ast*' bound to T."""
    env = os.environ.copy()
    env.pop("ASQL_MODE", None)
    env.pop("ASQL_DIALECT", None)
    env["ASQL_ROOT"] = str(REPO_ROOT)

    setup_forms = "\n".join(f"      (execute-sql db {_lisp_str(s)})" for s in setup_sqls)
    query_list = " ".join(_lisp_str(q) for q in queries)
    script = f"""(load {_lisp_str(str(REPO_ROOT / "load.lisp"))})
(in-package #:asql.exec)
(defun %s101-json-str (s)
  (with-output-to-string (out)
    (%json-write-string s out)))
(let ((*sql-dialect* :postgres)
      (asql.sql:*pg-enable-next-ast* t)
      (db (open-db)))
{setup_forms}
  (dolist (q (list {query_list}))
    (handler-case
        (let ((res (execute-sql db q)))
          (format *standard-output* "OK~C~A~C" #\\Tab (length (exec-result-rows res)) #\\Tab)
          (let ((first-row t))
            (write-char #\\[ *standard-output*)
            (dolist (r (exec-result-rows res))
              (if first-row (setq first-row nil) (write-char #\\, *standard-output*))
              (write-char #\\[ *standard-output*)
              (let ((first-col t))
                (dolist (v (if (vectorp r) (coerce r 'list) r))
                  (if first-col (setq first-col nil) (write-char #\\, *standard-output*))
                  (if (sql-null-p v)
                      (write-string "null" *standard-output*)
                      (write-string (%s101-json-str (sql-to-text v)) *standard-output*))))
              (write-char #\\] *standard-output*))
            (write-char #\\] *standard-output*))
          (terpri *standard-output*))
      (asql-error (e)
        (format *standard-output* "ERR~C~A~C~A~%"
                #\\Tab (or (asql-error-code e) "XX000")
                #\\Tab (asql-error-message e))))))
"""
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", dir=workdir, delete=False) as tf:
        tf.write(script)
        probe_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, "run", probe_path],
            cwd=str(REPO_ROOT),
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
        if proc.returncode != 0:
            raise AssertionError(f"Lisp probe failed: rc={proc.returncode}\n{proc.stderr}\n{proc.stdout}")
        results: list[dict[str, object]] = []
        for line in proc.stdout.splitlines():
            if line.startswith("OK\t"):
                _, _nrows, rows_json = line.split("\t", 2)
                results.append({"sqlstate": None, "rows": json.loads(rows_json)})
            elif line.startswith("ERR\t"):
                _, code, msg = line.split("\t", 2)
                results.append({"sqlstate": code, "message": msg, "rows": []})
        if len(results) != len(queries):
            raise AssertionError(
                f"Expected {len(queries)} results, got {len(results)}: stdout={proc.stdout!r}"
            )
        return results
    finally:
        try:
            os.unlink(probe_path)
        except OSError:
            pass


def _pg_norm_val(v: str | None) -> object:
    if v is None:
        return None
    if v == "t":
        return "1"
    if v == "f":
        return "0"
    return v


@unittest.skipUnless(
    bool(shutil.which(ARTERIAL_BIN) or os.path.isfile(ARTERIAL_BIN))
    and os.path.isfile(os.path.join(PG_BIN, "initdb")),
    "arterial binary or PostgreSQL 17.12 unavailable",
)
class TestPgW28S101Ops(unittest.TestCase):
    workdir: str = ""
    pgdata: str = ""
    pg_port: int = 0
    pg_env: dict[str, str] = {}
    art_proc: subprocess.Popen[bytes] | None = None
    art_port: int = 0
    pg_client: PgWireClient
    art_client: PgWireClient

    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
        if not os.path.isdir(base_tmp):
            base_tmp = tempfile.gettempdir()
        cls.workdir = tempfile.mkdtemp(prefix="asql_w28_s101_", dir=base_tmp)
        cls.pgdata = os.path.join(cls.workdir, "pgdata")
        cls.artdb = os.path.join(cls.workdir, "art.db")

        cls.pg_port, cls.pg_env = _start_pg_server(cls.pgdata)
        cls.art_proc, cls.art_port = _start_arterial_server(
            str(REPO_ROOT), ARTERIAL_BIN, cls.artdb
        )
        cls.pg_client = PgWireClient(
            PG_DEFAULT_HOST, cls.pg_port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
        )
        cls.art_client = PgWireClient(
            PG_DEFAULT_HOST, cls.art_port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
        )

    @classmethod
    def tearDownClass(cls) -> None:
        for attr in ("pg_client", "art_client"):
            client = getattr(cls, attr, None)
            if client is not None:
                try:
                    client.close()
                except Exception:
                    pass
        if cls.art_proc is not None:
            cls.art_proc.terminate()
            try:
                cls.art_proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
            except subprocess.TimeoutExpired:
                cls.art_proc.send_signal(signal.SIGKILL)
                cls.art_proc.wait(timeout=5)
        if cls.pgdata and os.path.isdir(cls.pgdata):
            subprocess.run(
                [os.path.join(PG_BIN, "pg_ctl"), "-D", cls.pgdata, "-m", "immediate", "stop"],
                env=cls.pg_env,
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
            )
        if cls.workdir:
            shutil.rmtree(cls.workdir, ignore_errors=True)

    def assert_pgwire_parity(self, sql: str) -> None:
        pg_res = self.pg_client.simple_query(sql)
        art_res = self.art_client.simple_query(sql)
        self.assertEqual(
            art_res["sqlstate"],
            pg_res["sqlstate"],
            f"SQLSTATE mismatch for {sql!r}: PG={pg_res} ART={art_res}",
        )
        if pg_res["sqlstate"] is None:
            self.assertEqual(
                art_res["rows"],
                pg_res["rows"],
                f"Row mismatch for {sql!r}: PG={pg_res['rows']} ART={art_res['rows']}",
            )

    def _assert_next_ast_pg_parity(
        self, setup: list[str], queries: list[str], *, expect_22023: set[str] | None = None
    ) -> None:
        art_results = _run_pg_next_ast_batch(setup, queries, self.workdir)
        err_22023 = expect_22023 or set()
        for q, art_r in zip(queries, art_results):
            pg_r = self.pg_client.simple_query(q)
            if q in err_22023:
                self.assertEqual(
                    art_r["sqlstate"],
                    "22023",
                    f"Expected 22023 for invalid jsonpath {q!r}: ART={art_r}",
                )
                self.assertIn(
                    pg_r["sqlstate"],
                    ("22023", "42601"),
                    f"Expected PG error for invalid jsonpath {q!r}: PG={pg_r}",
                )
            else:
                self.assertEqual(
                    art_r["sqlstate"],
                    pg_r["sqlstate"],
                    f"SQLSTATE mismatch for {q!r}: PG={pg_r} ART={art_r}",
                )
                if pg_r["sqlstate"] is None:
                    pg_norm = [[_pg_norm_val(cell) for cell in row] for row in pg_r["rows"]]
                    self.assertEqual(
                        art_r["rows"],
                        pg_norm,
                        f"Row mismatch for {q!r}: PG={pg_norm} ART={art_r['rows']}",
                    )

    def test_01_timestamptz_iso_json_parity(self) -> None:
        ddl = "CREATE TABLE s101_tz (id INT PRIMARY KEY, ts TIMESTAMPTZ, ts_plain TIMESTAMP)"
        ins = (
            "INSERT INTO s101_tz VALUES "
            "(1, '2026-06-15 12:30:00+00', '2026-06-15 12:30:00'), "
            "(2, NULL, NULL)"
        )
        for client in (self.pg_client, self.art_client):
            self.assertIsNone(client.simple_query(ddl)["sqlstate"])
            self.assertIsNone(client.simple_query(ins)["sqlstate"])

        for sql in (
            "SELECT id, to_json(ts), to_jsonb(ts), to_json(ts_plain), to_jsonb(ts_plain) FROM s101_tz ORDER BY id",
            "SELECT id, json_build_object('ts', ts, 'plain', ts_plain) FROM s101_tz ORDER BY id",
            "SELECT id, jsonb_build_object('ts', ts, 'plain', ts_plain) FROM s101_tz ORDER BY id",
            "SELECT json_agg(ts ORDER BY id), jsonb_agg(ts ORDER BY id) FROM s101_tz",
            "SELECT to_json('2026-12-20 23:45:00+00'::timestamptz), to_jsonb('2026-12-20 23:45:00+00'::timestamptz)",
            "SELECT to_json('2026-12-20 23:45:00+00'::timestamptz(3)), to_json(NULL::timestamptz)",
        ):
            self.assert_pgwire_parity(sql)

    def test_02_interval_ordering_and_comparison_parity(self) -> None:
        ddl = "CREATE TABLE s101_win_ts (id INT PRIMARY KEY, iv INTERVAL)"
        ins = (
            "INSERT INTO s101_win_ts VALUES "
            "(1, '1 hour'), "
            "(2, '2 hours'), "
            "(3, 'infinity'), "
            "(4, '-infinity'), "
            "(5, '30 mins'), "
            "(6, '1 day')"
        )
        for client in (self.pg_client, self.art_client):
            self.assertIsNone(client.simple_query(ddl)["sqlstate"])
            self.assertIsNone(client.simple_query(ins)["sqlstate"])

        for sql in (
            # S11 s11_05 ordering + RANGE window frame
            "SELECT id, COUNT(*) OVER (ORDER BY iv RANGE BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS cum_iv "
            "FROM s101_win_ts ORDER BY iv, id",
            "SELECT id FROM s101_win_ts ORDER BY iv DESC, id",
            "SELECT id FROM s101_win_ts WHERE iv < '2 hours'::interval ORDER BY id",
            "SELECT id FROM s101_win_ts WHERE iv = '60 mins'::interval ORDER BY id",
            "SELECT id FROM s101_win_ts WHERE iv BETWEEN '30 mins' AND '2 hours' ORDER BY id",
            "SELECT id FROM s101_win_ts WHERE iv IN ('60 mins'::interval, '24 hours'::interval) ORDER BY id",
            "SELECT '30 mins'::interval < '1 hour'::interval, '1 hour'::interval < '1 day'::interval, "
            "'1 mon'::interval = '30 days'::interval, '-infinity'::interval < '0'::interval, 'infinity'::interval > '100 years'::interval",
        ):
            self.assert_pgwire_parity(sql)

    def test_03_jsonpath_match_and_exists_next_ast_pg_parity(self) -> None:
        setup = [
            "CREATE TABLE j_events (id INT PRIMARY KEY, payload JSONB)",
            "INSERT INTO j_events VALUES "
            "(1, '{\"meta\":{\"ip\":\"10.0.0.1\",\"tags\":[\"web\",\"mfa\"]},\"score\":15,\"note\":null}'), "
            "(2, '{\"meta\":{\"ip\":\"10.0.0.2\",\"tags\":[\"app\"]},\"score\":40,\"coupon\":\"SAVE10\"}'), "
            "(3, '{\"meta\":{\"ip\":\"10.0.0.3\",\"tags\":[\"api\"]},\"score\":5,\"note\":\"ok\"}')",
        ]
        for s in setup:
            self.assertIsNone(self.pg_client.simple_query(s)["sqlstate"])

        queries = [
            # S3 s3_05b_jsonpath_ops
            "SELECT id, payload @? '$.score ? (@ > 10)' AS high_path, payload @@ '$.score > 10' AS high_match FROM j_events ORDER BY id",
            # Basic paths, wildcards, indices, ranges, quoted keys
            "SELECT '{\"a\":1,\"b\":[10,20,30]}'::jsonb @? '$'",
            "SELECT '{\"a\":1,\"b\":[10,20,30]}'::jsonb @? '$.a'",
            "SELECT '{\"a\":1,\"b\":[10,20,30]}'::jsonb @? '$.missing'",
            "SELECT '{\"a b\":42}'::jsonb @@ '$.\"a b\" == 42'",
            "SELECT '{\"a\":1,\"b\":2}'::jsonb @? '$.* ? (@ == 2)'",
            "SELECT '[10,20,30]'::jsonb @? '$[1]'",
            "SELECT '[10,20,30]'::jsonb @? '$[5]'",
            "SELECT '[10,20,30]'::jsonb @? '$[-1]'",
            "SELECT '[10,20,30]'::jsonb @@ '$[last] == 30'",
            "SELECT '[10,20,30]'::jsonb @? '$[0,2] ? (@ == 30)'",
            "SELECT '[10,20,30]'::jsonb @? '$[0 to 1] ? (@ == 20)'",
            # Predicates, @? vs @@ distinction, S96 patterns
            "SELECT '{\"a\":1}'::jsonb @? '$.a == 2'",
            "SELECT '{\"a\":1}'::jsonb @@ '$.a == 2'",
            "SELECT '{\"a\":1}'::jsonb @@ '$.a == 1'",
            "SELECT '{\"a\":1}'::jsonb @@ '$.a'",
            "SELECT '{\"a\":true}'::jsonb @@ '$.a'",
            "SELECT '{\"a\":[true,false]}'::jsonb @@ '$.a[*]'",
            "SELECT '{\"a\":[10,20,30]}'::jsonb @? '$.a[*] ? (@ > 25)'",
            "SELECT '{\"a\":[10,20,30]}'::jsonb @@ '$.a[*] > 25'",
            "SELECT '{\"array\":[\"foo\",\"bar\"]}'::jsonb @? '$ ? (@.array[*] == \"bar\")'",
            "SELECT '{\"wait\":null}'::jsonb @@ '$.wait == null'",
            "SELECT '{\"wait\":1}'::jsonb @@ '$.wait == null'",
            "SELECT '{}'::jsonb @@ '$.wait == null'",
            "SELECT '{\"a\":1}'::jsonb @? '$ ? (exists (@.a) && !exists (@.b))'",
            "SELECT '{\"a\":1}'::jsonb @@ 'exists ($.a) && !exists ($.b)'",
            "SELECT '{\"a\":1,\"b\":2}'::jsonb @@ '($.a == 9 || $.b == 2) && $.a != 3'",
            "SELECT '{\"a\":1,\"b\":2}'::jsonb @@ '$.a < 2 && $.b <= 2 && $.b >= 2 && $.b <> 3'",
            # Lax array unwrap vs nested arrays vs strict
            "SELECT '[{\"x\":1},{\"x\":2}]'::jsonb @? '$.x ? (@ == 2)'",
            "SELECT '[{\"x\":1}]'::jsonb @@ '$.x == 1'",
            "SELECT '[{\"x\":1}]'::jsonb @? '$.x'",
            "SELECT '[[{\"x\":1}]]'::jsonb @? '$.x'",
            "SELECT '{\"a\":1}'::jsonb @? '$[*]'",
            "SELECT '{\"a\":1}'::jsonb @? '$[0]'",
            "SELECT '{\"a\":1}'::jsonb @? 'strict $.b'",
            "SELECT '{\"a\":1}'::jsonb @@ 'strict $.b == 1'",
            # 3VL, null comparisons, numeric equivalence, type mismatch
            "SELECT '{\"a\":null}'::jsonb @@ '!($.a < 1)'",
            "SELECT '{\"a\":null}'::jsonb @@ '$.a != 1'",
            "SELECT '{\"a\":null}'::jsonb @@ '$.a < 1'",
            "SELECT '{\"a\":null}'::jsonb @@ '$.a <= null'",
            "SELECT '{\"a\":null}'::jsonb @@ '$.a < null'",
            "SELECT '{}'::jsonb @@ '!($.a == 1)'",
            "SELECT '{\"a\":1}'::jsonb @@ '$.a < \"x\"'",
            "SELECT '{\"a\":1}'::jsonb @@ '!($.a < \"x\")'",
            "SELECT '{\"a\":1}'::jsonb @? '$.a < \"x\"'",
            "SELECT '{\"a\":1}'::jsonb @@ '($.a < \"x\") && ($.a == 2)'",
            "SELECT '{\"a\":1}'::jsonb @@ '($.a < \"x\") || ($.a == 1)'",
            "SELECT '{\"a\":[1,\"x\"]}'::jsonb @@ '$.a[*] == 1'",
            "SELECT '{\"a\":[\"x\"]}'::jsonb @@ '$.a[*] == 1'",
            "SELECT '{\"a\":1}'::jsonb @@ '$.a == 1.0'",
            "SELECT 'null'::jsonb @@ '$ == null'",
            # NULL propagation
            "SELECT NULL::jsonb @? '$.a'",
            "SELECT NULL::jsonb @@ '$.a == 1'",
            "SELECT '{\"a\":1}'::jsonb @? NULL::jsonpath",
            "SELECT '{\"a\":1}'::jsonb @@ NULL::jsonpath",
            # Error cases: 22023 invalid path (even with NULL lhs) and 42883 type mismatch
            "SELECT '{}'::jsonb @? 'badpath'",
            "SELECT '{}'::jsonb @@ '$.'",
            "SELECT '{}'::jsonb @? '$['",
            "SELECT '{}'::jsonb @? '$[]'",
            "SELECT '{}'::jsonb @? '@.a'",
            "SELECT '{}'::jsonb @@ '$.a == ''x'''",
            "SELECT NULL::jsonb @? 'badpath'",
            "SELECT '{\"a\":1}'::json @@ '$.a == 1'",
            "SELECT '{\"a\":1}'::text @? '$.a'",
        ]

        invalid_jsonpath_queries = {
            "SELECT '{}'::jsonb @? 'badpath'",
            "SELECT '{}'::jsonb @@ '$.'",
            "SELECT '{}'::jsonb @? '$['",
            "SELECT '{}'::jsonb @? '$[]'",
            "SELECT '{}'::jsonb @? '@.a'",
            "SELECT '{}'::jsonb @@ '$.a == ''x'''",
            "SELECT NULL::jsonb @? 'badpath'",
        }
        self._assert_next_ast_pg_parity(
            setup, queries, expect_22023=invalid_jsonpath_queries
        )

    def test_04_array_slice_next_ast_pg_parity(self) -> None:
        setup = [
            "CREATE TABLE s101_arrs (id INT PRIMARY KEY, a INT[], jb JSONB)",
            "INSERT INTO s101_arrs VALUES (1, '{10,20,30,40}', '{\"k\":1}')",
        ]
        for s in setup:
            self.assertIsNone(self.pg_client.simple_query(s)["sqlstate"])

        queries = [
            # 1D slices + omitted bounds + clamping + NULLs
            "SELECT ('{10,20,30,40}'::int[])[2:3]",
            "SELECT ('{10,20,30,40}'::int[])[:2]",
            "SELECT ('{10,20,30,40}'::int[])[3:]",
            "SELECT ('{10,20,30,40}'::int[])[:]",
            "SELECT ('{10,20,30,40}'::int[])[0:2]",
            "SELECT ('{10,20,30,40}'::int[])[3:10]",
            "SELECT ('{10,20,30,40}'::int[])[10:20]",
            "SELECT ('{10,20,30,40}'::int[])[3:1]",
            "SELECT ('{10,20,30,40}'::int[])[NULL:2]",
            "SELECT ('{10,20,30,40}'::int[])[1:NULL]",
            "SELECT ('{}'::int[])[1:2]",
            "SELECT ('{}'::int[])[1:NULL]",
            "SELECT (NULL::int[])[1:2]",
            # Custom lower bounds
            "SELECT ('[2:5]={10,20,30,40}'::int[])[3:4]",
            "SELECT ('[2:5]={10,20,30,40}'::int[])[:3]",
            "SELECT ('[2:5]={10,20,30,40}'::int[])[3:]",
            "SELECT ('[2:5]={10,20,30,40}'::int[])[0:1]",
            # Multi-dimensional slices and mixed slice+index (PG treats [k] as [:k])
            "SELECT ('{{1,2,3},{4,5,6}}'::int[][])[1:2][2:3]",
            "SELECT ('{{1,2,3},{4,5,6}}'::int[][])[1][2:3]",
            "SELECT ('{{1,2,3},{4,5,6}}'::int[][])[1:2][2]",
            "SELECT ('{{1,2,3},{4,5,6}}'::int[][])[1:1]",
            "SELECT ('{{1,2,3},{4,5,6}}'::int[][])[5][2:3]",
            "SELECT ('{{1,2,3},{4,5,6}}'::int[][])[-1][2:3]",
            "SELECT ('{{1,2,3},{4,5,6}}'::int[][])[NULL][2:3]",
            "SELECT ('[2:3][4:6]={{1,2,3},{4,5,6}}'::int[][])[2][5:6]",
            "SELECT ('[2:3][4:6]={{1,2,3},{4,5,6}}'::int[][])[1][5:6]",
            "SELECT ('{{{1,2},{3,4}},{{5,6},{7,8}}}'::int[])[1:2][2][1:]",
            "SELECT ('{1,2,3}'::int[])[1:2][1:1]",
            "SELECT ('{10,20,30}'::int[])[NULL:2][1:1]",
            # Text array with NULL & quoted comma element, int2vector, chained slice + subscript, table col
            "SELECT ('{a,NULL,\"b,c\"}'::text[])[2:3]",
            "SELECT ('10 20 30'::int2vector)[0:1]",
            "SELECT (('{10,20,30,40}'::int[])[2:4])[2]",
            "SELECT a[2:3], a[:2] FROM s101_arrs ORDER BY id",
            # Error cases: JSONB slice 42804, non-subscriptable 42804, >6 dims 54000
            "SELECT jb[1:2] FROM s101_arrs",
            "SELECT ('abc'::text)[1:2]",
            "SELECT ('{1}'::int[])[1:1][1:1][1:1][1:1][1:1][1:1][1:1]",
        ]
        self._assert_next_ast_pg_parity(setup, queries)


if __name__ == "__main__":
    unittest.main()
