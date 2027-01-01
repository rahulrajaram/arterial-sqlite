#!/usr/bin/env python3
"""Wave 26 (S89): PG 17.12 JSON/JSONB PR #28 parity & record-population / SRF helpers.

Verifies:
1. PR #28 notes against live PostgreSQL 17.12:
   - array_to_json dimension-prefix validation & typed %pg-json-array->json-text
   - json(b)_extract_path / json(b)_extract_path_text 1-arg 42883 parity
   - to_json / to_jsonb preservation of plain TEXT strings vs %pg-to-json(b)-typed
2. Reusable record-population and SRF helpers in builtins-json.lisp / builtins-jsonb.lisp
   compared side-by-side against live PostgreSQL 17.12 over pgwire.
"""
from __future__ import annotations

import json
import os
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
from tests.test_pg_fk_default import _run_eval

REPO_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))
ARTERIAL_BIN = os.environ.get("ARTERIAL", os.environ.get("ARTERIAL_BIN", "arterial"))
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
    initdb = os.path.join(PG_BIN, "initdb")
    pg_ctl = os.path.join(PG_BIN, "pg_ctl")
    subprocess.run(
        [initdb, "-D", pgdata, "-U", PG_DEFAULT_USER, "--auth=trust", "-A", "trust"],
        env=env,
        check=True,
        stdout=subprocess.DEVNULL,
        stderr=subprocess.DEVNULL,
    )
    port = _pick_free_port()
    subprocess.run(
        [
            pg_ctl,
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
    escaped = s.replace("\\", "\\\\").replace('"', '\\"')
    return f'"{escaped}"'


def _run_lisp_batch(lisp_body: str) -> list[dict[str, object]]:
    """Run a Lisp script under arterial and parse JSON-lines output per test case."""
    load_lisp = os.path.join(REPO_ROOT, "load.lisp")
    script = f"""(load {_lisp_str(load_lisp)})
(in-package #:asql.exec)
(let ((*sql-dialect* :postgres))
  (labels ((emit-val (v)
             (cond
               ((sql-null-p v) (write-string "null"))
               ((integerp v) (format t "~D" v))
               ((floatp v) (write-string (%json-render (make-jnode :kind :real :val v))))
               ((stringp v) (write-string (%json-render (make-jnode :kind :string :val v))))
               (t (write-string (%json-render (make-jnode :kind :string :val (sql-to-text v)))))))
           (emit-row (row)
             (write-char #\\[)
             (dotimes (i (length row))
               (when (> i 0) (write-char #\\,))
               (emit-val (aref row i)))
             (write-char #\\]))
           (emit-rows (rows)
             (write-char #\\[)
             (let ((firstp t))
               (dolist (r rows)
                 (unless firstp (write-char #\\,))
                 (setq firstp nil)
                 (emit-row r)))
             (write-char #\\]))
           (run-case (name fn)
             (handler-case
                 (let ((rows (funcall fn)))
                   (write-string "{{")
                   (emit-val "name") (write-string ":") (emit-val name)
                   (write-string ",") (emit-val "sqlstate") (write-string ":null,")
                   (emit-val "rows") (write-string ":") (emit-rows rows)
                   (write-string "}}") (terpri))
               (asql-error (c)
                 (write-string "{{")
                 (emit-val "name") (write-string ":") (emit-val name)
                 (write-string ",") (emit-val "sqlstate") (write-string ":") (emit-val (asql-error-code c))
                 (write-string ",") (emit-val "message") (write-string ":") (emit-val (asql-error-message c))
                 (write-string "}}") (terpri)))))
    {lisp_body}
    (finish-output)))
"""
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(script)
        script_path = tf.name
    try:
        env = os.environ.copy()
        env.pop("ASQL_MODE", None)
        env["ASQL_ROOT"] = REPO_ROOT
        proc = subprocess.run(
            [ARTERIAL_BIN, "run", script_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
            )
        results = []
        for line in proc.stdout.splitlines():
            line = line.strip()
            if line.startswith("{"):
                results.append(json.loads(line))
        return results
    finally:
        try:
            os.unlink(script_path)
        except OSError:
            pass


class TestPgW26S89JsonSrf(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
        if not os.path.isdir(base_tmp):
            base_tmp = tempfile.gettempdir()
        cls.workdir = tempfile.mkdtemp(prefix="asql_s89_json_", dir=base_tmp)
        cls.pgdata = os.path.join(cls.workdir, "pgdata")
        cls.artdb = os.path.join(cls.workdir, "art.db")

        cls.pg_port, cls.pg_env = _start_pg_server(cls.pgdata)
        cls.art_proc, cls.art_port = _start_arterial_server(
            REPO_ROOT, ARTERIAL_BIN, cls.artdb
        )
        cls.pg_client = PgWireClient(
            PG_DEFAULT_HOST, cls.pg_port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
        )
        cls.art_client = PgWireClient(
            PG_DEFAULT_HOST, cls.art_port, user=PG_DEFAULT_USER, database=PG_DEFAULT_DB
        )
        cls.pg_client.simple_query(
            "CREATE TYPE s89_jpop AS (a text, b int, c timestamp)"
        )

    @classmethod
    def tearDownClass(cls) -> None:
        for attr in ("pg_client", "art_client"):
            c = getattr(cls, attr, None)
            if c is not None:
                try:
                    c.close()
                except Exception:
                    pass
        if getattr(cls, "art_proc", None) is not None and cls.art_proc.poll() is None:
            cls.art_proc.send_signal(signal.SIGTERM)
            try:
                cls.art_proc.wait(timeout=PG_SERVER_STOP_TIMEOUT_S)
            except subprocess.TimeoutExpired:
                cls.art_proc.kill()
                cls.art_proc.wait(timeout=5)
        if getattr(cls, "pgdata", None) and os.path.isdir(cls.pgdata):
            subprocess.run(
                [os.path.join(PG_BIN, "pg_ctl"), "-D", cls.pgdata, "-m", "immediate", "-w", "stop"],
                env=getattr(cls, "pg_env", os.environ),
                stdout=subprocess.DEVNULL,
                stderr=subprocess.DEVNULL,
                check=False,
            )
        if getattr(cls, "workdir", None):
            shutil.rmtree(cls.workdir, ignore_errors=True)

    def assert_pg_parity(self, sql: str) -> None:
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
                f"Row mismatch for {sql!r}: PG={pg_res} ART={art_res}",
            )

    def test_pr28_pgwire_parity(self) -> None:
        queries = [
            # array_to_json dimension prefix verification
            "SELECT array_to_json('[1:3]={1,2,3}'::int[])",
            "SELECT array_to_json('[1:2]={1,2,3}'::int[])",
            "SELECT array_to_json('[2:3]={1,2}'::int[])",
            "SELECT array_to_json('[1:1]={}'::int[])",
            "SELECT array_to_json('[1:2][1:2]={{1,2},{3,4}}'::int[][])",
            "SELECT array_to_json('[1:2][1:1]={{1,2},{3,4}}'::int[][])",
            # json(b)_extract_path(_text) 1-arg form must raise 42883
            "SELECT json_extract_path('{\"a\":1}')",
            "SELECT json_extract_path('{\"a\":1}'::json)",
            "SELECT json_extract_path_text('{\"a\":1}')",
            "SELECT json_extract_path_text('{\"a\":1}'::json)",
            "SELECT jsonb_extract_path('{\"a\":1}')",
            "SELECT jsonb_extract_path('{\"a\":1}'::jsonb)",
            "SELECT jsonb_extract_path_text('{\"a\":1}')",
            "SELECT jsonb_extract_path_text('{\"a\":1}'::jsonb)",
            # to_json / to_jsonb on plain TEXT strings must NOT parse as array/jsonb
            "SELECT to_json('{1,2,3}'::text)",
            "SELECT to_json('{\"a\":1}'::text)",
            "SELECT to_jsonb('{1,2,3}'::text)",
            "SELECT to_jsonb('{\"a\": 1}'::text)",
        ]
        for sql in queries:
            with self.subTest(sql=sql):
                self.assert_pg_parity(sql)

    def test_typed_array_and_to_json_helpers_vs_pg(self) -> None:
        cases = [
            ("arr_int",
             "SELECT array_to_json('{1,2,3}'::int[])",
             '(vector (%pg-json-array->json-text "{1,2,3}" "int4"))'),
            ("arr_text_digits",
             "SELECT array_to_json('{1,2,3}'::text[])",
             '(vector (%pg-json-array->json-text "{1,2,3}" "text"))'),
            ("arr_bool",
             "SELECT array_to_json('{t,f,NULL}'::bool[])",
             '(vector (%pg-json-array->json-text "{t,f,NULL}" "bool"))'),
            ("arr_dim_mismatch",
             "SELECT array_to_json('[1:2]={1,2,3}'::int[])",
             '(vector (%pg-json-array->json-text "[1:2]={1,2,3}" "int4"))'),
            ("to_json_int_arr",
             "SELECT to_json('{1,2,3}'::int[])",
             '(vector (%pg-to-json-typed "{1,2,3}" "int[]"))'),
            ("to_json_text_arr",
             "SELECT to_json('{1,2,3}'::text[])",
             '(vector (%pg-to-json-typed "{1,2,3}" "text[]"))'),
            ("to_json_bool_arr",
             "SELECT to_json('{t,f}'::bool[])",
             '(vector (%pg-to-json-typed "{t,f}" "bool[]"))'),
            ("to_json_jsonb",
             "SELECT to_json('{\"b\":2,\"a\":1}'::jsonb)",
             '(vector (%pg-to-json-typed "{\\"a\\": 1, \\"b\\": 2}" "jsonb"))'),
            ("to_jsonb_jsonb",
             "SELECT to_jsonb('{\"b\":2, \"a\":1}'::jsonb)",
             '(vector (%pg-to-jsonb-typed "{\\"b\\":2, \\"a\\":1}" "jsonb"))'),
            ("to_jsonb_json",
             "SELECT to_jsonb('{\"b\":2, \"a\":1}'::json)",
             '(vector (%pg-to-jsonb-typed "{\\"b\\":2, \\"a\\":1}" "json"))'),
            ("to_jsonb_int_arr",
             "SELECT to_jsonb('{1,2,3}'::int[])",
             '(vector (%pg-to-jsonb-typed "{1,2,3}" "int[]"))'),
            ("to_jsonb_bool_arr",
             "SELECT to_jsonb('{t,f}'::bool[])",
             '(vector (%pg-to-jsonb-typed "{t,f}" "bool[]"))'),
        ]
        lisp_calls = "\n".join(
            f'(run-case {_lisp_str(name)} (lambda () (list {expr})))'
            for name, _, expr in cases
        )
        art_results = {r["name"]: r for r in _run_lisp_batch(lisp_calls)}
        for name, pg_sql, _ in cases:
            with self.subTest(name=name):
                pg_res = self.pg_client.simple_query(pg_sql)
                art_res = art_results[name]
                self.assertEqual(
                    art_res["sqlstate"],
                    pg_res["sqlstate"],
                    f"SQLSTATE mismatch for {name} ({pg_sql}): PG={pg_res} ART={art_res}",
                )
                if pg_res["sqlstate"] is None:
                    self.assertEqual(art_res["rows"], pg_res["rows"])

    def _norm_pg_row_for_bool(self, row: list[str | None], bool_cols: set[int]) -> list[str | None]:
        out = []
        for idx, val in enumerate(row):
            if idx in bool_cols and val is not None:
                out.append("1" if val == "t" else "0" if val == "f" else val)
            else:
                out.append(val)
        return out

    def _norm_art_row(self, row: list[object]) -> list[str | None]:
        return [None if v is None else str(v) for v in row]

    def test_populate_record_and_srf_helpers_vs_pg(self) -> None:
        # Each tuple: (name, pg_sql, lisp_expr_returning_rows, set_of_bool_col_indices)
        cases: list[tuple[str, str, str, set[int]]] = [
            ("json_pop_null_doc",
             "SELECT * FROM json_populate_record(NULL::record, NULL::json) AS (a text, b int)",
             '(list (%pg-json-populate-record-row nil +sql-null+ \'(("a" . "text") ("b" . "int"))))',
             set()),
            ("json_pop_base_null_doc",
             "SELECT * FROM json_populate_record(row('x'::text, 3::int), NULL::json) AS (a text, b int)",
             '(list (%pg-json-populate-record-row #("x" 3) +sql-null+ \'(("a" . "text") ("b" . "int"))))',
             set()),
            ("json_pop_base_merge_and_null_overwrite",
             "SELECT * FROM json_populate_record(row('x', 3, '2012-12-31 15:30:56')::s89_jpop, '{\"a\": null, \"c\": \"01.02.2003\", \"extra\": 99}')",
             '(list (%pg-json-populate-record-row #("x" 3 "2012-12-31 15:30:56") "{\\"a\\": null, \\"c\\": \\"01.02.2003\\", \\"extra\\": 99}" \'(("a" . "text") ("b" . "int") ("c" . "timestamp"))))',
             set()),
            ("json_pop_dup_keys",
             "SELECT * FROM json_populate_record(NULL::record, '{\"a\": \"first\", \"a\": \"second\"}') AS (a text, b int)",
             '(list (%pg-json-populate-record-row nil "{\\"a\\": \\"first\\", \\"a\\": \\"second\\"}" \'(("a" . "text") ("b" . "int"))))',
             set()),
            ("json_pop_scalar_err",
             "SELECT * FROM json_populate_record(NULL::record, '123') AS (a int)",
             '(list (%pg-json-populate-record-row nil "123" \'(("a" . "int"))))',
             set()),
            ("json_pop_array_err",
             "SELECT * FROM json_populate_record(NULL::record, '[1,2]') AS (a int)",
             '(list (%pg-json-populate-record-row nil "[1,2]" \'(("a" . "int"))))',
             set()),
            ("json_pop_int_float_err",
             "SELECT * FROM json_populate_record(NULL::record, '{\"a\": 43.2}') AS (a int)",
             '(list (%pg-json-populate-record-row nil "{\\"a\\": 43.2}" \'(("a" . "int"))))',
             set()),
            ("json_pop_ts_array_err",
             "SELECT * FROM json_populate_record(NULL::record, '{\"c\": [100,200,false]}') AS (c timestamp)",
             '(list (%pg-json-populate-record-row nil "{\\"c\\": [100,200,false]}" \'(("c" . "timestamp"))))',
             set()),
            ("json_pop_char_pad",
             "SELECT * FROM json_populate_record(NULL::record, '{\"c\": \"aaa\"}') AS (c char(10))",
             '(list (%pg-json-populate-record-row nil "{\\"c\\": \\"aaa\\"}" \'(("c" . "char(10)"))))',
             set()),
            ("json_pop_char_overflow",
             "SELECT * FROM json_populate_record(NULL::record, '{\"c\": \"aaaaaaaaaaaaa\"}') AS (c char(10))",
             '(list (%pg-json-populate-record-row nil "{\\"c\\": \\"aaaaaaaaaaaaa\\"}" \'(("c" . "char(10)"))))',
             set()),
            ("json_pop_arrays_and_json",
             "SELECT * FROM json_populate_record(NULL::record, '{\"ia\": [1, \"2\", null, 4], \"ia2\": [[1, 2], [null, 4]], \"js\": \"abc\", \"jsb\": {\"b\": 2, \"a\": 1}, \"jsa\": [\"aaa\", null, [1, 2, \"3\", {}], { \"k\" : \"v\" }]}') AS (ia _int4, ia2 int[][], js json, jsb jsonb, jsa json[])",
             '(list (%pg-json-populate-record-row nil "{\\"ia\\": [1, \\"2\\", null, 4], \\"ia2\\": [[1, 2], [null, 4]], \\"js\\": \\"abc\\", \\"jsb\\": {\\"b\\": 2, \\"a\\": 1}, \\"jsa\\": [\\"aaa\\", null, [1, 2, \\"3\\", {}], { \\"k\\" : \\"v\\" }]}" \'(("ia" . "_int4") ("ia2" . "int[][]") ("js" . "json") ("jsb" . "jsonb") ("jsa" . "json[]"))))',
             set()),
            ("json_pop_ragged_array_err",
             "SELECT * FROM json_populate_record(NULL::record, '{\"ia\": [[1], [2, 3]]}') AS (ia int[])",
             '(list (%pg-json-populate-record-row nil "{\\"ia\\": [[1], [2, 3]]}" \'(("ia" . "int[]"))))',
             set()),
            ("json_pop_non_array_err",
             "SELECT * FROM json_populate_record(NULL::record, '{\"ia\": 123}') AS (ia int[])",
             '(list (%pg-json-populate-record-row nil "{\\"ia\\": 123}" \'(("ia" . "int[]"))))',
             set()),
            ("json_pop_mixed_array_err",
             "SELECT * FROM json_populate_record(NULL::record, '{\"ia\": [[1], 2]}') AS (ia int[])",
             '(list (%pg-json-populate-record-row nil "{\\"ia\\": [[1], 2]}" \'(("ia" . "int[]"))))',
             set()),
            ("json_pop_string_array",
             "SELECT * FROM json_populate_record(NULL::record, '{\"ia\": \"{1,2,3}\"}') AS (ia _int4)",
             '(list (%pg-json-populate-record-row nil "{\\"ia\\": \\"{1,2,3}\\"}" \'(("ia" . "_int4"))))',
             set()),
            ("json_pop_ca_arr",
             "SELECT * FROM json_populate_record(NULL::record, '{\"ca\": [\"1 2\", 3]}') AS (ca char(5)[])",
             '(list (%pg-json-populate-record-row nil "{\\"ca\\": [\\"1 2\\", 3]}" \'(("ca" . "char(5)[]"))))',
             set()),
            ("json_to_recordset_basic",
             "SELECT * FROM json_to_recordset('[{\"a\":1,\"b\":\"foo\",\"d\":false},{\"a\":2,\"b\":\"bar\",\"c\":true}]') AS x(a int, b text, c boolean)",
             '(%pg-json-to-recordset-rows "[{\\"a\\":1,\\"b\\":\\"foo\\",\\"d\\":false},{\\"a\\":2,\\"b\\":\\"bar\\",\\"c\\":true}]" \'(("a" . "int") ("b" . "text") ("c" . "boolean")))',
             {2}),
            ("json_to_recordset_empty",
             "SELECT * FROM json_to_recordset('[]') AS x(a int)",
             '(%pg-json-to-recordset-rows "[]" \'(("a" . "int")))',
             set()),
            ("json_to_recordset_bad_elem",
             "SELECT * FROM json_to_recordset('[null]') AS x(a int)",
             '(%pg-json-to-recordset-rows "[null]" \'(("a" . "int")))',
             set()),
            ("json_to_recordset_obj_err",
             "SELECT * FROM json_to_recordset('{}') AS x(a int)",
             '(%pg-json-to-recordset-rows "{}" \'(("a" . "int")))',
             set()),
            ("json_each_basic",
             "SELECT * FROM json_each('{\"f1\":[1,2,3],\"f2\":{\"f3\":1},\"f4\":null,\"f5\":99,\"f6\":\"stringy\"}')",
             '(%pg-json-each-rows "{\\"f1\\":[1,2,3],\\"f2\\":{\\"f3\\":1},\\"f4\\":null,\\"f5\\":99,\\"f6\\":\\"stringy\\"}" nil)',
             set()),
            ("json_each_text_basic",
             "SELECT * FROM json_each_text('{\"f1\":[1,2,3],\"f2\":{\"f3\":1},\"f4\":null,\"f5\":99,\"f6\":\"stringy\"}')",
             '(%pg-json-each-rows "{\\"f1\\":[1,2,3],\\"f2\\":{\\"f3\\":1},\\"f4\\":null,\\"f5\\":99,\\"f6\\":\\"stringy\\"}" t)',
             set()),
            ("json_array_elements_basic",
             "SELECT * FROM json_array_elements('[1,true,[1,[2,3]],null,{\"f1\":1},false,\"stringy\"]')",
             '(%pg-json-array-elements-rows "[1,true,[1,[2,3]],null,{\\"f1\\":1},false,\\"stringy\\"]" nil)',
             set()),
            ("json_array_elements_text_basic",
             "SELECT * FROM json_array_elements_text('[1,true,[1,[2,3]],null,{\"f1\":1},false,\"stringy\"]')",
             '(%pg-json-array-elements-rows "[1,true,[1,[2,3]],null,{\\"f1\\":1},false,\\"stringy\\"]" t)',
             set()),
            ("json_object_keys_basic",
             "SELECT json_object_keys('{\"b\":1,\"a\":2,\"b\":3}')",
             '(%pg-json-object-keys-rows "{\\"b\\":1,\\"a\\":2,\\"b\\":3}")',
             set()),
            # JSONB helpers
            ("jsonb_pop_basic",
             "SELECT * FROM jsonb_populate_record(row('def', 99, NULL)::s89_jpop, '{\"a\": \"blurfl\", \"c\": \"2012-01-20 10:42:53\"}')",
             '(list (%pg-jsonb-populate-record-row #("def" 99 :sql-null) "{\\"a\\": \\"blurfl\\", \\"c\\": \\"2012-01-20 10:42:53\\"}" \'(("a" . "text") ("b" . "int") ("c" . "timestamp"))))',
             set()),
            ("jsonb_to_record_nested",
             r"""SELECT * FROM jsonb_to_record('{"a":1, "b":{"d":2,"c":16}, "ia": [[1,2],[3,4]], "out": "{\"key\": 1}"}'::jsonb) AS t(a int, b jsonb, ia int[][], out json)""",
             '(list (%pg-jsonb-to-record-row "{\\"a\\":1, \\"b\\":{\\"d\\":2,\\"c\\":16}, \\"ia\\": [[1,2],[3,4]], \\"out\\": \\"{\\\\\\"key\\\\\\": 1}\\"}" \'(("a" . "int") ("b" . "jsonb") ("ia" . "int[][]") ("out" . "json"))))',
             set()),
            ("jsonb_populate_recordset_basic",
             "SELECT * FROM jsonb_populate_recordset(row('def', 99, NULL)::s89_jpop, '[{\"a\":\"blurfl\"},{\"b\":3,\"c\":\"2012-01-20 10:42:53\"}]')",
             '(%pg-jsonb-populate-recordset-rows #("def" 99 :sql-null) "[{\\"a\\":\\"blurfl\\"},{\\"b\\":3,\\"c\\":\\"2012-01-20 10:42:53\\"}]" \'(("a" . "text") ("b" . "int") ("c" . "timestamp")))',
             set()),
            ("jsonb_each_sorted",
             "SELECT * FROM jsonb_each('{\"a\":{\"b\":\"c\",\"1\":\"first\"},\"b\":[1,2],\"1\":\"first\",\"n\":null}')",
             '(%pg-jsonb-each-rows "{\\"a\\":{\\"b\\":\\"c\\",\\"1\\":\\"first\\"},\\"b\\":[1,2],\\"1\\":\\"first\\",\\"n\\":null}" nil)',
             set()),
            ("jsonb_each_text_sorted",
             "SELECT * FROM jsonb_each_text('{\"a\":{\"b\":\"c\",\"1\":\"first\"},\"b\":[1,2],\"1\":\"first\",\"n\":null}')",
             '(%pg-jsonb-each-rows "{\\"a\\":{\\"b\\":\\"c\\",\\"1\\":\\"first\\"},\\"b\\":[1,2],\\"1\\":\\"first\\",\\"n\\":null}" t)',
             set()),
            ("jsonb_array_elements_basic",
             "SELECT * FROM jsonb_array_elements('[1,true,null,{\"b\":2,\"a\":1}]')",
             '(%pg-jsonb-array-elements-rows "[1,true,null,{\\"b\\":2,\\"a\\":1}]" nil)',
             set()),
            ("jsonb_object_keys_sorted",
             "SELECT jsonb_object_keys('{\"bb\":1,\"a\":2,\"aa\":3,\"a\":4}')",
             '(%pg-jsonb-object-keys-rows "{\\"bb\\":1,\\"a\\":2,\\"aa\\":3,\\"a\\":4}")',
             set()),
        ]
        lisp_calls = "\n".join(
            f'(run-case {_lisp_str(name)} (lambda () {expr}))'
            for name, _, expr, _ in cases
        )
        art_results = {r["name"]: r for r in _run_lisp_batch(lisp_calls)}
        for name, pg_sql, _, bool_cols in cases:
            with self.subTest(name=name):
                pg_res = self.pg_client.simple_query(pg_sql)
                art_res = art_results[name]
                self.assertEqual(
                    art_res["sqlstate"],
                    pg_res["sqlstate"],
                    f"SQLSTATE mismatch for {name}: PG={pg_res} ART={art_res}",
                )
                if pg_res["sqlstate"] is None:
                    pg_rows = [self._norm_pg_row_for_bool(r, bool_cols) for r in pg_res["rows"]]
                    art_rows = [self._norm_art_row(r) for r in art_res["rows"]]
                    self.assertEqual(
                        art_rows,
                        pg_rows,
                        f"Row mismatch for {name}: PG={pg_rows} ART={art_rows}",
                    )

    def test_populate_record_resolve_type_composite_and_domain(self) -> None:
        # Verify the :resolve-type callback supports nested composites & domains
        lisp_code = """
        (let ((resolver (lambda (ty)
                          (cond
                            ((string-equal ty "jpop")
                             '(:composite (("a" . "text") ("b" . "int") ("c" . "timestamp"))))
                            ((string-equal ty "pos_int")
                             (list :domain "int"
                                   (lambda (v)
                                     (when (or (sql-null-p v) (<= v 0))
                                       (error 'sql-runtime-error :code "23514"
                                              :message "value for domain pos_int violates check constraint")))))))))
          (run-case "comp_ok"
            (lambda ()
              (list (%pg-json-populate-record-row
                     nil
                     "{\\"rec\\": {\\"a\\": \\"abc\\", \\"c\\": \\"01.02.2003\\"}, \\"n\\": 5}"
                     '(("rec" . "jpop") ("n" . "pos_int"))
                     :resolve-type resolver))))
          (run-case "dom_fail"
            (lambda ()
              (list (%pg-json-populate-record-row
                     nil
                     "{\\"n\\": 0}"
                     '(("n" . "pos_int"))
                     :resolve-type resolver)))))
        """
        res = {r["name"]: r for r in _run_lisp_batch(lisp_code)}
        self.assertIsNone(res["comp_ok"]["sqlstate"])
        pg_comp = self.pg_client.simple_query(
            "SELECT * FROM json_populate_record(NULL::s89_jpop, '{\"a\": \"abc\", \"c\": \"01.02.2003\"}')"
        )
        pg_row_text = self.pg_client.simple_query(
            "SELECT row('abc'::text, NULL::int, '2003-01-02 00:00:00'::timestamp)::text"
        )
        self.assertIsNone(pg_comp["sqlstate"])
        self.assertEqual(res["comp_ok"]["rows"], [[pg_row_text["rows"][0][0], 5]])
        self.assertEqual(res["dom_fail"]["sqlstate"], "23514")

    def test_sqlite_json_preserved(self) -> None:
        for sql, expected in [
            ("SELECT json_extract('{\"a\":1}', '$.a');", "1"),
            ("SELECT json(jsonb('{\"a\":1}'));", '{"a":1}'),
        ]:
            res = _run_eval(REPO_ROOT, sql, "sqlite")
            self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
            self.assertEqual(res.stdout.strip(), expected)


if __name__ == "__main__":
    unittest.main()
