"""Wave 28 Slice S100: TVF in FROM, LATERAL joins, and row_to_json(alias) parity.

Runs arterial-sql with `asql.sql:*pg-enable-next-ast*` bound to T and compares
results against live PostgreSQL 17.12 via pg_oracle.
"""

from __future__ import annotations

import json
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


def _find_arterial() -> str:
    bin_path = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial")
    if not bin_path:
        raise unittest.SkipTest("ARTERIAL_BIN not set and arterial not on PATH")
    return bin_path


def _find_pg_bin() -> str | None:
    cand = os.environ.get("PG_BIN")
    if cand and os.path.isfile(os.path.join(cand, "initdb")):
        return cand
    found = shutil.which("initdb")
    return os.path.dirname(os.path.realpath(found)) if found else None


def _lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def _run_arterial_batch(statements: list[str], *, enable_next_ast: bool = True) -> list[dict]:
    arterial = _find_arterial()
    load_lisp = str(REPO_ROOT / "load.lisp")
    flag = "t" if enable_next_ast else "nil"
    lines = [
        f"(load {_lisp_str(load_lisp)})",
        "(let ((db (asql.exec:open-db))",
        "      (asql.util:*sql-dialect* :postgres)",
        f"      (asql.sql:*pg-enable-next-ast* {flag}))",
        "  (flet ((cell->str (v)",
        "           (cond ((eq v :sql-null) \"__NULL__\")",
        "                 ((eq v t) \"t\")",
        "                 ((null v) \"f\")",
        "                 ((stringp v) v)",
        "                 (t (princ-to-string v))))",
        "         (esc (s)",
        "           (with-output-to-string (out)",
        "             (loop for ch across s do",
        "               (cond ((char= ch #\\\\) (write-string \"\\\\\\\\\" out))",
        "                     ((char= ch #\\Newline) (write-string \"\\\\n\" out))",
        "                     ((char= ch #\\Return) (write-string \"\\\\r\" out))",
        "                     ((char= ch #\\Tab) (write-string \"\\\\t\" out))",
        "                     (t (write-char ch out)))))))",
    ]
    for idx, sql in enumerate(statements):
        lines.append(
            f"    (handler-case"
            f"      (let* ((res (asql.exec:execute-sql db {_lisp_str(sql)}))"
            f"             (cols (asql.exec::exec-result-columns res))"
            f"             (rows (asql.exec::exec-result-rows res))"
            f"             (us (string (code-char 31)))"
            f"             (rs (string (code-char 30)))"
            f"             (cols-s (if cols (format nil \"~A~{{~A~A~}}\" (car cols) (loop for c in (cdr cols) collect us collect c)) \"\"))"
            f"             (row-strs (mapcar (lambda (r) (let ((ss (mapcar #'cell->str r))) (if ss (format nil \"~A~{{~A~A~}}\" (car ss) (loop for x in (cdr ss) collect us collect x)) \"\"))) rows))"
            f"             (rows-s (if row-strs (format nil \"~A~{{~A~A~}}\" (car row-strs) (loop for r in (cdr row-strs) collect rs collect r)) \"\")))"
            f"        (format t \"OK~C{idx}~C~A~C~A~%\" #\\Tab #\\Tab (esc cols-s) #\\Tab (esc rows-s)))"
            f"      (error (c)"
            f"        (let ((code (or (ignore-errors (asql.util:asql-error-code c)) \"ERR\")))"
            f"          (format t \"ERR~C{idx}~C~A~C~A~%\" #\\Tab #\\Tab code #\\Tab (esc (princ-to-string c))))))"
        )
    lines.append("    ))")

    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write("\n".join(lines) + "\n")
        script_path = tf.name
    try:
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        env["ASQL_DIALECT"] = "pg"
        proc = subprocess.run(
            [arterial, "run", script_path],
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
        if proc.returncode != 0:
            raise AssertionError(
                f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
            )
    finally:
        try:
            os.unlink(script_path)
        except OSError:
            pass

    def _unesc(s: str) -> str:
        out = []
        i = 0
        while i < len(s):
            if s[i] == "\\" and i + 1 < len(s):
                nxt = s[i + 1]
                if nxt == "n":
                    out.append("\n")
                elif nxt == "r":
                    out.append("\r")
                elif nxt == "t":
                    out.append("\t")
                else:
                    out.append(nxt)
                i += 2
            else:
                out.append(s[i])
                i += 1
        return "".join(out)

    results: list[dict] = []
    for raw_line in proc.stdout.split("\n"):
        parts = raw_line.split("\t", 3)
        if parts[0] == "OK":
            cols_raw = _unesc(parts[2])
            rows_raw = _unesc(parts[3]) if len(parts) > 3 else ""
            cols = cols_raw.split("\x1f") if cols_raw else []
            rows: list[list[str | None]] = []
            if rows_raw:
                for r in rows_raw.split("\x1e"):
                    cells = [None if c == "__NULL__" else c for c in r.split("\x1f")]
                    rows.append(cells)
            results.append({"sqlstate": None, "columns": cols, "rows": rows})
        elif parts[0] == "ERR":
            results.append({
                "sqlstate": parts[2],
                "error_message": _unesc(parts[3]) if len(parts) > 3 else "",
                "columns": [],
                "rows": [],
            })
    if len(results) != len(statements):
        raise AssertionError(
            f"Expected {len(statements)} results, got {len(results)}\nSTDOUT:\n{proc.stdout}"
        )
    return results


def _run_pg_batch(statements: list[str]) -> list[dict]:
    pg_bin = _find_pg_bin()
    if pg_bin is None:
        raise unittest.SkipTest("PG_BIN / PostgreSQL 17.12 not available")
    env = os.environ.copy()
    pg_lib = os.environ.get("PG_LIB")
    if pg_lib:
        prev = env.get("LD_LIBRARY_PATH", "")
        env["LD_LIBRARY_PATH"] = f"{pg_lib}:{prev}" if prev else pg_lib
    with tempfile.TemporaryDirectory() as tmp:
        data_dir = os.path.join(tmp, "pgdata")
        subprocess.run(
            [os.path.join(pg_bin, "initdb"), "-D", data_dir, "-U", "postgres", "--auth=trust", "--no-locale", "-E", "UTF8"],
            env=env,
            capture_output=True,
            text=True,
            check=True,
            timeout=30,
        )
        pg_ctl = os.path.join(pg_bin, "pg_ctl")
        log_path = os.path.join(tmp, "pg.log")
        subprocess.run(
            [pg_ctl, "-D", data_dir, "-l", log_path, "-o", f"-k {tmp} -h ''", "start"],
            env=env,
            capture_output=True,
            text=True,
            check=True,
            timeout=30,
        )
        try:
            psql = os.path.join(pg_bin, "psql")
            results: list[dict] = []
            for sql in statements:
                proc = subprocess.run(
                    [psql, "-h", tmp, "-U", "postgres", "-d", "postgres", "-v", "ON_ERROR_STOP=1", "-P", "null=__NULL__", "-A", "-t", "-F", "\x1f", "-c", sql],
                    env=env,
                    capture_output=True,
                    text=True,
                    timeout=30,
                )
                if proc.returncode != 0:
                    results.append({"sqlstate": "ERR", "error_message": proc.stderr.strip(), "rows": []})
                else:
                    rows: list[list[str | None]] = []
                    out = proc.stdout
                    if out.endswith("\n"):
                        out = out[:-1]
                    if out:
                        for line in out.split("\n"):
                            rows.append([None if c == "__NULL__" else c for c in line.split("\x1f")])
                    results.append({"sqlstate": None, "rows": rows})
            return results
        finally:
            subprocess.run(
                [pg_ctl, "-D", data_dir, "stop", "-m", "immediate"],
                env=env,
                capture_output=True,
                text=True,
                timeout=15,
            )


def _norm_cell(c: str | None) -> str | None:
    if c is None:
        return None
    # Compare JSON text semantically when both sides look like JSON objects/arrays
    if (c.startswith("{") and c.endswith("}")) or (c.startswith("[") and c.endswith("]")):
        try:
            return json.dumps(json.loads(c), sort_keys=True, separators=(",", ":"))
        except Exception:
            return c
    return c


class TestW28S100TvfLateral(unittest.TestCase):
    def test_tvf_and_lateral_parity_with_pg17(self) -> None:
        setup = [
            "CREATE TABLE items (id INT PRIMARY KEY, name TEXT, arr INT[], doc JSONB)",
            "CREATE TABLE empty_t (id INT)",
            "INSERT INTO items VALUES "
            "(1, 'boot', '{10,20}'::int[], '{\"k1\":1,\"k2\":\"v2\",\"arr\":[100,200]}'), "
            "(2, 'sync', '{}'::int[], '{\"k1\":2,\"k3\":null,\"arr\":[\"x\"]}')",
        ]
        queries = [
            # generate_series & unnest
            "SELECT * FROM generate_series(1, 3)",
            "SELECT * FROM unnest('{1,2,3}'::int[]) WITH ORDINALITY AS u(v, ord)",
            "SELECT * FROM unnest('{1,2}'::int[], '{a,b,c}'::text[]) AS u(a, b)",
            # json_* TVFs
            "SELECT * FROM json_each('{\"a\":1,\"b\":\"two\"}') ORDER BY key",
            "SELECT * FROM json_each_text('{\"a\":1,\"b\":\"two\"}') ORDER BY key",
            "SELECT * FROM json_array_elements('[1,\"two\",null]') WITH ORDINALITY AS e(v, ord)",
            "SELECT * FROM json_array_elements_text('[1,\"two\",null]')",
            "SELECT * FROM json_object_keys('{\"x\":1,\"y\":2}') AS t(k) ORDER BY k",
            "SELECT * FROM json_to_record('{\"a\":1,\"b\":\"hi\"}') AS x(a INT, b TEXT)",
            "SELECT * FROM json_to_recordset('[{\"a\":1,\"b\":\"x\"},{\"a\":2,\"b\":\"y\"}]') AS x(a INT, b TEXT)",
            "SELECT id, name FROM json_populate_record(NULL::items, '{\"id\":9,\"name\":\"p\"}')",
            "SELECT id, name FROM json_populate_record(NULL::public.items, '{\"id\":9,\"name\":\"p\"}')",
            "SELECT id, name FROM json_populate_recordset(NULL::items, '[{\"id\":9,\"name\":\"p\"},{\"id\":10,\"name\":\"q\"}]')",
            # jsonb_* TVFs
            "SELECT * FROM jsonb_each('{\"a\":1,\"b\":\"two\"}') ORDER BY key",
            "SELECT * FROM jsonb_each_text('{\"a\":1,\"b\":\"two\"}') ORDER BY key",
            "SELECT * FROM jsonb_array_elements('[1,\"two\",null]')",
            "SELECT * FROM jsonb_array_elements_text('[1,\"two\",null]')",
            "SELECT * FROM jsonb_object_keys('{\"x\":1,\"y\":2}') AS t(k) ORDER BY k",
            "SELECT * FROM jsonb_to_record('{\"a\":1,\"b\":\"hi\"}') AS x(a INT, b TEXT)",
            "SELECT * FROM jsonb_to_recordset('[{\"a\":1,\"b\":\"x\"},{\"a\":2,\"b\":\"y\"}]') AS x(a INT, b TEXT)",
            "SELECT id, name FROM jsonb_populate_record(NULL::items, '{\"id\":9,\"name\":\"p\"}')",
            "SELECT id, name FROM jsonb_populate_recordset(NULL::items, '[{\"id\":9,\"name\":\"p\"},{\"id\":10,\"name\":\"q\"}]')",
            # LATERAL subqueries & TVFs
            "SELECT i.id, x.v FROM items i CROSS JOIN LATERAL (SELECT i.id * 10 AS v) x ORDER BY i.id",
            "SELECT i.id, x.v FROM items i, LATERAL (SELECT i.id + 100 AS v) x ORDER BY i.id",
            "SELECT i.id, x.v FROM items i LEFT JOIN LATERAL (SELECT i.id * 10 AS v) x ON i.id = 1 ORDER BY i.id",
            "SELECT i.id, x.v FROM items i LEFT JOIN LATERAL (SELECT i.id * 10 AS v WHERE i.id = 1) x ON true ORDER BY i.id",
            "SELECT i.id, g.v, g.ord FROM items i, LATERAL generate_series(1, i.id) WITH ORDINALITY AS g(v, ord) ORDER BY i.id, g.ord",
            "SELECT e.id, x.v FROM empty_t e CROSS JOIN LATERAL (SELECT e.id + 1 AS v) x",
            "SELECT e.id, x.v FROM empty_t e LEFT JOIN LATERAL (SELECT e.id + 1 AS v) x ON true",
            # Astra P1 #2: empty left + erroring lateral RHS must not evaluate RHS
            "SELECT e.id, g.v FROM empty_t e CROSS JOIN LATERAL generate_series(1, 1 / COALESCE(e.id, 0)) AS g(v)",
            # Astra P1 #3: USING and NATURAL on LATERAL joins
            "SELECT id, v FROM items i INNER JOIN LATERAL (SELECT i.id AS id, i.id * 10 AS v) x USING (id) ORDER BY id",
            "SELECT id, v FROM items i NATURAL JOIN LATERAL (SELECT i.id AS id, i.id * 10 AS v) x ORDER BY id",
            # Astra P2 #6: RIGHT JOIN uncorrelated TVF is valid in PG 17.12
            "SELECT e.id, g.v FROM empty_t e RIGHT JOIN generate_series(1, 2) AS g(v) ON TRUE ORDER BY g.v",
            # s10_09 / s10_10 style joins
            "SELECT i.id, jb.key, jb.value FROM items i, jsonb_each(i.doc) jb, json_each(i.doc::json) j WHERE jb.key = j.key ORDER BY i.id, jb.key",
            "SELECT i.id, ae.elem, ae.ord FROM items i, json_array_elements((i.doc->'arr')::json) WITH ORDINALITY AS ae(elem, ord) ORDER BY i.id, ae.ord",
            # s10_08 row_to_json(subquery_alias) + Astra P2 #7 strict NULL pretty arg
            "SELECT t.id, row_to_json(t) AS rj FROM (SELECT id, name FROM items ORDER BY id) t",
            "SELECT row_to_json(t, NULL::boolean) AS rj FROM (SELECT id, name FROM items WHERE id = 1) t",
        ]
        all_stmts = setup + queries
        art_res = _run_arterial_batch(all_stmts, enable_next_ast=True)
        for i in range(len(setup)):
            self.assertIsNone(art_res[i]["sqlstate"], f"setup[{i}] failed: {art_res[i]}")

        pg_res = _run_pg_batch(all_stmts)
        for i in range(len(setup)):
            self.assertIsNone(pg_res[i]["sqlstate"], f"pg setup[{i}] failed: {pg_res[i]}")

        for qidx, sql in enumerate(queries):
            a = art_res[len(setup) + qidx]
            p = pg_res[len(setup) + qidx]
            self.assertIsNone(a["sqlstate"], f"arterial failed on {sql}: {a}")
            self.assertIsNone(p["sqlstate"], f"pg failed on {sql}: {p}")
            a_rows = [[_norm_cell(c) for c in r] for r in a["rows"]]
            p_rows = [[_norm_cell(c) for c in r] for r in p["rows"]]
            self.assertEqual(a_rows, p_rows, f"Mismatch on query:\n  {sql}\narterial: {a['rows']}\npg17:     {p['rows']}")

    def test_tvf_error_codes(self) -> None:
        stmts = [
            "CREATE TABLE err_items (id INT, name TEXT)",
            "SELECT * FROM json_to_record('{\"a\":1}')",
            "SELECT * FROM json_populate_record(NULL::no_such_tbl, '{\"a\":1}')",
            # Astra P2 #5: redundant explicit column definition list on populate_record
            "SELECT * FROM json_populate_record(NULL::err_items, '{\"id\":1}') AS r(id INT, name TEXT)",
            "SELECT * FROM json_each('[1,2]')",
            "SELECT * FROM json_array_elements('{\"a\":1}')",
            "SELECT * FROM json_object_keys('[1,2]')",
            "SELECT * FROM json_each('{\"a\":1}') AS e(k, v, extra)",
            # Astra P2 #6: correlated RIGHT JOIN LATERAL must still raise 42P10
            "SELECT e.id, g.v FROM err_items e RIGHT JOIN LATERAL generate_series(1, e.id) AS g(v) ON TRUE",
        ]
        expected_codes = [None, "42601", "42704", "42601", "22023", "22023", "22023", "42P10", "42P10"]
        res = _run_arterial_batch(stmts, enable_next_ast=True)
        for sql, exp, got in zip(stmts, expected_codes, res):
            self.assertEqual(got["sqlstate"], exp, f"Expected {exp} for {sql}, got {got}")


if __name__ == "__main__":
    unittest.main()
