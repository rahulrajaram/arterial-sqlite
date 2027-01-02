"""Wave 38 Slice S173: PG INSERT trailing default-column padding.

Covers:
1. Direct tests of asql.exec::validate-insert-values-arity and
   asql.exec::insert-candidate-rows in :postgres dialect when the column
   target list is omitted and fewer expressions than table columns (at least 1)
   are supplied:
   - fast path (single-row literals, no DEFAULT/generated columns) pads with NULL
   - general path (tables with DEFAULT expressions and/or multi-row VALUES) fills
     trailing columns with their DEFAULT expressions (or NULL when no default)
   - explicit target column list with fewer values still raises SQLSTATE 42601
   - more values than columns still raises SQLSTATE 42601
   - 0 values (non-DEFAULT VALUES) still raises SQLSTATE 42601
2. End-to-end multi-row execute-sql tests matching wave37 PG regression shapes
   (foreign_key.sql:1250 and default-padded tables).
3. SQLite dialect preservation: strict column-count check (42601 on fewer or
   more values) is preserved when *sql-dialect* = :sqlite.

Note: single-row execute-sql INSERTs additionally require the 1-line fix in
src/exec/engine-ddl-core.lisp:1296-1301 (owned by S174) to delegate to
validate-insert-values-arity.
"""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = "/fast/tmp/arterial-c56/arterial"


def _find_arterial() -> str:
    bin_path = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial")
    if not bin_path and os.path.exists(DEFAULT_ARTERIAL):
        bin_path = DEFAULT_ARTERIAL
    if not bin_path:
        raise unittest.SkipTest("ARTERIAL_BIN not set and arterial not on PATH")
    return bin_path


def _run_lisp(body: str, dialect: str = "pg") -> str:
    arterial = _find_arterial()
    load_lisp = str(REPO_ROOT / "load.lisp")
    escaped_load = load_lisp.replace("\\", "\\\\").replace('"', '\\"')
    script = f'(load "{escaped_load}")\n{body}\n'
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(script)
        script_path = tf.name
    try:
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        env["ASQL_DIALECT"] = dialect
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
        return proc.stdout
    finally:
        try:
            os.unlink(script_path)
        except OSError:
            pass


def _parse_kv_lines(out: str) -> dict[str, str]:
    res: dict[str, str] = {}
    for line in out.splitlines():
        if line.startswith("KV\t"):
            _, key, val = line.split("\t", 2)
            res[key] = val
    return res


def _lisp_escape(s: str) -> str:
    return s.replace("\\", "\\\\").replace('"', '\\"')


class TestPgW38S173EngineInsertPad(unittest.TestCase):
    def _eval_queries(self, queries: list[str], dialect: str = "pg") -> dict[str, str]:
        asql_dialect = ":postgres" if dialect == "pg" else ":sqlite"
        query_forms = "\n".join(
            f"""  (handler-case
      (let ((res (asql.exec:execute-sql db "{_lisp_escape(q)}")))
        (format t "KV~Cq~D~COK:~S~%" #\\Tab {i} #\\Tab
                (if (asql.exec::exec-result-p res)
                    (asql.exec::exec-result-rows res)
                    nil)))
    (asql.util:asql-error (e)
      (format t "KV~Cq~D~CERR:~A~%" #\\Tab {i} #\\Tab (asql.util:asql-error-code e))))"""
            for i, q in enumerate(queries)
        )
        body = f"""(let* ((asql.util:*sql-dialect* {asql_dialect})
       (db (asql.exec:open-db)))
{query_forms})"""
        return _parse_kv_lines(_run_lisp(body, dialect=dialect))

    def test_direct_arity_and_candidate_rows_pg(self) -> None:
        body = """(let* ((asql.util:*sql-dialect* :postgres)
       (db (asql.exec:open-db)))
  (asql.exec:execute-sql db "CREATE TABLE dflt (i int, x text DEFAULT 'def', f float DEFAULT 123.456)")
  (asql.exec:execute-sql db "CREATE TABLE plain (a int, b int, c int, d int)")
  (let ((dflt-tbl (asql.exec::find-table db "dflt"))
        (plain-tbl (asql.exec::find-table db "plain")))
    (flet ((check-cand (label sql tbl)
             (handler-case
                 (let* ((stmt (asql.sql:parse-sql sql))
                        (idxs (asql.exec::resolve-insert-columns tbl (asql.sql:stmt-insert-columns stmt))))
                   (asql.exec::validate-insert-values-arity stmt (length idxs))
                   (let ((rows (asql.exec::insert-candidate-rows db stmt tbl idxs nil)))
                     (format t "KV~C~A~COK:~S~%" #\\Tab label #\\Tab
                             (mapcar (lambda (r)
                                       (map 'list (lambda (v)
                                                    (if (eq v asql.exec::+sql-null+) :null v))
                                            r))
                                     rows))))
               (asql.util:asql-error (e)
                 (format t "KV~C~A~CERR:~A~%" #\\Tab label #\\Tab (asql.util:asql-error-code e))))))
      ;; Single-row short literal with DEFAULTs (general path)
      (check-cand "dflt_2" "INSERT INTO dflt VALUES (1, 'bruce')" dflt-tbl)
      ;; Single-row short literal with multiple trailing DEFAULTs
      (check-cand "dflt_1" "INSERT INTO dflt VALUES (7)" dflt-tbl)
      ;; Single-row short literal without DEFAULTs (fast path)
      (check-cand "plain_1" "INSERT INTO plain VALUES (1)" plain-tbl)
      (check-cand "plain_2" "INSERT INTO plain VALUES (1, 2)" plain-tbl)
      ;; Multi-row equal-width short literals with DEFAULTs
      (check-cand "dflt_multi" "INSERT INTO dflt VALUES (1, 'a'), (2, 'b')" dflt-tbl)
      ;; Multi-row mixed-width short literals MUST fail 42601
      (check-cand "dflt_mixed" "INSERT INTO dflt VALUES (1), (2, 'b')" dflt-tbl)
      ;; Explicit column list with fewer values MUST fail 42601
      (check-cand "explicit_short" "INSERT INTO dflt (i, x, f) VALUES (1, 'bruce')" dflt-tbl)
      ;; More values than columns MUST fail 42601
      (check-cand "too_many" "INSERT INTO dflt VALUES (1, 'bruce', 2.0, 99)" dflt-tbl)
      (check-cand "plain_too_many" "INSERT INTO plain VALUES (1, 2, 3, 4, 5)" plain-tbl)
      ;; Explicit column list with matching count succeeds and defaults omitted col
      (check-cand "explicit_match" "INSERT INTO dflt (i, x) VALUES (9, 'ok')" dflt-tbl)
      ;; Default keyword combined with omitted trailing col
      (check-cand "default_kw" "INSERT INTO dflt VALUES (3, DEFAULT)" dflt-tbl))))"""
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["dflt_2"], 'OK:((1 "bruce" 123.456d0))')
        self.assertEqual(kv["dflt_1"], 'OK:((7 "def" 123.456d0))')
        self.assertEqual(kv["plain_1"], "OK:((1 :NULL :NULL :NULL))")
        self.assertEqual(kv["plain_2"], "OK:((1 2 :NULL :NULL))")
        self.assertEqual(kv["dflt_multi"], 'OK:((1 "a" 123.456d0) (2 "b" 123.456d0))')
        self.assertEqual(kv["dflt_mixed"], "ERR:42601")
        self.assertEqual(kv["explicit_short"], "ERR:42601")
        self.assertEqual(kv["too_many"], "ERR:42601")
        self.assertEqual(kv["plain_too_many"], "ERR:42601")
        self.assertEqual(kv["explicit_match"], 'OK:((9 "ok" 123.456d0))')
        self.assertEqual(kv["default_kw"], 'OK:((3 "def" 123.456d0))')

    def test_zero_values_rejected_pg(self) -> None:
        body = """(let* ((asql.util:*sql-dialect* :postgres)
       (stmt (asql.sql::make-stmt-insert :table "t" :columns nil :rows (list nil) :default-values nil)))
  (handler-case
      (progn
        (asql.exec::validate-insert-values-arity stmt 3)
        (format t "KV~Czero~COK~%" #\\Tab #\\Tab))
    (asql.util:asql-error (e)
      (format t "KV~Czero~CERR:~A~%" #\\Tab #\\Tab (asql.util:asql-error-code e)))))"""
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["zero"], "ERR:42601")

    def test_multirow_execute_sql_pg(self) -> None:
        queries = [
            "CREATE TABLE fk_np (a int, b int, c int, d int)",
            "INSERT INTO fk_np VALUES (500, 501), (1500, 1501), (2500, 2502), (2501, 2503)",
            "SELECT a, b, c, d FROM fk_np ORDER BY a",
            "CREATE TABLE dflt (i int, x text DEFAULT 'def', f float DEFAULT 123.456)",
            "INSERT INTO dflt VALUES (1, 'bruce'), (2, 'alice')",
            "SELECT i, x, f FROM dflt ORDER BY i",
            "INSERT INTO dflt (i, x, f) VALUES (3, 'c'), (4, 'd')",
            "INSERT INTO dflt VALUES (5, 'e', 1.0, 99), (6, 'f', 2.0, 99)",
            "INSERT INTO dflt VALUES (1), (2, 'b')",
        ]
        kv = self._eval_queries(queries, dialect="pg")
        self.assertTrue(kv["q0"].startswith("OK:"))
        self.assertTrue(kv["q1"].startswith("OK:"))
        self.assertIn("500 501", kv["q2"])
        self.assertIn("2501 2503", kv["q2"])
        self.assertTrue(kv["q3"].startswith("OK:"))
        self.assertTrue(kv["q4"].startswith("OK:"))
        self.assertEqual(kv["q5"], 'OK:((1 "bruce" 123.456d0) (2 "alice" 123.456d0))')
        self.assertEqual(kv["q6"], "ERR:42601")
        self.assertEqual(kv["q7"], "ERR:42601")
        self.assertEqual(kv["q8"], "ERR:42601")

    def test_on_conflict_invalid_target_sqlstate_pg(self) -> None:
        queries = [
            "CREATE TABLE ct (a int, b text)",
            "INSERT INTO ct VALUES (1, 'x') ON CONFLICT (a) DO NOTHING",
        ]
        kv = self._eval_queries(queries, dialect="pg")
        self.assertTrue(kv["q0"].startswith("OK:"))
        self.assertEqual(kv["q1"], "ERR:42P10")

    def test_sqlite_strict_column_count_preserved(self) -> None:
        queries = [
            "CREATE TABLE dflt (i int, x text DEFAULT 'def', f float DEFAULT 123.456)",
            "INSERT INTO dflt VALUES (1, 'bruce')",
            "INSERT INTO dflt VALUES (1, 'bruce'), (2, 'alice')",
            "INSERT INTO dflt (i, x, f) VALUES (1, 'bruce')",
            "INSERT INTO dflt VALUES (1, 'bruce', 1.0, 99)",
        ]
        kv = self._eval_queries(queries, dialect="sqlite")
        self.assertTrue(kv["q0"].startswith("OK:"))
        self.assertEqual(kv["q1"], "ERR:42601")
        self.assertEqual(kv["q2"], "ERR:42601")
        self.assertEqual(kv["q3"], "ERR:42601")
        self.assertEqual(kv["q4"], "ERR:42601")


if __name__ == "__main__":
    unittest.main()
