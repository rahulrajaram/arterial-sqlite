#!/usr/bin/env python3
"""Wave 34 Slice S135: Zero-column SELECT parser unlock end-to-end tests.

Verifies that after removing the `%pg-zero-col-query-p` parser gate:
  - PG mode parses and executes zero-column SELECT / SETOP / WITH queries
    end-to-end with zero columns, expected row counts, and `SELECT N` tags.
  - SQLite mode still rejects empty SELECT with 42601 (syntax error).
"""
from __future__ import annotations

import os
import pathlib
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


def _eval_lisp(body: str) -> str:
    env = os.environ.copy()
    env.pop("ASQL_MODE", None)
    loader = str(REPO_ROOT / "load.lisp")
    script = f'(load "{loader}")\n{body}\n'
    base_tmp = os.environ.get("TMPDIR") or "/fast/tmp"
    if not os.path.isdir(base_tmp):
        base_tmp = tempfile.gettempdir()
    fd, path = tempfile.mkstemp(prefix="asql_w34_s135_", suffix=".lisp", dir=base_tmp)
    try:
        with os.fdopen(fd, "w", encoding="utf-8") as fh:
            fh.write(script)
        proc = subprocess.run(
            [ARTERIAL_BIN, path],
            env=env,
            capture_output=True,
            text=True,
            timeout=30,
        )
    finally:
        try:
            os.unlink(path)
        except OSError:
            pass
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial failed (rc={proc.returncode}):\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


class TestPgW34S135ZeroCol(unittest.TestCase):
    def test_pg_zero_col_parse_and_exec_end_to_end(self) -> None:
        cases = [
            ("select", "SELECT", 1, "SELECT 1"),
            ("where_false", "SELECT WHERE false", 0, "SELECT 0"),
            ("union", "SELECT UNION SELECT", 1, "SELECT 1"),
            ("union_all", "SELECT UNION ALL SELECT", 2, "SELECT 2"),
            ("intersect", "SELECT INTERSECT SELECT", 1, "SELECT 1"),
            ("except", "SELECT EXCEPT SELECT", 0, "SELECT 0"),
            (
                "from_gs_union_all",
                "SELECT FROM generate_series(1,5) UNION ALL SELECT FROM generate_series(1,3)",
                8,
                "SELECT 8",
            ),
            (
                "cte_union",
                "WITH cte AS MATERIALIZED (SELECT s FROM generate_series(1,5) s) "
                "SELECT FROM cte UNION SELECT FROM cte",
                1,
                "SELECT 1",
            ),
        ]
        probe_lines = []
        for key, sql, _, _ in cases:
            esc = sql.replace("\\", "\\\\").replace('"', '\\"')
            probe_lines.append(
                f'(let* ((stmt (asql.sql:parse-sql "{esc}"))'
                f'       (res (asql.exec::exec-statement db stmt nil)))'
                f'  (format t "RES:{key}=ncols=~D nrows=~D cmd=~A tag=~A~%"'
                f'          (length (asql.exec::exec-result-columns res))'
                f'          (length (asql.exec::exec-result-rows res))'
                f'          (if (asql.exec::exec-result-command-p res) "T" "NIL")'
                f'          (asql.pgwire::pg-result-tag-for res)))'
            )
        body = (
            '(let ((asql.util::*sql-dialect* :postgres)'
            '      (db (asql.exec:open-db ":memory:")))\n'
            + "\n".join(probe_lines)
            + '\n)'
        )
        out = _eval_lisp(body)
        got = {}
        for line in out.splitlines():
            if line.startswith("RES:"):
                k, v = line[4:].split("=", 1)
                got[k] = v
        for key, sql, nrows, tag in cases:
            self.assertEqual(
                got.get(key),
                f"ncols=0 nrows={nrows} cmd=NIL tag={tag}",
                f"unexpected result for {sql!r}",
            )

    def test_sqlite_empty_select_still_42601(self) -> None:
        body = """
(let ((asql.util::*sql-dialect* :sqlite))
  (dolist (sql '("SELECT" "SELECT FROM t" "SELECT UNION SELECT"))
    (handler-case
        (progn
          (asql.sql:parse-sql sql)
          (format t "ERR:~A=OK~%" sql))
      (asql.util::sql-syntax-error ()
        (format t "ERR:~A=42601~%" sql))
      (asql.util::sql-unsupported-error ()
        (format t "ERR:~A=0A000~%" sql)))))
"""
        out = _eval_lisp(body)
        got = {}
        for line in out.splitlines():
            if line.startswith("ERR:"):
                k, v = line[4:].split("=", 1)
                got[k] = v
        for sql in ("SELECT", "SELECT FROM t", "SELECT UNION SELECT"):
            self.assertEqual(got.get(sql), "42601", f"expected 42601 for SQLite {sql!r}")


if __name__ == "__main__":
    unittest.main()
