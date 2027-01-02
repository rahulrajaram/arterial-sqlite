"""Wave 35 Slice S145: PostgreSQL VALUES column cast-type propagation.

Covers:
1. Propagates unambiguous explicit CAST types (::interval, ::date, ::timestamp,
   ::timestamptz, ::int, etc.) from typed rows to uncast string literals in the
   same VALUES column (PG dialect only).
2. Does not propagate when casts in a column conflict on base type.
3. Falls back to typmod-free canonical base type when typmods differ within the
   same base type (e.g. varchar(2) vs varchar(5)), avoiding wrong truncation.
4. Invalid uncast string literal raises PG cast error (e.g. 22007 for interval).
5. Multi-column VALUES propagate each column independently.
6. Window moving aggregate over mixed cast/uncast interval VALUES rows.
7. SQLite dialect behavior is preserved (no PG cast propagation).
"""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent


def _find_arterial() -> str:
    bin_path = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial")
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
            timeout=30,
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


class TestPgW35S145Select(unittest.TestCase):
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
        body = f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* {asql_dialect}))
{query_forms})"""
        return _parse_kv_lines(_run_lisp(body, dialect=dialect))

    def test_values_cast_propagation_pg(self) -> None:
        queries = [
            # Interval canonicalization propagated to uncast string literal
            "SELECT x FROM (VALUES (NULL::interval), ('24 hours'), ('1 day 120 mins')) t(x)",
            # Date cast propagation
            "SELECT x FROM (VALUES (NULL::date), ('2020-01-02')) t(x)",
            # Timestamp cast propagation
            "SELECT x FROM (VALUES (NULL::timestamp), ('2020-01-02 03:04:05')) t(x)",
            # Int cast propagation to numeric string literal
            "SELECT x FROM (VALUES (1::int), ('42')) t(x)",
            # Multi-column independence: col 0 coerced, col 1 untouched
            "SELECT a, b FROM (VALUES (NULL::interval, '24 hours'), ('24 hours', '1 day 120 mins')) t(a, b)",
            # Conflicting base types do not propagate cast
            "SELECT x FROM (VALUES (1::int), ('2'::text), ('foo')) t(x)",
            # Differing typmods fall back to canonical base type (no wrong truncation)
            "SELECT x FROM (VALUES ('ab'::varchar(2)), ('abcd'::varchar(5)), ('12345')) t(x)",
            # Invalid uncast interval literal raises 22007 under propagated cast
            "SELECT x FROM (VALUES (NULL::interval), ('not-an-interval')) t(x)",
        ]
        res = self._eval_queries(queries, dialect="pg")
        self.assertEqual(res["q0"], 'OK:((:SQL-NULL) ("24:00:00") ("1 day 02:00:00"))')
        self.assertEqual(res["q1"], 'OK:((:SQL-NULL) ("2020-01-02"))')
        self.assertEqual(res["q2"], 'OK:((:SQL-NULL) ("2020-01-02 03:04:05"))')
        self.assertEqual(res["q3"], "OK:((1) (42))")
        self.assertEqual(
            res["q4"],
            'OK:((:SQL-NULL "24 hours") ("24:00:00" "1 day 120 mins"))',
        )
        self.assertEqual(res["q5"], 'OK:((1) ("2") ("foo"))')
        self.assertEqual(res["q6"], 'OK:(("ab") ("abcd") ("12345"))')
        self.assertEqual(res["q7"], "ERR:22007")

    def test_values_interval_window_shape_pg(self) -> None:
        query = (
            "SELECT x, "
            "avg(x) OVER(ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING) AS curr_next_avg, "
            "sum(x) OVER(ROWS BETWEEN CURRENT ROW AND 1 FOLLOWING) AS curr_next_sum "
            "FROM (VALUES (NULL::interval), ('infinity'::interval), ('6 days'), ('7 days'::interval)) v(x)"
        )
        res = self._eval_queries([query], dialect="pg")
        self.assertEqual(
            res["q0"],
            'OK:((:SQL-NULL "infinity" "infinity") '
            '("infinity" "infinity" "infinity") '
            '("6 days" "6 days 12:00:00" "13 days") '
            '("7 days" "7 days" "7 days"))',
        )

    def test_values_sqlite_preserved(self) -> None:
        query = "SELECT column1 FROM (VALUES (NULL), ('24 hours'), ('1 day 120 mins'))"
        res = self._eval_queries([query], dialect="sqlite")
        self.assertEqual(res["q0"], 'OK:((:SQL-NULL) ("24 hours") ("1 day 120 mins"))')


if __name__ == "__main__":
    unittest.main()
