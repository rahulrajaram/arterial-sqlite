#!/usr/bin/env python3
"""Regression tests for Slice S52: PostgreSQL 17.12 window function parity."""

from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""


def run_lisp(
    form: str,
    dialect: str = "pg",
    timeout: int = 30,
) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env.pop("ASQL_MODE", None)
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_DIALECT"] = dialect
    load_path = str(REPO_ROOT / "load.lisp")
    expr = f'(load "{load_path}") {form}'
    return subprocess.run(
        [DEFAULT_ARTERIAL, "eval", "-p", expr],
        text=True,
        capture_output=True,
        cwd=str(REPO_ROOT),
        env=env,
        timeout=timeout,
    )


def lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def run_batch(
    setup_sqls: list[str],
    queries: list[str],
    dialect: str = "pg",
) -> list[dict[str, object]]:
    """Run SETUP_SQLS then each query in QUERIES inside one :memory: DB.

    Returns a list of dicts: {"ok": True, "cols": [...], "rows": [...]}
    or {"ok": False, "code": "...", "msg": "..."}.
    """
    kw = ":postgres" if dialect == "pg" else ":sqlite"
    setup_forms = "\n".join(f"  (asql.exec:execute-sql db {lisp_str(s)})" for s in setup_sqls)
    query_list = " ".join(lisp_str(q) for q in queries)
    form = f"""
(let ((asql.util:*sql-dialect* {kw})
      (db (asql.exec:open-db ":memory:")))
{setup_forms}
  (dolist (q (list {query_list}))
    (handler-case
        (let* ((res (asql.exec:execute-sql db q))
               (cols (asql.exec::exec-result-columns res))
               (rows (asql.exec::exec-result-rows res)))
          (princ "OK|")
          (let ((first t))
            (map nil (lambda (c)
                       (unless first (princ #\\Tab))
                       (setq first nil)
                       (princ c))
                 cols))
          (princ "|")
          (let ((rfirst t))
            (dolist (r rows)
              (unless rfirst (princ ";"))
              (setq rfirst nil)
              (let ((cfirst t))
                (map nil (lambda (v)
                           (unless cfirst (princ ","))
                           (setq cfirst nil)
                           (if (asql.exec::sql-null-p v)
                               (princ "NULL")
                               (princ v)))
                     r))))
          (terpri))
      (asql.util:asql-error (e)
        (princ "ERR|")
        (princ (asql.util:asql-error-code e))
        (princ "|")
        (princ (substitute #\\Space #\\Newline (asql.util:asql-error-message e)))
        (terpri))
      (error (e)
        (princ "ERR|OTHER|")
        (princ (substitute #\\Space #\\Newline (princ-to-string e)))
        (terpri))))
  (asql.exec:close-db db))
"""
    res = run_lisp(form, dialect=dialect)
    if res.returncode != 0:
        raise AssertionError(
            f"run_lisp failed (rc={res.returncode})\nstdout={res.stdout}\nstderr={res.stderr}"
        )
    out: list[dict[str, object]] = []
    for line in res.stdout.splitlines():
        if line.startswith("OK|"):
            _, cols_s, rows_s = line.split("|", 2)
            cols = cols_s.split("\t") if cols_s else []
            rows = [r.split(",") for r in rows_s.split(";")] if rows_s else []
            out.append({"ok": True, "cols": cols, "rows": rows})
        elif line.startswith("ERR|"):
            _, code, msg = line.split("|", 2)
            out.append({"ok": False, "code": code, "msg": msg})
    if len(out) != len(queries):
        raise AssertionError(
            f"expected {len(queries)} result lines, got {len(out)}\nstdout={res.stdout!r}\nstderr={res.stderr!r}"
        )
    return out


EMPSALARY_SETUP = [
    "CREATE TABLE empsalary (depname varchar, empno bigint, salary int, enroll_date date)",
    """INSERT INTO empsalary VALUES
       ('develop', 10, 5200, '2007-08-01'),
       ('sales', 1, 5000, '2006-10-01'),
       ('personnel', 5, 3500, '2007-12-10'),
       ('sales', 4, 4800, '2007-08-08'),
       ('personnel', 2, 3900, '2006-12-23'),
       ('develop', 7, 4200, '2008-01-01'),
       ('develop', 9, 4500, '2008-01-01'),
       ('sales', 3, 4800, '2007-08-01'),
       ('develop', 8, 6000, '2006-10-01'),
       ('develop', 11, 5200, '2007-08-15')""",
]

NUMERICS_SETUP = [
    "CREATE TABLE numerics (id int, f_float4 float4, f_float8 float8, f_numeric numeric)",
    "INSERT INTO numerics VALUES (1, -3, -3, -3), (2, -1, -1, -1), (3, 0, 0, 0), (4, 1.1, 1.1, 1.1), (5, 2, 2, 2)",
]


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable",
)
class TestPgWindowParity(unittest.TestCase):
    def test_pg_default_window_column_names(self) -> None:
        queries = [
            (
                "SELECT "
                "SUM(salary) OVER (PARTITION BY depname), "
                "AVG(salary) OVER (PARTITION BY depname), "
                "COUNT(*) OVER (PARTITION BY depname), "
                "MIN(salary) OVER (PARTITION BY depname), "
                "MAX(salary) OVER (PARTITION BY depname), "
                "RANK() OVER w, "
                "DENSE_RANK() OVER w, "
                "ROW_NUMBER() OVER w, "
                "PERCENT_RANK() OVER w, "
                "CUME_DIST() OVER w, "
                "NTILE(2) OVER w, "
                "LAG(salary, 1) OVER w, "
                "LEAD(salary, 1) OVER w, "
                "FIRST_VALUE(salary) OVER w, "
                "LAST_VALUE(salary) OVER w, "
                "NTH_VALUE(salary, 1) OVER w "
                "FROM empsalary WINDOW w AS (PARTITION BY depname ORDER BY salary) LIMIT 1"
            ),
            (
                "SELECT SUM(salary) FILTER (WHERE salary > 4000), "
                "COUNT(*) FILTER (WHERE salary > 4000) FROM empsalary"
            ),
            (
                "SELECT sum(salary) OVER (PARTITION BY depname) AS dept_sum, "
                "rank() OVER w AS dept_rank "
                "FROM empsalary WINDOW w AS (PARTITION BY depname ORDER BY salary) LIMIT 1"
            ),
            "SELECT sum(salary) OVER () + 1 FROM empsalary LIMIT 1",
        ]
        results = run_batch(EMPSALARY_SETUP, queries, dialect="pg")
        self.assertTrue(results[0]["ok"], results[0])
        self.assertEqual(
            results[0]["cols"],
            [
                "sum",
                "avg",
                "count",
                "min",
                "max",
                "rank",
                "dense_rank",
                "row_number",
                "percent_rank",
                "cume_dist",
                "ntile",
                "lag",
                "lead",
                "first_value",
                "last_value",
                "nth_value",
            ],
        )
        self.assertTrue(results[1]["ok"], results[1])
        self.assertEqual(results[1]["cols"], ["sum", "count"])
        self.assertTrue(results[2]["ok"], results[2])
        self.assertEqual(results[2]["cols"], ["dept_sum", "dept_rank"])
        self.assertTrue(results[3]["ok"], results[3])
        self.assertEqual(results[3]["cols"], ["?column?"])

    def test_pg_named_window_in_order_by(self) -> None:
        queries = [
            # window.sql:34
            "SELECT depname, empno, salary, rank() OVER w FROM empsalary WINDOW w AS (PARTITION BY depname ORDER BY salary) ORDER BY rank() OVER w, empno",
            # unprojected window function in ORDER BY
            "SELECT depname, empno, salary FROM empsalary WINDOW w AS (PARTITION BY depname ORDER BY salary) ORDER BY rank() OVER w, empno",
            # compound expression wrapping window function in ORDER BY
            "SELECT empno, salary FROM empsalary WINDOW w AS (PARTITION BY depname ORDER BY salary) ORDER BY rank() OVER w + 1, empno",
            # ORDER BY referencing undefined window name (no WINDOW clause)
            "SELECT empno, salary FROM empsalary ORDER BY rank() OVER missing_win",
            # DISTINCT + ORDER BY referencing projected window function
            "SELECT DISTINCT depname, rank() OVER w FROM empsalary WINDOW w AS (PARTITION BY depname ORDER BY salary) ORDER BY rank() OVER w, depname",
            # window function still forbidden in WHERE
            "SELECT empno FROM empsalary WHERE rank() OVER (ORDER BY salary) = 1",
        ]
        results = run_batch(EMPSALARY_SETUP, queries, dialect="pg")

        # window.sql:34
        self.assertTrue(results[0]["ok"], results[0])
        self.assertEqual(results[0]["cols"], ["depname", "empno", "salary", "rank"])
        ranks = [int(r[3]) for r in results[0]["rows"]]
        self.assertEqual(ranks, sorted(ranks))
        self.assertEqual(ranks, [1, 1, 1, 1, 2, 2, 3, 3, 3, 5])

        # unprojected window in ORDER BY
        self.assertTrue(results[1]["ok"], results[1])
        self.assertEqual(results[1]["cols"], ["depname", "empno", "salary"])
        self.assertEqual(
            [r[1] for r in results[1]["rows"]],
            [r[1] for r in results[0]["rows"]],
        )

        # compound expression
        self.assertTrue(results[2]["ok"], results[2])
        self.assertEqual(
            [r[0] for r in results[2]["rows"]],
            [r[1] for r in results[0]["rows"]],
        )

        # missing window name
        self.assertFalse(results[3]["ok"], results[3])
        self.assertEqual(results[3]["code"], "42704")

        # DISTINCT + ORDER BY window
        self.assertTrue(results[4]["ok"], results[4])
        dranks = [int(r[1]) for r in results[4]["rows"]]
        self.assertEqual(dranks, sorted(dranks))

        # WHERE still rejects window function
        self.assertFalse(results[5]["ok"], results[5])
        self.assertEqual(results[5]["code"], "42803")

    def test_pg_range_offset_and_groups_validation(self) -> None:
        setup = EMPSALARY_SETUP + NUMERICS_SETUP + [
            "CREATE TABLE empty_num (x numeric, dt date)",
        ]
        queries = [
            # window.sql:669: numeric with float8 offset -> 0A000
            "SELECT id, f_numeric, first_value(id) OVER w FROM numerics WINDOW w AS (ORDER BY f_numeric RANGE BETWEEN 1 PRECEDING AND 1.1::float8 FOLLOWING)",
            # window.sql:905: date with integer offset -> 0A000
            "SELECT max(enroll_date) OVER (ORDER BY enroll_date RANGE BETWEEN 1 PRECEDING AND 2 FOLLOWING EXCLUDE TIES) FROM empsalary",
            # int with float8/numeric offset -> 0A000
            "SELECT count(*) OVER (ORDER BY salary RANGE BETWEEN 1.5::float8 PRECEDING AND 2 FOLLOWING) FROM empsalary",
            "SELECT count(*) OVER (ORDER BY salary RANGE BETWEEN 1.5 PRECEDING AND 2 FOLLOWING) FROM empsalary",
            # text column does not support RANGE offsets -> 0A000
            "SELECT count(*) OVER (ORDER BY depname RANGE BETWEEN 1 PRECEDING AND 1 FOLLOWING) FROM empsalary",
            # empty table still validates RANGE offset types -> 0A000
            "SELECT count(*) OVER (ORDER BY x RANGE BETWEEN 1 PRECEDING AND 1.1::float8 FOLLOWING) FROM empty_num",
            # window.sql:1077: GROUPS mode requires ORDER BY -> 42P20
            "SELECT salary, sum(salary) OVER (PARTITION BY depname GROUPS BETWEEN 1 PRECEDING AND 1 FOLLOWING) FROM empsalary",
            # valid pairs must continue to succeed
            "SELECT id, first_value(id) OVER (ORDER BY f_numeric RANGE BETWEEN 1 PRECEDING AND 1.1::numeric FOLLOWING) FROM numerics ORDER BY id",
            "SELECT id, first_value(id) OVER (ORDER BY f_float4 RANGE BETWEEN 1 PRECEDING AND 1 FOLLOWING) FROM numerics ORDER BY id",
            "SELECT id, first_value(id) OVER (ORDER BY f_float8 RANGE BETWEEN 1 PRECEDING AND 1.1::numeric FOLLOWING) FROM numerics ORDER BY id",
            "SELECT empno, sum(salary) OVER (ORDER BY salary RANGE BETWEEN 100::int8 PRECEDING AND 100::int2 FOLLOWING) FROM empsalary ORDER BY empno",
        ]
        results = run_batch(setup, queries, dialect="pg")

        # 0A000 checks
        for idx, needle in [
            (0, "numeric and offset type double precision"),
            (1, "date and offset type integer"),
            (2, "integer and offset type double precision"),
            (3, "integer and offset type numeric"),
            (4, "column type character varying"),
            (5, "numeric and offset type double precision"),
        ]:
            with self.subTest(query=queries[idx]):
                self.assertFalse(results[idx]["ok"], results[idx])
                self.assertEqual(results[idx]["code"], "0A000", results[idx])
                self.assertIn(needle, str(results[idx]["msg"]))

        # GROUPS without ORDER BY -> 42P20
        self.assertFalse(results[6]["ok"], results[6])
        self.assertEqual(results[6]["code"], "42P20", results[6])
        self.assertIn("GROUPS mode requires an ORDER BY clause", str(results[6]["msg"]))

        # valid pairs succeed
        for idx in (7, 8, 9, 10):
            with self.subTest(query=queries[idx]):
                self.assertTrue(results[idx]["ok"], results[idx])

    def test_sqlite_dialect_preserved(self) -> None:
        setup = [
            "CREATE TABLE t (depname text, salary int, enroll_date text)",
            "INSERT INTO t VALUES ('a', 100, '2020-01-01'), ('a', 200, '2020-01-02')",
        ]
        queries = [
            "SELECT sum(salary) OVER (PARTITION BY depname) FROM t LIMIT 1",
            "SELECT sum(salary) FILTER (WHERE salary > 50) FROM t",
            "SELECT depname, rank() OVER w FROM t WINDOW w AS (PARTITION BY depname ORDER BY salary) ORDER BY rank() OVER w",
            # SQLite keeps permissive numeric RANGE behavior without PG type rejection
            "SELECT count(*) OVER (ORDER BY enroll_date RANGE BETWEEN 1 PRECEDING AND 2 FOLLOWING) FROM t",
        ]
        results = run_batch(setup, queries, dialect="sqlite")
        self.assertTrue(results[0]["ok"], results[0])
        self.assertEqual(results[0]["cols"], ["sum(salary) OVER (PARTITION BY depname)"])
        self.assertTrue(results[1]["ok"], results[1])
        self.assertEqual(results[1]["cols"], ["sum(salary) FILTER (WHERE salary > 50)"])
        self.assertFalse(results[2]["ok"], results[2])
        self.assertEqual(results[2]["code"], "42803")
        self.assertTrue(results[3]["ok"], results[3])


if __name__ == "__main__":
    unittest.main()
