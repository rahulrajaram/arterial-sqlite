"""Wave 37 Slice S170: Constraints non-partition audit & PG integer range checks.

Covers:
1. PostgreSQL strict column typing in src/exec/constraints.lisp raises SQLSTATE 22003
   for out-of-range values stored into int2/smallint/smallserial,
   int/integer/int4/serial, and int8/bigint/bigserial columns (integers,
   exact integral floats, and numeric text literals).
2. In-range boundary values (-32768/32767 for int2, -2147483648/2147483647 for int4,
   -9223372036854775808/9223372036854775807 for int8) succeed.
3. UPDATE path (validate-row-set) also enforces PG integer range checks.
4. SQLite dialect parity: integer columns are not restricted to int2/int4 range
   under *sql-dialect* = :sqlite.
5. Core PG UNIQUE, CHECK, NOT NULL, and DEFAULT constraint checks continue to pass.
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


class TestPgW37S170Constraints(unittest.TestCase):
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

    def test_pg_int_column_range_insert_and_update(self) -> None:
        queries = [
            "CREATE TABLE ints (s int2, i int4, b int8)",
            # Boundary OK values
            "INSERT INTO ints VALUES (-32768, -2147483648, -9223372036854775808)",
            "INSERT INTO ints VALUES (32767, 2147483647, 9223372036854775807)",
            # Out-of-range integer literals
            "INSERT INTO ints VALUES (32768, 0, 0)",
            "INSERT INTO ints VALUES (-32769, 0, 0)",
            "INSERT INTO ints VALUES (0, 2147483648, 0)",
            "INSERT INTO ints VALUES (0, -2147483649, 0)",
            "INSERT INTO ints VALUES (0, 0, 9223372036854775808)",
            "INSERT INTO ints VALUES (0, 0, -10000000000000000000)",
            # Out-of-range exact integral float literals
            "INSERT INTO ints VALUES (32768.0, 0, 0)",
            "INSERT INTO ints VALUES (0, 2147483648.0, 0)",
            # Out-of-range text literals
            "INSERT INTO ints VALUES ('32768', 0, 0)",
            "INSERT INTO ints VALUES (0, '2147483648', 0)",
            "INSERT INTO ints VALUES (0, 0, '9223372036854775808')",
            "INSERT INTO ints VALUES (0, 0, '-9223372036854775809')",
            # UPDATE path enforcement
            "UPDATE ints SET s = 40000 WHERE s = 32767",
            "UPDATE ints SET i = 3000000000 WHERE i = 2147483647",
            # Verify no bad rows were written
            "SELECT count(*) FROM ints",
        ]
        kv = self._eval_queries(queries, dialect="pg")
        self.assertTrue(kv["q1"].startswith("OK:"), kv)
        self.assertTrue(kv["q2"].startswith("OK:"), kv)
        for idx in range(3, 17):
            self.assertEqual(kv[f"q{idx}"], "ERR:22003", f"q{idx}: {kv[f'q{idx}']}")
        self.assertEqual(kv["q17"], "OK:((2))", kv)

    def test_pg_int_column_range_aliases(self) -> None:
        queries = [
            "CREATE TABLE aliases (a smallint, b integer, c bigint)",
            "INSERT INTO aliases VALUES (32768, 0, 0)",
            "INSERT INTO aliases VALUES (0, 2147483648, 0)",
            "INSERT INTO aliases VALUES (0, 0, 9223372036854775808)",
            "INSERT INTO aliases VALUES (10, 20, 30)",
        ]
        kv = self._eval_queries(queries, dialect="pg")
        self.assertEqual(kv["q1"], "ERR:22003", kv)
        self.assertEqual(kv["q2"], "ERR:22003", kv)
        self.assertEqual(kv["q3"], "ERR:22003", kv)
        self.assertTrue(kv["q4"].startswith("OK:"), kv)

    def test_sqlite_int_range_parity(self) -> None:
        queries = [
            "CREATE TABLE ints (s int2, i int4)",
            "INSERT INTO ints VALUES (32768, 2147483648)",
            "SELECT s, i FROM ints",
        ]
        kv = self._eval_queries(queries, dialect="sqlite")
        self.assertTrue(kv["q1"].startswith("OK:"), kv)
        self.assertEqual(kv["q2"], "OK:((32768 2147483648))", kv)

    def test_pg_core_constraints(self) -> None:
        queries = [
            "CREATE TABLE cc (id int PRIMARY KEY, u int UNIQUE, nn int NOT NULL, d int DEFAULT 42, CHECK (d > 0))",
            "INSERT INTO cc (id, u, nn) VALUES (1, 10, 100)",
            "INSERT INTO cc (id, u, nn) VALUES (2, 10, 100)",
            "INSERT INTO cc (id, u, nn) VALUES (3, 20, NULL)",
            "INSERT INTO cc (id, u, nn, d) VALUES (4, 30, 100, 0)",
            "INSERT INTO cc (id, u, nn) VALUES (5, NULL, 100)",
            "INSERT INTO cc (id, u, nn) VALUES (6, NULL, 100)",
            "SELECT count(*) FROM cc",
        ]
        kv = self._eval_queries(queries, dialect="pg")
        self.assertTrue(kv["q1"].startswith("OK:"), kv)
        self.assertEqual(kv["q2"], "ERR:23505", kv)
        self.assertEqual(kv["q3"], "ERR:23502", kv)
        self.assertEqual(kv["q4"], "ERR:23514", kv)
        self.assertTrue(kv["q5"].startswith("OK:"), kv)
        self.assertTrue(kv["q6"].startswith("OK:"), kv)
        self.assertEqual(kv["q7"], "OK:((3))", kv)

    def test_pg_float_to_int_special_and_large_values(self) -> None:
        body = """(let* ((asql.util:*sql-dialect* :postgres)
       (db (asql.exec:open-db)))
  (asql.exec:execute-sql db "CREATE TABLE f2i (s int2, i int4, b int8)")
  (let* ((tbl (asql.exec::find-table db "f2i"))
         (cols (asql.exec::asql-table-columns tbl))
         (cs (aref cols 0))
         (ci (aref cols 1))
         (cb (aref cols 2)))
    (flet ((chk (label col val)
             (handler-case
                 (let ((r (asql.exec::pg-check-column-value "f2i" col val)))
                   (format t "KV~C~A~COK:~S~%" #\\Tab label #\\Tab r))
               (asql.util:asql-error (e)
                 (format t "KV~C~A~CERR:~A~%" #\\Tab label #\\Tab (asql.util:asql-error-code e))))))
      ;; P1: IEEE-754 exact integral floats in (2^53, 2^63) and -2^63
      (chk "b_min" cb -9223372036854775808d0)
      (chk "b_hi" cb 9223372036854773760d0)
      (chk "b_2p54" cb 18014398509481984d0)
      (chk "b_ovf" cb 9223372036854775808d0)
      (chk "i_2p54" ci 18014398509481984d0)
      (chk "s_minb" cs -9223372036854775808d0)
      ;; %pg-float-nan-p returns NIL for finite floats (Arterial traps NaN/Inf creation)
      (format t "KV~Cnan_p_finite~C~S~%" #\\Tab #\\Tab (asql.exec::%pg-float-nan-p 1.0d0))
      ;; Text literal 'NaN' remains 22P02 (matching PG invalid input syntax for type integer)
      (chk "i_nan_text" ci "NaN")
      ;; P2: Fractional floats: out-of-range rounded -> 22003; in-range -> 22P02 (test_pg_ddl.py)
      (chk "s_frac_ovf_hi" cs 32767.5d0)
      (chk "s_frac_ovf_lo" cs -32768.6d0)
      (chk "i_frac_ovf_hi" ci 2147483647.6d0)
      (chk "i_frac_in_range" ci 3.5d0)
      (chk "s_frac_in_range" cs 32767.4d0))))"""
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["b_min"], "OK:-9223372036854775808", kv)
        self.assertEqual(kv["b_hi"], "OK:9223372036854773760", kv)
        self.assertEqual(kv["b_2p54"], "OK:18014398509481984", kv)
        self.assertEqual(kv["b_ovf"], "ERR:22003", kv)
        self.assertEqual(kv["i_2p54"], "ERR:22003", kv)
        self.assertEqual(kv["s_minb"], "ERR:22003", kv)
        self.assertEqual(kv["nan_p_finite"], "NIL", kv)
        self.assertEqual(kv["i_nan_text"], "ERR:22P02", kv)
        self.assertEqual(kv["s_frac_ovf_hi"], "ERR:22003", kv)
        self.assertEqual(kv["s_frac_ovf_lo"], "ERR:22003", kv)
        self.assertEqual(kv["i_frac_ovf_hi"], "ERR:22003", kv)
        self.assertEqual(kv["i_frac_in_range"], "ERR:22P02", kv)
        self.assertEqual(kv["s_frac_in_range"], "ERR:22P02", kv)


if __name__ == "__main__":
    unittest.main()
