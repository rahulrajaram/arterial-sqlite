"""Wave 37 Slice S163: FK float sign-bit ON UPDATE CASCADE & omitted array DEFAULT normalization.

Covers:
1. foreign_key.sql:1197: composite float8 PK ('-0', '-0') -> ('0', '-0') ON UPDATE CASCADE updates child.
2. Reverse float8 sign transition ('0' -> '-0') ON UPDATE CASCADE.
3. NaN float8 FK update safety (no FLOATING-POINT-INVALID-OPERATION).
4. SQLite dialect parity: float sign-bit change is not treated as a PG key change in fk-update-key-map.
5. Omitted array column DEFAULT normalization on:
   - INSERT ... DEFAULT VALUES
   - INSERT (other_col) VALUES (...)
   - INSERT (other_col) SELECT ...
   - INSERT (other_col, arr_col) VALUES (..., DEFAULT)
6. Omitted char(5)[] column DEFAULT exceeding length raises SQLSTATE 22001 in PG dialect.
7. SQLite dialect parity: omitted array-like DEFAULT text stored verbatim without 22001.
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


def _sql_rows_body(stmts: list[str], dialect: str = "pg") -> str:
    asql_dialect = ":postgres" if dialect == "pg" else ":sqlite"
    setup = "\n".join(
        f'  (asql.exec:execute-sql db "{s.replace(chr(34), chr(92) + chr(34))}")'
        for s in stmts[:-1]
    )
    last = stmts[-1].replace('"', '\\"')
    return f"""(let* ((asql.util:*sql-dialect* {asql_dialect})
       (db (asql.exec:open-db)))
{setup}
  (let ((res (asql.exec:execute-sql db "{last}")))
    (dolist (row (asql.exec::exec-result-rows res))
      (format t "~{{~A~^|~}}~%" (map 'list #'identity row)))))"""


def _sql_err_body(stmts: list[str], dialect: str = "pg") -> str:
    asql_dialect = ":postgres" if dialect == "pg" else ":sqlite"
    setup = "\n".join(
        f'  (asql.exec:execute-sql db "{s.replace(chr(34), chr(92) + chr(34))}")'
        for s in stmts[:-1]
    )
    last = stmts[-1].replace('"', '\\"')
    return f"""(let* ((asql.util:*sql-dialect* {asql_dialect})
       (db (asql.exec:open-db)))
{setup}
  (handler-case
      (progn (asql.exec:execute-sql db "{last}")
             (format t "OK~%"))
    (asql.util:asql-error (e)
      (format t "ERR:~A:~A~%"
              (asql.util:asql-error-code e)
              (asql.util:asql-error-message e)))))"""


class TestPgW37S163EngineFkFloatSignAndArrayDefault(unittest.TestCase):
    def test_fk_on_update_cascade_neg_zero_to_pos_zero(self) -> None:
        out = _run_lisp(
            _sql_rows_body(
                [
                    "CREATE TABLE pktable2 (a float8, b float8, PRIMARY KEY (a, b));",
                    "CREATE TABLE fktable2 (x float8, y float8, FOREIGN KEY (x, y) REFERENCES pktable2 (a, b) ON UPDATE CASCADE);",
                    "INSERT INTO pktable2 VALUES ('-0', '-0');",
                    "INSERT INTO fktable2 VALUES ('-0', '-0');",
                    "UPDATE pktable2 SET a = '0' WHERE a = '-0';",
                    "SELECT x::text, y::text FROM fktable2;",
                ]
            )
        )
        self.assertEqual(out.strip().splitlines(), ["0|-0"])

    def test_fk_on_update_cascade_pos_zero_to_neg_zero(self) -> None:
        out = _run_lisp(
            _sql_rows_body(
                [
                    "CREATE TABLE pktable2 (a float8, b float8, PRIMARY KEY (a, b));",
                    "CREATE TABLE fktable2 (x float8, y float8, FOREIGN KEY (x, y) REFERENCES pktable2 (a, b) ON UPDATE CASCADE);",
                    "INSERT INTO pktable2 VALUES ('0', '0');",
                    "INSERT INTO fktable2 VALUES ('0', '0');",
                    "UPDATE pktable2 SET a = '-0' WHERE a = '0';",
                    "SELECT x::text, y::text FROM fktable2;",
                ]
            )
        )
        self.assertEqual(out.strip().splitlines(), ["-0|0"])

    def test_fk_update_key_map_nan_safe_and_sqlite_parity(self) -> None:
        out = _run_lisp(
            """(let* ((asql.util:*sql-dialect* :postgres)
       (db (asql.exec:open-db))
       (old-row (vector -0.0d0))
       (new-row (vector 0.0d0)))
  (asql.exec:execute-sql db "CREATE TABLE nt (a float8);")
  (asql.exec:execute-sql db "INSERT INTO nt VALUES ('NaN');")
  (let* ((nan-val (aref (car (asql.exec::asql-table-rows (asql.exec::find-table db "nt"))) 0))
         (nan-old (vector nan-val))
         (nan-new (vector 1.0d0))
         (pg-ht (let ((asql.util:*sql-dialect* :postgres))
                  (asql.exec::fk-update-key-map (list old-row) (list new-row) '(0) nil)))
         (sq-ht (let ((asql.util:*sql-dialect* :sqlite))
                  (asql.exec::fk-update-key-map (list old-row) (list new-row) '(0) nil)))
         (nan-same-ht (let ((asql.util:*sql-dialect* :postgres))
                        (asql.exec::fk-update-key-map (list nan-old) (list (vector nan-val)) '(0) nil)))
         (nan-chg-ht (let ((asql.util:*sql-dialect* :postgres))
                       (asql.exec::fk-update-key-map (list nan-old) (list nan-new) '(0) nil))))
    (format t "PG=~D SQ=~D NAN_SAME=~D NAN_CHG=~D~%"
            (hash-table-count pg-ht)
            (hash-table-count sq-ht)
            (hash-table-count nan-same-ht)
            (hash-table-count nan-chg-ht))))"""
        )
        self.assertEqual(out.strip(), "PG=1 SQ=0 NAN_SAME=0 NAN_CHG=1")

    def test_omitted_array_default_normalized_all_insert_paths(self) -> None:
        out = _run_lisp(
            _sql_rows_body(
                [
                    "CREATE TEMP TABLE darr (id int, a int[] DEFAULT '{1, 2}', f float[] DEFAULT '{1.6, 0.0}', c char(5)[] DEFAULT '{\"ab\",\"abcde  \"}');",
                    "INSERT INTO darr DEFAULT VALUES;",
                    "INSERT INTO darr (id) VALUES (1);",
                    "INSERT INTO darr (id) SELECT 2;",
                    "INSERT INTO darr (id, a) VALUES (3, DEFAULT);",
                    "SELECT coalesce(id::text, 'N'), a, f, c FROM darr;",
                ]
            )
        )
        expected_row_tail = '{1,2}|{1.6,0}|{"ab   ",abcde}'
        self.assertEqual(
            out.strip().splitlines(),
            [
                f"N|{expected_row_tail}",
                f"1|{expected_row_tail}",
                f"2|{expected_row_tail}",
                f"3|{expected_row_tail}",
            ],
        )

    def test_omitted_char5_array_default_too_long_raises_22001(self) -> None:
        out = _run_lisp(
            _sql_err_body(
                [
                    "CREATE TEMP TABLE darr_bad (id int, c char(5)[] DEFAULT '{\"too long\"}');",
                    "INSERT INTO darr_bad (id) VALUES (1);",
                ]
            )
        )
        line = out.strip()
        self.assertTrue(line.startswith("ERR:22001:"), f"expected 22001, got {line!r}")
        self.assertIn("character(5)", line)

    def test_sqlite_dialect_omitted_default_preserved(self) -> None:
        out = _run_lisp(
            _sql_rows_body(
                [
                    "CREATE TABLE t (id INT, f CHAR(5) DEFAULT '{\"too long\"}');",
                    "INSERT INTO t (id) VALUES (1);",
                    "SELECT id, f FROM t;",
                ],
                dialect="sqlite",
            ),
            dialect="sqlite",
        )
        self.assertEqual(out.strip().splitlines(), ['1|{"too long"}'])


if __name__ == "__main__":
    unittest.main()
