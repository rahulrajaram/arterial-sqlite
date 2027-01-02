"""Wave 36 Slice S156: PG array literal normalization & CHAR(N)/VARCHAR(N)[] length checks on INSERT.

Covers:
1. arrtest_s: INSERT normalizes whitespace in int2[] / int2[][] literals and preserves non-1 bounds.
2. arraggtest: INSERT normalizes FLOAT[] literals ('{1.6, 0.0}' -> '{1.6,0}') so max(f3)/min(f3) match PG.
3. arrtest: INSERT INTO arrtest (f) VALUES ('{"too long"}') for char(5)[] raises SQLSTATE 22001.
4. char(5)[] right-padding and trailing-space truncation; varchar(5)[] length enforcement.
5. Multi-row VALUES and INSERT ... SELECT normalization paths.
6. SQLite dialect preservation (raw text stored verbatim, no 22001).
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
    return f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* {asql_dialect}))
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
    return f"""(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* {asql_dialect}))
{setup}
  (handler-case
      (progn (asql.exec:execute-sql db "{last}")
             (format t "OK~%"))
    (asql.util:asql-error (e)
      (format t "ERR:~A:~A~%"
              (asql.util:asql-error-code e)
              (asql.util:asql-error-message e)))))"""


class TestPgW36S156EngineArrayInsert(unittest.TestCase):
    def test_arrtest_s_normalizes_whitespace_and_preserves_bounds(self) -> None:
        out = _run_lisp(
            _sql_rows_body(
                [
                    "CREATE TEMP TABLE arrtest_s (a int2[], b int2[][]);",
                    "INSERT INTO arrtest_s VALUES ('{1,2,3,4,5}', '{{1,2,3}, {4,5,6}, {7,8,9}}');",
                    "INSERT INTO arrtest_s VALUES ('[0:4]={1,2,3,4,5}', '[0:2][0:2]={{1,2,3}, {4,5,6}, {7,8,9}}');",
                    "SELECT a, b FROM arrtest_s;",
                ]
            )
        )
        self.assertEqual(
            out.strip().splitlines(),
            [
                "{1,2,3,4,5}|{{1,2,3},{4,5,6},{7,8,9}}",
                "[0:4]={1,2,3,4,5}|[0:2][0:2]={{1,2,3},{4,5,6},{7,8,9}}",
            ],
        )

    def test_arraggtest_normalizes_float_array(self) -> None:
        out = _run_lisp(
            _sql_rows_body(
                [
                    "CREATE TEMP TABLE arraggtest (f1 INT[], f2 TEXT[][], f3 FLOAT[]);",
                    "INSERT INTO arraggtest (f1, f2, f3) VALUES ('{1,2,3,4}','{{grey,red},{blue,blue}}','{1.6, 0.0}');",
                    "INSERT INTO arraggtest (f1, f2, f3) VALUES ('{1,2,3}','{{grey,red},{grey,blue}}','{1.6}');",
                    "SELECT f3 FROM arraggtest;",
                ]
            )
        )
        self.assertEqual(out.strip().splitlines(), ["{1.6,0}", "{1.6}"])

        agg = _run_lisp(
            _sql_rows_body(
                [
                    "CREATE TEMP TABLE arraggtest (f1 INT[], f2 TEXT[][], f3 FLOAT[]);",
                    "INSERT INTO arraggtest (f1, f2, f3) VALUES ('{1,2,3,4}','{{grey,red},{blue,blue}}','{1.6, 0.0}');",
                    "INSERT INTO arraggtest (f1, f2, f3) VALUES ('{1,2,3}','{{grey,red},{grey,blue}}','{1.6}');",
                    "SELECT max(f3), min(f3) FROM arraggtest;",
                ]
            )
        )
        self.assertEqual(agg.strip().splitlines(), ["{1.6,0}|{1.6}"])

    def test_char5_array_too_long_raises_22001(self) -> None:
        out = _run_lisp(
            _sql_err_body(
                [
                    "CREATE TEMP TABLE arrtest (f char(5)[], g varchar(5)[]);",
                    "INSERT INTO arrtest (f) VALUES ('{\"too long\"}');",
                ]
            )
        )
        line = out.strip()
        self.assertTrue(line.startswith("ERR:22001:"), f"expected 22001, got {line!r}")
        self.assertIn("character(5)", line)

    def test_varchar5_array_too_long_raises_22001(self) -> None:
        out = _run_lisp(
            _sql_err_body(
                [
                    "CREATE TEMP TABLE arrtest (f char(5)[], g varchar(5)[]);",
                    "INSERT INTO arrtest (g) VALUES ('{\"too long\"}');",
                ]
            )
        )
        line = out.strip()
        self.assertTrue(line.startswith("ERR:22001:"), f"expected 22001, got {line!r}")
        self.assertIn("character varying(5)", line)

    def test_char_and_varchar_array_padding_and_truncation(self) -> None:
        out = _run_lisp(
            _sql_rows_body(
                [
                    "CREATE TEMP TABLE arrtest (f char(5)[], g varchar(5)[]);",
                    "INSERT INTO arrtest (f, g) VALUES ('{\"abc\",\"abcde\",\"abcde  \"}', '{\"abc\",\"abcde\",\"abcde  \"}');",
                    "SELECT f, g FROM arrtest;",
                ]
            )
        )
        self.assertEqual(
            out.strip().splitlines(),
            ['{"abc  ",abcde,abcde}|{abc,abcde,abcde}'],
        )

    def test_multi_row_values_and_insert_select_paths(self) -> None:
        out = _run_lisp(
            _sql_rows_body(
                [
                    "CREATE TEMP TABLE src (a text, b text);",
                    "INSERT INTO src VALUES ('{1, 2}', '{3.0, 4.5}');",
                    "CREATE TEMP TABLE dst (a int[], b float[]);",
                    "INSERT INTO dst VALUES ('{5, 6}', '{7.0, 8.0}'), ('{9, 10}', '{11.0, 12.0}');",
                    "INSERT INTO dst SELECT a, b FROM src;",
                    "SELECT a, b FROM dst;",
                ]
            )
        )
        self.assertEqual(
            out.strip().splitlines(),
            [
                "{5,6}|{7,8}",
                "{9,10}|{11,12}",
                "{1,2}|{3,4.5}",
            ],
        )

    def test_sqlite_dialect_preserved(self) -> None:
        out = _run_lisp(
            _sql_rows_body(
                [
                    "CREATE TABLE t (a INT, f CHAR(5));",
                    "INSERT INTO t VALUES ('{1, 2}', '{\"too long\"}');",
                    "SELECT a, f FROM t;",
                ],
                dialect="sqlite",
            ),
            dialect="sqlite",
        )
        self.assertEqual(out.strip().splitlines(), ['{1, 2}|{"too long"}'])


if __name__ == "__main__":
    unittest.main()
