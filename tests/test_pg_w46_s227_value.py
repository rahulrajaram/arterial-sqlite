#!/usr/bin/env python3
"""Wave 46 S227 tests: PG CAST(... AS NAME) truncation in sql-cast-pg (src/exec/value.lisp).

Verifies:
1. ASCII inputs (including empty, short, case/whitespace type name).
2. Exact 63-byte ASCII (NAMEDATALEN - 1) preserved intact.
3. 64+ byte ASCII truncated to first 63 bytes.
4. Multi-byte UTF-8 boundaries (2-, 3-, and 4-byte sequences): exact 63-byte
   fit kept, crossing byte 63 drops the entire trailing codepoint (never splits).
5. Non-text inputs coerced via sql-to-text before truncation.
6. NULL propagation for both sql-cast and SQL SELECT.
7. End-to-end SQL: CAST(name 'namefield' AS text), CAST(name 'namefield' AS varchar),
   name 'namefield', and overlong literal cast to name.
8. SQLite dialect parity: sql-cast in :sqlite mode refuses NAME with 0A000.
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _run_lisp(expr: str, dialect: str = "pg") -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    driver = (
        f'(load "{LOAD_LISP}" :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym}))\n'
        f'{expr}\n'
        f')\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False, encoding="utf-8") as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        res = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            encoding="utf-8",
            timeout=60,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


def _parse_kv(out: str) -> dict[str, str]:
    return dict(line.split("=", 1) for line in out.splitlines() if "=" in line)


class TestWave46S227ValueName(unittest.TestCase):
    def test_ascii_and_truncation(self) -> None:
        s63 = "a" * 63
        s64 = "a" * 63 + "b"
        s100 = "0123456789" * 10
        out = _run_lisp(
            f"""
(dolist (spec '(("EMPTY" "" "NAME")
                ("SHORT" "namefield" "name")
                ("WS_TY" "hello" "  Name  ")
                ("EXACT63" "{s63}" "NAME")
                ("OVER64" "{s64}" "NAME")
                ("OVER100" "{s100}" "NAME")
                ("INT_VAL" 42 "NAME")))
  (let* ((res (sql-cast (second spec) (third spec)))
         (blen (length (string-to-utf8 res))))
    (format t "~A=~D:~A~%" (first spec) blen res)))
(format t "NULL_CAST=~A~%" (sql-null-p (sql-cast +sql-null+ "NAME")))
"""
        )
        got = _parse_kv(out)
        self.assertEqual(got["EMPTY"], "0:")
        self.assertEqual(got["SHORT"], "9:namefield")
        self.assertEqual(got["WS_TY"], "5:hello")
        self.assertEqual(got["EXACT63"], f"63:{s63}")
        self.assertEqual(got["OVER64"], f"63:{s63}")
        self.assertEqual(got["OVER100"], f"63:{s100[:63]}")
        self.assertEqual(got["INT_VAL"], "2:42")
        self.assertEqual(got["NULL_CAST"], "T")

    def test_multibyte_utf8_boundaries(self) -> None:
        cases = [
            ("MB2_FIT", "a" * 61 + "é", "a" * 61 + "é", 63),
            ("MB2_CUT", "a" * 62 + "é", "a" * 62, 62),
            ("MB3_FIT", "a" * 60 + "€", "a" * 60 + "€", 63),
            ("MB3_CUT1", "a" * 61 + "€", "a" * 61, 61),
            ("MB3_CUT2", "a" * 62 + "€", "a" * 62, 62),
            ("MB3_REP_FIT", "€" * 21, "€" * 21, 63),
            ("MB3_REP_CUT", "€" * 22, "€" * 21, 63),
            ("MB4_FIT", "a" * 59 + "😀", "a" * 59 + "😀", 63),
            ("MB4_CUT", "a" * 60 + "😀", "a" * 60, 60),
            ("MB4_REP_CUT", "😀" * 16, "😀" * 15, 60),
            ("MB_MIX_FIT", "a" * 60 + "€z", "a" * 60 + "€", 63),
        ]
        # Build strings via code-char so tests are immune to literal reader encoding quirks.
        def lisp_str(s: str) -> str:
            codes = " ".join(f"(code-char #x{ord(ch):X})" for ch in s)
            return f"(coerce (list {codes}) 'string)"

        forms = []
        for key, inp, _exp, _blen in cases:
            forms.append(
                f'(let* ((res (sql-cast {lisp_str(inp)} "NAME"))'
                f'       (bytes (string-to-utf8 res))'
                f'       (rt (utf8-to-string bytes)))'
                '  (format t "'
                + key
                + '=~D:~A:~{~2,\'0X~}~%" (length bytes) (string= res rt) (coerce bytes \'list)))'
            )
        out = _run_lisp("\n".join(forms))
        got = _parse_kv(out)
        for key, _inp, exp, exp_blen in cases:
            exp_hex = exp.encode("utf-8").hex().upper()
            self.assertEqual(
                got[key],
                f"{exp_blen}:T:{exp_hex}",
                msg=f"mismatch for {key}",
            )

    def test_sql_name_casts_end_to_end(self) -> None:
        s63 = "x" * 63
        s70 = "x" * 63 + "yz12345"
        out = _run_lisp(
            f"""
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db))
  (flet ((q1 (sql)
           (multiple-value-bind (cols rows)
               (exec-select (asql.sql:parse-sql sql) db nil nil)
             (declare (ignore cols))
             (aref (first rows) 0))))
    (format t "NAME_LIT=~A~%" (q1 "SELECT name 'namefield'"))
    (format t "NAME_TEXT=~A~%" (q1 "SELECT CAST(name 'namefield' AS text)"))
    (format t "NAME_VARCHAR=~A~%" (q1 "SELECT CAST(name 'namefield' AS varchar)"))
    (format t "NAME_OVER=~A~%" (q1 "SELECT CAST('{s70}' AS name)"))
    (format t "NAME_NULL=~A~%" (sql-null-p (q1 "SELECT CAST(NULL AS name)")))))
"""
        )
        got = _parse_kv(out)
        self.assertEqual(got["NAME_LIT"], "namefield")
        self.assertEqual(got["NAME_TEXT"], "namefield")
        self.assertEqual(got["NAME_VARCHAR"], "namefield")
        self.assertEqual(got["NAME_OVER"], s63)
        self.assertEqual(got["NAME_NULL"], "T")

    def test_sqlite_dialect_refuses_name(self) -> None:
        out = _run_lisp(
            """
(let ((code (handler-case
                (progn (sql-cast "hello" "NAME") "OK")
              (sql-unsupported-error (e) (asql.util:asql-error-code e)))))
  (format t "SQLITE_NAME=~A~%" code))
(format t "SQLITE_TEXT=~A~%" (sql-cast "hello" "TEXT"))
(format t "SQLITE_NULL=~A~%" (sql-null-p (sql-cast +sql-null+ "NAME")))
""",
            dialect="sqlite",
        )
        got = _parse_kv(out)
        self.assertEqual(got["SQLITE_NAME"], "0A000")
        self.assertEqual(got["SQLITE_TEXT"], "hello")
        self.assertEqual(got["SQLITE_NULL"], "T")


if __name__ == "__main__":
    unittest.main()
