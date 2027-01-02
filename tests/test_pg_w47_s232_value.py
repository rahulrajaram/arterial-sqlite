#!/usr/bin/env python3
"""Wave 47 S232 tests: PG 17.12 CHAR(n)/CHARACTER(n)/BPCHAR[(n)]/VARCHAR(n) casts in sql-cast-pg.

Verifies:
1. Unbounded BPCHAR (plus CHAR/CHARACTER/VARCHAR/CHARACTER VARYING/TEXT) returns (sql-to-text v).
2. Bounded CHAR(n)/CHARACTER(n)/BPCHAR(n) right-pads with ASCII spaces or silently truncates
   to n characters (no SQLSTATE 22001 on explicit CAST).
3. Bounded VARCHAR(n)/CHARACTER VARYING(n) silently truncates to n characters (no padding).
4. Lengths n <= 0 raise SQLSTATE 22023 with matching PG message.
5. Malformed character type specifiers raise sql-unsupported-error (0A000).
6. Multi-byte UTF-8 inputs count characters (code points), not bytes.
7. Non-text inputs coerce via sql-to-text; NULL propagates.
8. AST cast-expr eval (matching strings.sql:113) and parsed SQL BPCHAR end-to-end.
   Note: src/sql/parser.lisp (outside S232 ownership) still collapses CHAR/CHARACTER to
   TEXT, strips (n) typmods in %pg-preserve-typmod-type-p, and rejects negative typmods
   at parse time with 42601.
9. SQLite dialect remains untouched (refuses BPCHAR/CHAR(n)/VARCHAR(n) with 0A000).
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


class TestWave47S232ValueCharCasts(unittest.TestCase):
    def test_unbounded_and_bounded_char_casts_direct(self) -> None:
        out = _run_lisp(
            """
(dolist (spec '(("BPCHAR_PLAIN" "hello" "BPCHAR")
                ("BPCHAR_WS" "ab  " "  BpChar  ")
                ("BPCHAR_INT" 42 "bpchar")
                ("BPCHAR_EMPTY" "" "BPCHAR")
                ("CHAR_UNB" "hello" "CHAR")
                ("CHARACTER_UNB" "hello" "CHARACTER")
                ("VARCHAR_UNB" "hello" "VARCHAR")
                ("CV_UNB" "hello" "CHARACTER VARYING")
                ("TEXT_UNB" "hello" "TEXT")
                ("CHAR10_NF" "namefield" "CHAR(10)")
                ("CHARACTER10_NF" "namefield" "CHARACTER(10)")
                ("BPCHAR10_NF" "namefield" "BPCHAR(10)")
                ("CHAR_EMPTY3" "" "CHAR(3)")
                ("CHAR_EXACT5" "hello" "CHAR(5)")
                ("CHAR_TRUNC4" "namefield" "CHAR(4)")
                ("BPCHAR_TRUNC3" "abcdef" "BPCHAR(3)")
                ("CHAR_WS_TY" "hi" "  char ( 6 )  ")
                ("CHAR_INT5" 42 "CHAR(5)")
                ("CHAR_INT_TRUNC3" 123456 "CHAR(3)")
                ("CHAR_PLUS5" "hi" "CHAR(+5)")
                ("VARCHAR10_NF" "namefield" "VARCHAR(10)")
                ("VARCHAR_EXACT5" "hello" "VARCHAR(5)")
                ("VARCHAR_TRUNC4" "namefield" "VARCHAR(4)")
                ("CV10_NF" "namefield" "CHARACTER VARYING(10)")
                ("CV_TRUNC4" "namefield" "  character varying ( 4 )  ")
                ("VARCHAR_INT5" 42 "VARCHAR(5)")
                ("VARCHAR_INT_TRUNC3" 123456 "VARCHAR(3)")))
  (let ((res (sql-cast-pg (second spec) (third spec))))
    (format t "~A=~D:[~A]~%" (first spec) (length res) res)))
(format t "NULL_BPCHAR=~A~%" (sql-null-p (sql-cast +sql-null+ "BPCHAR")))
(format t "NULL_CHAR10=~A~%" (sql-null-p (sql-cast +sql-null+ "CHAR(10)")))
(format t "NULL_VARCHAR4=~A~%" (sql-null-p (sql-cast +sql-null+ "VARCHAR(4)")))
"""
        )
        got = _parse_kv(out)
        expected = {
            "BPCHAR_PLAIN": "5:[hello]",
            "BPCHAR_WS": "4:[ab  ]",
            "BPCHAR_INT": "2:[42]",
            "BPCHAR_EMPTY": "0:[]",
            "CHAR_UNB": "5:[hello]",
            "CHARACTER_UNB": "5:[hello]",
            "VARCHAR_UNB": "5:[hello]",
            "CV_UNB": "5:[hello]",
            "TEXT_UNB": "5:[hello]",
            "CHAR10_NF": "10:[namefield ]",
            "CHARACTER10_NF": "10:[namefield ]",
            "BPCHAR10_NF": "10:[namefield ]",
            "CHAR_EMPTY3": "3:[   ]",
            "CHAR_EXACT5": "5:[hello]",
            "CHAR_TRUNC4": "4:[name]",
            "BPCHAR_TRUNC3": "3:[abc]",
            "CHAR_WS_TY": "6:[hi    ]",
            "CHAR_INT5": "5:[42   ]",
            "CHAR_INT_TRUNC3": "3:[123]",
            "CHAR_PLUS5": "5:[hi   ]",
            "VARCHAR10_NF": "9:[namefield]",
            "VARCHAR_EXACT5": "5:[hello]",
            "VARCHAR_TRUNC4": "4:[name]",
            "CV10_NF": "9:[namefield]",
            "CV_TRUNC4": "4:[name]",
            "VARCHAR_INT5": "2:[42]",
            "VARCHAR_INT_TRUNC3": "3:[123]",
            "NULL_BPCHAR": "T",
            "NULL_CHAR10": "T",
            "NULL_VARCHAR4": "T",
        }
        for k, v in expected.items():
            self.assertEqual(got.get(k), v, msg=f"mismatch for {k}")

    def test_invalid_lengths_and_malformed_types(self) -> None:
        out = _run_lisp(
            """
(dolist (spec '(("CHAR0" "CHAR(0)")
                ("CHAR_NEG" "CHAR(-1)")
                ("CHARACTER0" "CHARACTER(0)")
                ("BPCHAR_NEG" "BPCHAR(-3)")
                ("VARCHAR0" "VARCHAR(0)")
                ("VARCHAR_NEG" "VARCHAR(-5)")
                ("CV0" "CHARACTER VARYING(0)")
                ("CV_NEG" "CHARACTER VARYING(-2)")))
  (handler-case
      (progn (sql-cast-pg "x" (second spec))
             (format t "~A=OK~%" (first spec)))
    (sql-runtime-error (e)
      (format t "~A=~A|~A~%" (first spec)
              (asql.util:asql-error-code e)
              (asql.util:asql-error-message e)))))
(dolist (spec '(("BAD_EMPTY" "CHAR()")
                ("BAD_ALPHA" "CHAR(abc)")
                ("BAD_SIGN" "CHAR(-)")
                ("BAD_FLOAT" "CHAR(3.5)")
                ("BAD_EXTRA" "CHAR(10) extra")
                ("BAD_MULTI" "VARCHAR(1,2)")
                ("BAD_UNCLOSED" "CHAR(10")))
  (handler-case
      (progn (sql-cast-pg "x" (second spec))
             (format t "~A=OK~%" (first spec)))
    (sql-unsupported-error (e)
      (format t "~A=~A~%" (first spec) (asql.util:asql-error-code e)))))
"""
        )
        got = _parse_kv(out)
        for k in ("CHAR0", "CHAR_NEG", "CHARACTER0", "BPCHAR_NEG"):
            self.assertEqual(got.get(k), "22023|length for type char must be at least 1", msg=k)
        for k in ("VARCHAR0", "VARCHAR_NEG", "CV0", "CV_NEG"):
            self.assertEqual(got.get(k), "22023|length for type varchar must be at least 1", msg=k)
        for k in (
            "BAD_EMPTY",
            "BAD_ALPHA",
            "BAD_SIGN",
            "BAD_FLOAT",
            "BAD_EXTRA",
            "BAD_MULTI",
            "BAD_UNCLOSED",
        ):
            self.assertEqual(got.get(k), "0A000", msg=k)

    def test_multibyte_utf8_char_length(self) -> None:
        def lisp_str(s: str) -> str:
            codes = " ".join(f"(code-char #x{ord(ch):X})" for ch in s)
            return f"(coerce (list {codes}) 'string)"

        cases = [
            ("PAD_E_ACUTE", "é", "CHAR(3)", "é  "),
            ("TRUNC_CHAR3", "aé€😀z", "CHAR(3)", "aé€"),
            ("TRUNC_VARCHAR3", "aé€😀z", "VARCHAR(3)", "aé€"),
            ("KEEP_VARCHAR5", "aé€😀z", "VARCHAR(5)", "aé€😀z"),
        ]
        forms = []
        for key, inp, ty, _exp in cases:
            forms.append(
                f'(let* ((res (sql-cast-pg {lisp_str(inp)} "{ty}"))'
                f'       (bytes (string-to-utf8 res)))'
                '  (format t "'
                + key
                + '=~D:~{~2,\'0X~}~%" (length res) (coerce bytes \'list)))'
            )
        out = _run_lisp("\n".join(forms))
        got = _parse_kv(out)
        for key, _inp, _ty, exp in cases:
            self.assertEqual(
                got.get(key),
                f"{len(exp)}:{exp.encode('utf-8').hex().upper()}",
                msg=key,
            )

    def test_sql_end_to_end_including_strings_sql_113(self) -> None:
        out = _run_lisp(
            """
(let* ((db (open-db ":memory:"))
       (*current-exec-db* db)
       (ec (make-ectx :db db)))
  (flet ((q1 (sql)
           (multiple-value-bind (cols rows)
               (exec-select (asql.sql:parse-sql sql) db nil nil)
             (declare (ignore cols))
             (aref (first rows) 0)))
         (ev (expr) (eval-expr expr ec))
         (ev-err (expr)
           (handler-case (progn (eval-expr expr ec) "OK")
             (sql-runtime-error (e) (asql.util:asql-error-code e)))))
    ;; Parsed SQL works end-to-end for unbounded BPCHAR (preserved by parser).
    (let ((rbp (q1 "SELECT CAST('hello' AS bpchar)")))
      (format t "BPCHAR=~D:[~A]~%" (length rbp) rbp))
    (format t "NULL_BPCHAR=~A~%" (sql-null-p (q1 "SELECT CAST(NULL AS bpchar)")))
    ;; Explicit cast-expr AST nodes verify strings.sql:113 and typmod paths
    ;; (parser currently strips (n) typmods and rejects negative lengths with 42601).
    (let ((r113 (ev (asql.sql:make-cast-expr
                     :arg (asql.sql:make-cast-expr
                           :arg (asql.sql:make-lit-expr :value "namefield")
                           :type "NAME")
                     :type "CHAR(10)"))))
      (format t "STR113=~D:[~A]~%" (length r113) r113))
    (let ((rc8 (ev (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "hello") :type "CHAR(8)"))))
      (format t "CHAR8=~D:[~A]~%" (length rc8) rc8))
    (let ((rc3 (ev (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "hello") :type "CHAR(3)"))))
      (format t "CHAR3=~D:[~A]~%" (length rc3) rc3))
    (let ((rchr7 (ev (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "hello") :type "CHARACTER(7)"))))
      (format t "CHARACTER7=~D:[~A]~%" (length rchr7) rchr7))
    (let ((rbp7 (ev (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "hello") :type "BPCHAR(7)"))))
      (format t "BPCHAR7=~D:[~A]~%" (length rbp7) rbp7))
    (let ((rv10 (ev (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "hello") :type "VARCHAR(10)"))))
      (format t "VARCHAR10=~D:[~A]~%" (length rv10) rv10))
    (let ((rv3 (ev (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "hello") :type "VARCHAR(3)"))))
      (format t "VARCHAR3=~D:[~A]~%" (length rv3) rv3))
    (let ((rcv3 (ev (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "hello") :type "CHARACTER VARYING(3)"))))
      (format t "CV3=~D:[~A]~%" (length rcv3) rcv3))
    (format t "ERR_CHAR_NEG=~A~%"
            (ev-err (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "hello") :type "CHAR(-1)")))
    (format t "ERR_VARCHAR0=~A~%"
            (ev-err (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value "hello") :type "VARCHAR(0)")))
    (format t "NULL_CHAR5=~A~%"
            (sql-null-p (ev (asql.sql:make-cast-expr :arg (asql.sql:make-lit-expr :value :null) :type "CHAR(5)"))))))
"""
        )
        got = _parse_kv(out)
        self.assertEqual(got.get("STR113"), "10:[namefield ]")
        self.assertEqual(got.get("BPCHAR"), "5:[hello]")
        self.assertEqual(got.get("CHAR8"), "8:[hello   ]")
        self.assertEqual(got.get("CHAR3"), "3:[hel]")
        self.assertEqual(got.get("CHARACTER7"), "7:[hello  ]")
        self.assertEqual(got.get("BPCHAR7"), "7:[hello  ]")
        self.assertEqual(got.get("VARCHAR10"), "5:[hello]")
        self.assertEqual(got.get("VARCHAR3"), "3:[hel]")
        self.assertEqual(got.get("CV3"), "3:[hel]")
        self.assertEqual(got.get("ERR_CHAR_NEG"), "22023")
        self.assertEqual(got.get("ERR_VARCHAR0"), "22023")
        self.assertEqual(got.get("NULL_CHAR5"), "T")
        self.assertEqual(got.get("NULL_BPCHAR"), "T")

    def test_sqlite_dialect_untouched(self) -> None:
        out = _run_lisp(
            """
(dolist (spec '(("BPCHAR" "BPCHAR")
                ("CHAR10" "CHAR(10)")
                ("VARCHAR10" "VARCHAR(10)")))
  (let ((code (handler-case
                  (progn (sql-cast "hello" (second spec)) "OK")
                (sql-unsupported-error (e) (asql.util:asql-error-code e)))))
    (format t "SQLITE_~A=~A~%" (first spec) code)))
(format t "SQLITE_TEXT=~A~%" (sql-cast "hello" "TEXT"))
(format t "SQLITE_NULL=~A~%" (sql-null-p (sql-cast +sql-null+ "CHAR(10)")))
""",
            dialect="sqlite",
        )
        got = _parse_kv(out)
        self.assertEqual(got.get("SQLITE_BPCHAR"), "0A000")
        self.assertEqual(got.get("SQLITE_CHAR10"), "0A000")
        self.assertEqual(got.get("SQLITE_VARCHAR10"), "0A000")
        self.assertEqual(got.get("SQLITE_TEXT"), "hello")
        self.assertEqual(got.get("SQLITE_NULL"), "T")


if __name__ == "__main__":
    unittest.main()
