#!/usr/bin/env python3
"""Wave 46 S224 tests: PG 17.12 __asql_pg_overlay and CAST(... AS NAME).

Covers src/exec/operators.lisp:
1. `__asql_pg_overlay(s, rep, start [, len])`:
   - `strings.sql` L390, L392, L394, L396 patterns (3-arg and 4-arg)
   - `strings.sql` L847..L849 bytea overlay patterns via `encode(..., 'escape')`
   - Edge cases: `FOR 0`, `start = 1`, `start > length(s)`, empty `s` / `rep`,
     `len > length(s)`, Unicode characters, numeric/string coercion of start/len
   - STRICT NULL semantics (NULL in any arg -> NULL, even with invalid other arg)
   - SQLSTATEs: 22011 (`negative substring length not allowed`) for `start <= 0`
     or negative `FOR`, 42883 (wrong arity), 22003 (int4 / start+len overflow)
   - Type/JSON AST helpers (`%pg-infer-scalar-type`, `%pg-json-ast-kind`)
2. `CAST(... AS NAME)` / `::name` and `name` -> `text` / `varchar` / `char(n)`:
   - `strings.sql` L103, L119 (`CAST(name 'namefield' AS text/varchar)`)
   - `strings.sql` L426..L427, L502..L503 (`'abc'::name [NOT] LIKE/ILIKE '_b_'`)
   - `subselect.sql` patterns (`'foo'::text IN (SELECT 'bar'::name UNION ALL ...)`)
   - 63 UTF-8 byte truncation without splitting 2-, 3-, or 4-byte UTF-8 chars
   - Direct `cast-expr` AST evaluation for `CHAR(n)` / `BPCHAR(n)` / `CHARACTER(n)`
     (right-padding & explicit truncation) and `VARCHAR(n)` (truncation without padding)
   - `CHAR(0)` / `VARCHAR(0)` raises SQLSTATE 22023
   - `NULL::name`, `pg_typeof('abc'::name) = 'name'`, disallowed casts (int/bool/json/jsonb/bytea -> name -> 42846)
3. SQLite dialect parity (`ASQL_DIALECT=sqlite`):
   - `__asql_pg_overlay` is rejected
   - `CAST('abc' AS NAME)` is rejected
"""

from __future__ import annotations

import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")


def _lisp_str(s: str) -> str:
    return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'


def _run_lisp(body: str, dialect: str = "pg") -> str:
    env = dict(os.environ)
    bin_dir = os.path.dirname(ARTERIAL_BIN)
    if bin_dir:
        env["PATH"] = bin_dir + os.pathsep + env.get("PATH", "")
    env["ARTERIAL_BIN"] = ARTERIAL_BIN
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    driver = (
        f'(load {_lisp_str(LOAD_LISP)} :verbose nil :print nil)\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'      (db (open-db ":memory:")))\n'
        f'  (unwind-protect\n'
        f'      (progn {body})\n'
        f'    (close-db db)))\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
    finally:
        try:
            os.unlink(path)
        except OSError:
            pass
    if proc.returncode != 0:
        raise AssertionError(
            f"arterial exited {proc.returncode}\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout.strip()


def _run_sql(statements: list[str], dialect: str = "pg") -> list[str]:
    exec_forms = "\n".join(
        f"""
        (handler-case
            (let ((res (exec-statement db (asql.sql:parse-sql {_lisp_str(stmt)}) nil)))
              (let ((rows (and (typep res 'asql.exec::exec-result)
                               (asql.exec::exec-result-rows res))))
                (if rows
                    (dolist (r rows)
                      (format t "ROW|~{{~A~^|~}}~%"
                              (map 'list (lambda (v)
                                           (if (sql-null-p v) "<NULL>" v))
                                   r)))
                    (format t "OK~%"))))
          (sql-runtime-error (e)
            (format t "ERR|~A|~A~%"
                    (asql-error-code e)
                    (asql-error-message e)))
          (asql-error (e)
            (format t "ERR|~A|~A~%"
                    (asql-error-code e)
                    (asql-error-message e)))
          (error (e)
            (format t "ERR|CL|~A~%" e)))"""
        for stmt in statements
    )
    out = _run_lisp(exec_forms, dialect=dialect)
    return out.splitlines() if out else []


class TestPgWave46S224Overlay(unittest.TestCase):
    def test_overlay_strings_sql_and_edge_cases(self) -> None:
        stmts = [
            # strings.sql L390, L392, L394, L396
            "SELECT __asql_pg_overlay('abcdef', '45', 4)",
            "SELECT __asql_pg_overlay('yabadoo', 'daba', 5)",
            "SELECT __asql_pg_overlay('yabadoo', 'daba', 5, 0)",
            "SELECT __asql_pg_overlay('babosa', 'ubb', 2, 4)",
            # Edge cases
            "SELECT __asql_pg_overlay('abc', 'X', 1, 0)",
            "SELECT __asql_pg_overlay('abc', 'X', 1)",
            "SELECT __asql_pg_overlay('abc', 'XY', 10)",
            "SELECT __asql_pg_overlay('abc', 'XY', 10, 5)",
            "SELECT __asql_pg_overlay('abc', 'XY', 10, 0)",
            "SELECT __asql_pg_overlay('abc', '', 2, 1)",
            "SELECT __asql_pg_overlay('abc', '', 2)",
            "SELECT __asql_pg_overlay('', 'XY', 1)",
            "SELECT __asql_pg_overlay('', 'XY', 5, 3)",
            "SELECT __asql_pg_overlay('abcdef', 'XY', 1, 100)",
            "SELECT __asql_pg_overlay('abcdef', 'XY', 2, 100)",
            "SELECT __asql_pg_overlay('café', 'É', 4, 1)",
            # Coercible start/len
            "SELECT __asql_pg_overlay('abcdef', '45', '4')",
            "SELECT __asql_pg_overlay('abcdef', '45', 4, '2')",
            # STRICT NULL semantics (including bad sibling arg)
            "SELECT __asql_pg_overlay(NULL, '45', 4)",
            "SELECT __asql_pg_overlay('abcdef', NULL, 4)",
            "SELECT __asql_pg_overlay('abcdef', '45', NULL)",
            "SELECT __asql_pg_overlay('abcdef', '45', 4, NULL)",
            "SELECT __asql_pg_overlay(NULL, '45', 0, -1)",
            "SELECT __asql_pg_overlay('abcdef', '45', NULL, -1)",
            "SELECT __asql_pg_overlay('abcdef', '45', 0, NULL)",
            "SELECT __asql_pg_overlay(NULL, '45', 'bad', 999999999999)",
        ]
        expected = [
            "ROW|abc45f",
            "ROW|yabadaba",
            "ROW|yabadabadoo",
            "ROW|bubba",
            "ROW|Xabc",
            "ROW|Xbc",
            "ROW|abcXY",
            "ROW|abcXY",
            "ROW|abcXY",
            "ROW|ac",
            "ROW|abc",
            "ROW|XY",
            "ROW|XY",
            "ROW|XY",
            "ROW|aXY",
            "ROW|cafÉ",
            "ROW|abc45f",
            "ROW|abc45f",
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|<NULL>",
        ]
        self.assertEqual(_run_sql(stmts), expected)

    def test_overlay_errors_and_bytea(self) -> None:
        stmts = [
            # Negative FOR -> 22011
            "SELECT __asql_pg_overlay('abcdef', '45', 4, -1)",
            # start <= 0 -> 22011
            "SELECT __asql_pg_overlay('abcdef', '45', 0)",
            "SELECT __asql_pg_overlay('abcdef', '45', 0, 2)",
            "SELECT __asql_pg_overlay('abcdef', '45', -2)",
            "SELECT __asql_pg_overlay('abcdef', '45', -2, 1)",
            "SELECT __asql_pg_overlay('abcdef', '45', 0, -1)",
            # Wrong arity -> 42883
            "SELECT __asql_pg_overlay('abcdef', '45')",
            "SELECT __asql_pg_overlay('abcdef', '45', 4, 2, 1)",
            # int4 overflow / start + len overflow -> 22003
            "SELECT __asql_pg_overlay('abcdef', '45', 2147483647, 1)",
            "SELECT __asql_pg_overlay('abcdef', '45', 2147483648)",
            # Invalid int syntax -> 22P02
            "SELECT __asql_pg_overlay('abcdef', '45', 'nope')",
        ]
        out = _run_sql(stmts)
        self.assertEqual(len(out), len(stmts))
        for i in range(6):
            self.assertTrue(out[i].startswith("ERR|22011|"), out[i])
            self.assertIn("negative substring length not allowed", out[i])
        self.assertTrue(out[6].startswith("ERR|42883|"), out[6])
        self.assertTrue(out[7].startswith("ERR|42883|"), out[7])
        self.assertTrue(out[8].startswith("ERR|22003|"), out[8])
        self.assertTrue(out[9].startswith("ERR|22003|"), out[9])
        self.assertTrue(out[10].startswith("ERR|22P02|"), out[10])

        # Bytea overlay (strings.sql L847..L849) via direct octet-vec eval
        body = """
        (let ((ec (make-ectx :db db)))
          (flet ((check-bytes (a b st len)
                   (let* ((args (append (list (make-lit-expr :value a)
                                              (make-lit-expr :value b)
                                              (make-lit-expr :value st))
                                        (when len (list (make-lit-expr :value len)))))
                          (res (eval-expr (make-func-expr :name "__asql_pg_overlay" :args args) ec)))
                     (format t "BYTES|~{~D~^,~}~%" (coerce res 'list)))))
            (let ((s (coerce #(84 104 0 111 109 97 115) '(vector (unsigned-byte 8))))
                  (r1 (coerce #(84 104 1 111 109 97 115) '(vector (unsigned-byte 8))))
                  (r2 (coerce #(2 3) '(vector (unsigned-byte 8)))))
              (check-bytes s r1 2 nil)
              (check-bytes s r2 8 nil)
              (check-bytes s r2 5 3))))
        """
        bytea_out = _run_lisp(body).splitlines()
        self.assertEqual(
            bytea_out,
            [
                "BYTES|84,84,104,1,111,109,97,115",
                "BYTES|84,104,0,111,109,97,115,2,3",
                "BYTES|84,104,0,111,2,3",
            ],
        )

    def test_overlay_type_and_json_ast_helpers(self) -> None:
        body = """
        (let ((ec (make-ectx :db db))
              (e-txt (make-func-expr :name "__asql_pg_overlay"
                                     :args (list (make-lit-expr :value "abc")
                                                 (make-lit-expr :value "x")
                                                 (make-lit-expr :value 1))))
              (e-byt (make-func-expr :name "__asql_pg_overlay"
                                     :args (list (make-cast-expr :arg (make-lit-expr :value "abc") :type "BYTEA")
                                                 (make-cast-expr :arg (make-lit-expr :value "x") :type "BYTEA")
                                                 (make-lit-expr :value 1)))))
          (format t "ST_TXT=~A~%" (%pg-infer-scalar-type e-txt ec))
          (format t "ST_BYT=~A~%" (%pg-infer-scalar-type e-byt ec))
          (format t "JK_TXT=~S~%" (%pg-json-ast-kind e-txt ec))
          (format t "JK_BYT=~S~%" (%pg-json-ast-kind e-byt ec)))
        """
        lines = _run_lisp(body).splitlines()
        self.assertEqual(
            lines,
            [
                "ST_TXT=text",
                "ST_BYT=bytea",
                "JK_TXT=:TEXT",
                'JK_BYT=(:DISALLOWED "bytea")',
            ],
        )


class TestPgWave46S224NameCast(unittest.TestCase):
    def test_name_cast_strings_and_subselect(self) -> None:
        stmts = [
            # strings.sql L103, L119
            'SELECT CAST(name \'namefield\' AS text) AS "text(name)"',
            'SELECT CAST(name \'namefield\' AS varchar) AS "varchar(name)"',
            # strings.sql L426..L427, L502..L503
            "SELECT 'abc'::name LIKE '_b_' AS \"true\"",
            "SELECT 'abc'::name NOT LIKE '_b_' AS \"false\"",
            "SELECT 'ABC'::name ILIKE '_b_' AS \"true\"",
            "SELECT 'ABC'::name NOT ILIKE '_b_' AS \"false\"",
            # subselect.sql
            "SELECT 'foo'::text IN (SELECT 'bar'::name UNION ALL SELECT 'bar'::name)",
            "SELECT '1'::text IN (SELECT '1'::name UNION ALL SELECT '1'::name)",
            # NULL & trailing whitespace preserved on text -> name & pg_typeof
            "SELECT NULL::name",
            "SELECT NULL::text::name",
            "SELECT pg_typeof('abc'::name)",
            "SELECT length('abc  '::name)",
            "SELECT CAST(123::text AS name)",
        ]
        expected = [
            "ROW|namefield",
            "ROW|namefield",
            "ROW|1",
            "ROW|0",
            "ROW|1",
            "ROW|0",
            "ROW|0",
            "ROW|1",
            "ROW|<NULL>",
            "ROW|<NULL>",
            "ROW|name",
            "ROW|5",
            "ROW|123",
        ]
        self.assertEqual(_run_sql(stmts), expected)

    def test_name_utf8_63_byte_truncation(self) -> None:
        s63 = "a" * 63
        s70 = "a" * 70
        # 62 ASCII bytes + 2-byte 'é' (U+00E9) = 64 bytes -> must drop 'é' (62 bytes)
        s62_e = "a" * 62 + "\u00e9"
        # 61 ASCII bytes + 2-byte 'é' = 63 bytes -> must keep 'é' (63 bytes)
        s61_e = "a" * 61 + "\u00e9"
        # 61 ASCII bytes + 3-byte '€' (U+20AC) = 64 bytes -> must drop '€' (61 bytes)
        s61_eur = "a" * 61 + "\u20ac"
        # 60 ASCII bytes + 3-byte '€' = 63 bytes -> must keep '€' (63 bytes)
        s60_eur = "a" * 60 + "\u20ac"
        # 60 ASCII bytes + 4-byte '😀' (U+1F600) = 64 bytes -> must drop '😀' (60 bytes)
        s60_emo = "a" * 60 + "\U0001f600"
        # 59 ASCII bytes + 4-byte '😀' = 63 bytes -> must keep '😀' (63 bytes)
        s59_emo = "a" * 59 + "\U0001f600"

        stmts = [
            f"SELECT CAST('{s63}' AS name)",
            f"SELECT CAST('{s70}' AS name)",
            f"SELECT CAST('{s62_e}' AS name)",
            f"SELECT CAST('{s61_e}' AS name)",
            f"SELECT CAST('{s61_eur}' AS name)",
            f"SELECT CAST('{s60_eur}' AS name)",
            f"SELECT CAST('{s60_emo}' AS name)",
            f"SELECT CAST('{s59_emo}' AS name)",
        ]
        expected = [
            f"ROW|{s63}",
            f"ROW|{s63}",
            f"ROW|{'a' * 62}",
            f"ROW|{s61_e}",
            f"ROW|{'a' * 61}",
            f"ROW|{s60_eur}",
            f"ROW|{'a' * 60}",
            f"ROW|{s59_emo}",
        ]
        self.assertEqual(_run_sql(stmts), expected)

    def test_name_to_char_n_and_varchar_n_ast(self) -> None:
        # Exercise direct cast-expr AST nodes with preserved typmods (CHAR(n), BPCHAR(n),
        # CHARACTER(n), VARCHAR(n), CHARACTER VARYING(n)), matching strings.sql:113.
        body = """
        (let ((ec (make-ectx :db db)))
          (flet ((chk (label val target)
                   (let* ((inner (make-cast-expr :arg (make-lit-expr :value val) :type "NAME"))
                          (outer (make-cast-expr :arg inner :type target))
                          (res (eval-expr outer ec)))
                     (format t "~A|[~A]|~D~%"
                             label
                             (if (sql-null-p res) "NULL" res)
                             (if (sql-null-p res) -1 (length res))))))
            (chk "CHAR10" "namefield" "CHAR(10)")
            (chk "BPCHAR10" "namefield" "BPCHAR(10)")
            (chk "CHARACTER10" "namefield" "CHARACTER(10)")
            (chk "CHAR4" "namefield" "CHAR(4)")
            (chk "VARCHAR20" "namefield" "VARCHAR(20)")
            (chk "VARCHAR4" "namefield" "VARCHAR(4)")
            (chk "CV10" "namefield" "CHARACTER VARYING(10)")
            (chk "CV4" "namefield" "CHARACTER VARYING(4)")
            (chk "CHAR_NULL" :null "CHAR(10)")
            (handler-case
                (progn
                  (eval-expr (make-cast-expr :arg (make-lit-expr :value "x") :type "CHAR(0)") ec)
                  (format t "CHAR0|OK~%"))
              (sql-runtime-error (e)
                (format t "CHAR0|ERR|~A~%" (asql-error-code e))))))
        """
        out = _run_lisp(body).splitlines()
        self.assertEqual(
            out,
            [
                "CHAR10|[namefield ]|10",
                "BPCHAR10|[namefield ]|10",
                "CHARACTER10|[namefield ]|10",
                "CHAR4|[name]|4",
                "VARCHAR20|[namefield]|9",
                "VARCHAR4|[name]|4",
                "CV10|[namefield]|9",
                "CV4|[name]|4",
                "CHAR_NULL|[NULL]|-1",
                "CHAR0|ERR|22023",
            ],
        )

    def test_name_disallowed_casts_and_sqlite_mode(self) -> None:
        stmts = [
            "SELECT CAST(123 AS name)",
            "SELECT CAST(1.5 AS name)",
            "SELECT CAST(true AS name)",
            "SELECT CAST('{\"a\":1}'::json AS name)",
            "SELECT CAST('{\"a\":1}'::jsonb AS name)",
            "SELECT CAST('abc'::bytea AS name)",
            "SELECT CAST('{\"a\":1}'::name AS json)",
            "SELECT CAST('{\"a\":1}'::name AS jsonb)",
        ]
        out = _run_sql(stmts)
        self.assertEqual(len(out), len(stmts))
        for line in out:
            self.assertTrue(line.startswith("ERR|42846|"), line)

        # SQLite mode must stay unchanged
        sq_out = _run_sql(
            [
                "SELECT __asql_pg_overlay('abcdef', '45', 4)",
                "SELECT CAST('abc' AS NAME)",
            ],
            dialect="sqlite",
        )
        self.assertEqual(len(sq_out), 2)
        self.assertTrue(sq_out[0].startswith("ERR|"), sq_out[0])
        self.assertTrue(sq_out[1].startswith("ERR|0A000|"), sq_out[1])


if __name__ == "__main__":
    unittest.main()
