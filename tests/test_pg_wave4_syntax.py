#!/usr/bin/env python3
"""Unit tests for Wave 4 PostgreSQL syntax lowerings in src/sql/parser.lisp.

Covers:
  - POSITION(sub IN str) -> instr(str, sub)
  - SUBSTRING(s FROM a [FOR b]) -> substr(s, a[, b])
  - TRIM([LEADING | TRAILING | BOTH] [chars] FROM str) -> ltrim/rtrim/trim
  - expr = ANY/SOME (subquery) -> expr IN (subquery)
  - expr <> ALL (subquery) -> expr NOT IN (subquery)
  - Clean 42601 refusal for deferred syntax (>= ALL, STRING_AGG ORDER BY)
"""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestPgWave4Syntax(unittest.TestCase):
    _srv: subprocess.Popen[bytes] | None = None
    _client: pg_oracle.PgWireClient | None = None
    _tmp: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.mkdtemp(prefix="asql-wave4-syntax-")
        db_path = os.path.join(cls._tmp, "syntax.db")
        cls._srv, port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, db_path
        )
        cls._client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        cls._exec("CREATE TABLE items (id INT PRIMARY KEY, price INT, grp INT, tag TEXT)")
        cls._exec(
            "INSERT INTO items VALUES "
            "(1, 10, 1, 'alpha'), "
            "(2, 20, 1, 'beta'), "
            "(3, 30, 2, 'gamma'), "
            "(4, NULL, 3, 'delta')"
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls._client is not None:
            cls._client.close()
            cls._client = None
        if cls._srv is not None:
            cls._srv.terminate()
            try:
                cls._srv.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls._srv.kill()
            if cls._srv.stdout is not None:
                cls._srv.stdout.close()
            if cls._srv.stderr is not None:
                cls._srv.stderr.close()
            cls._srv = None
        if cls._tmp:
            shutil.rmtree(cls._tmp, ignore_errors=True)
            cls._tmp = ""

    @classmethod
    def _exec(cls, sql: str) -> dict:
        assert cls._client is not None
        return cls._client.simple_query(sql)

    def _rows(self, sql: str) -> list[list[str | None]]:
        res = self._exec(sql)
        self.assertIsNone(res["sqlstate"], f"unexpected error for {sql!r}: {res}")
        return res["rows"]

    def test_position_basic_and_missing(self) -> None:
        self.assertEqual(
            self._rows("SELECT POSITION('world' IN 'hello world'), POSITION('xyz' IN 'hello world')"),
            [["7", "0"]],
        )

    def test_position_nulls_and_empty_needle(self) -> None:
        self.assertEqual(
            self._rows(
                "SELECT POSITION(NULL IN 'hello'), "
                "POSITION('a' IN NULL), "
                "POSITION('' IN 'hello')"
            ),
            [[None, None, "1"]],
        )

    def test_position_expressions(self) -> None:
        self.assertEqual(
            self._rows("SELECT POSITION('b' || 'c' IN 'ab' || 'cd')"),
            [["2"]],
        )

    def test_substring_from_for(self) -> None:
        self.assertEqual(
            self._rows("SELECT SUBSTRING('postgresql' FROM 1 FOR 4), SUBSTRING('postgresql' FROM 5 FOR 3)"),
            [["post", "gre"]],
        )

    def test_substring_from_without_for(self) -> None:
        self.assertEqual(
            self._rows("SELECT SUBSTRING('postgresql' FROM 5), SUBSTRING('abc' FROM 10)"),
            [["gresql", ""]],
        )

    def test_substring_nulls_and_zero_len(self) -> None:
        self.assertEqual(
            self._rows(
                "SELECT SUBSTRING(NULL FROM 1 FOR 4), "
                "SUBSTRING('postgresql' FROM NULL), "
                "SUBSTRING('postgresql' FROM 1 FOR NULL), "
                "SUBSTRING('postgresql' FROM 1 FOR 0)"
            ),
            [[None, None, None, ""]],
        )

    def test_trim_directions_with_chars(self) -> None:
        self.assertEqual(
            self._rows(
                "SELECT TRIM(LEADING 'x' FROM 'xxhelloxx'), "
                "TRIM(TRAILING 'x' FROM 'xxhelloxx'), "
                "TRIM(BOTH 'x' FROM 'xxhelloxx')"
            ),
            [["helloxx", "xxhello", "hello"]],
        )

    def test_trim_chars_without_direction(self) -> None:
        self.assertEqual(
            self._rows("SELECT TRIM('x' FROM 'xxhelloxx')"),
            [["hello"]],
        )

    def test_trim_default_whitespace(self) -> None:
        self.assertEqual(
            self._rows(
                "SELECT TRIM(LEADING FROM '  hi  '), "
                "TRIM(TRAILING FROM '  hi  '), "
                "TRIM(BOTH FROM '  hi  '), "
                "TRIM(FROM '  hi  ')"
            ),
            [["hi  ", "  hi", "hi", "hi"]],
        )

    def test_trim_null_input(self) -> None:
        self.assertEqual(
            self._rows("SELECT TRIM(LEADING 'x' FROM NULL), TRIM(TRAILING 'x' FROM NULL), TRIM('x' FROM NULL)"),
            [[None, None, None]],
        )

    def test_eq_any_and_some_subquery(self) -> None:
        self.assertEqual(
            self._rows("SELECT id FROM items WHERE price = ANY (SELECT price FROM items WHERE grp IN (1, 2)) ORDER BY id"),
            [["1"], ["2"], ["3"]],
        )
        self.assertEqual(
            self._rows("SELECT id FROM items WHERE price = SOME (SELECT price FROM items WHERE grp = 2) ORDER BY id"),
            [["3"]],
        )

    def test_eq_any_empty_and_nulls(self) -> None:
        # Empty subquery -> FALSE (no rows).
        self.assertEqual(
            self._rows("SELECT id FROM items WHERE price = ANY (SELECT price FROM items WHERE grp = 999)"),
            [],
        )
        # Subquery containing NULL still matches non-NULL hits; non-matches are UNKNOWN (filtered out).
        self.assertEqual(
            self._rows("SELECT id FROM items WHERE price = ANY (SELECT price FROM items WHERE grp IN (2, 3)) ORDER BY id"),
            [["3"]],
        )

    def test_ne_all_subquery_empty_and_nulls(self) -> None:
        # Empty subquery -> TRUE (all rows, including NULL price).
        self.assertEqual(
            self._rows("SELECT id FROM items WHERE price <> ALL (SELECT price FROM items WHERE grp = 999) ORDER BY id"),
            [["1"], ["2"], ["3"], ["4"]],
        )
        # Non-empty without NULL -> excludes matched rows and NULL lhs.
        self.assertEqual(
            self._rows("SELECT id FROM items WHERE price <> ALL (SELECT price FROM items WHERE grp = 2) ORDER BY id"),
            [["1"], ["2"]],
        )
        # Subquery containing NULL -> UNKNOWN for every row (NOT IN semantics).
        self.assertEqual(
            self._rows("SELECT id FROM items WHERE price <> ALL (SELECT price FROM items WHERE grp IN (2, 3)) ORDER BY id"),
            [],
        )

    def test_all_and_string_agg_order_by_now_supported(self) -> None:
        self.assertEqual(
            self._rows("SELECT id FROM items WHERE price >= ALL (SELECT price FROM items WHERE grp = 2) ORDER BY id"),
            [["3"]],
        )
        self.assertEqual(
            self._rows("SELECT grp, STRING_AGG(tag, ',' ORDER BY tag DESC) FROM items GROUP BY grp ORDER BY grp"),
            [["1", "beta,alpha"], ["2", "gamma"], ["3", "delta"]],
        )


if __name__ == "__main__":
    unittest.main()
