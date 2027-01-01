#!/usr/bin/env python3
"""PG 17.12 regress error parity: constraints, delete alias, json_array_length."""
import os
import unittest

from tests.test_pg_fk_default import _run_eval


class TestPgRegressErr1(unittest.TestCase):
    @classmethod
    def setUpClass(cls):
        cls.repo = os.path.abspath(os.path.join(os.path.dirname(__file__), ".."))

    def _eval(self, sql, dialect="pg"):
        return _run_eval(self.repo, sql, dialect)

    # ------------------------------------------------------------------
    # 1. constraints.sql:303 & :305 — ON CONFLICT DO UPDATE twice -> 21000
    # ------------------------------------------------------------------
    def test_pg_on_conflict_do_update_same_row_twice_raises_21000_atomic(self):
        sql = (
            "CREATE TABLE UNIQUE_TBL (i int UNIQUE, t text);"
            "INSERT INTO UNIQUE_TBL VALUES (1, 'one'), (2, 'two'), (4, 'four');"
            "INSERT INTO UNIQUE_TBL VALUES (1, 'a'), (2, 'b'), (2, 'b') "
            "ON CONFLICT (i) DO UPDATE SET t = 'fails';"
        )
        res = self._eval(sql, "pg")
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("21000", res.stdout + res.stderr)
        self.assertIn("cannot affect row a second time", res.stdout + res.stderr)

    def test_pg_on_conflict_do_update_leaves_table_unchanged_on_21000(self):
        # Verify via server-less multi-statement session? Eval aborts on error,
        # so verify with a transaction / server connection.
        import shutil
        import tempfile
        from tests.test_pg_fk_default import _err_sqlstate, _start_server, _stop_server
        from tests.test_pgwire_wave2 import _PgConn, _parse_messages

        tmpdir = tempfile.mkdtemp(prefix="asql_s47_", dir=os.environ.get("TMPDIR", "/tmp"))
        proc = None
        try:
            proc, port = _start_server(self.repo, os.path.join(tmpdir, "pg.db"), "pg")
            c = _PgConn("127.0.0.1", port)
            try:
                _, _, err = _parse_messages(c.simple_query(
                    "CREATE TABLE unique_tbl (i int UNIQUE, t text)"
                ))
                self.assertIsNone(err)
                _, _, err = _parse_messages(c.simple_query(
                    "INSERT INTO unique_tbl VALUES (1, 'one'), (2, 'two'), (4, 'four')"
                ))
                self.assertIsNone(err)

                # Case A: updating existing row 1 then existing row 2 twice
                _, _, err = _parse_messages(c.simple_query(
                    "INSERT INTO unique_tbl VALUES (1, 'a'), (2, 'b'), (2, 'b') "
                    "ON CONFLICT (i) DO UPDATE SET t = 'fails'"
                ))
                self.assertEqual(_err_sqlstate(err), "21000")

                _, rows, err = _parse_messages(c.simple_query(
                    "SELECT i, t FROM unique_tbl ORDER BY i"
                ))
                self.assertIsNone(err)
                self.assertEqual(rows, [[b"1", b"one"], [b"2", b"two"], [b"4", b"four"]])

                # Case B: first updates row 1, second hits row 1 even though WHERE is false
                _, _, err = _parse_messages(c.simple_query(
                    "INSERT INTO unique_tbl VALUES (1, 'x'), (1, 'y') "
                    "ON CONFLICT (i) DO UPDATE SET t = EXCLUDED.t WHERE EXCLUDED.t = 'x'"
                ))
                self.assertEqual(_err_sqlstate(err), "21000")
                _, rows, err = _parse_messages(c.simple_query(
                    "SELECT i, t FROM unique_tbl ORDER BY i"
                ))
                self.assertIsNone(err)
                self.assertEqual(rows, [[b"1", b"one"], [b"2", b"two"], [b"4", b"four"]])

                # Case C: first skipped by WHERE, second updates -> allowed!
                _, _, err = _parse_messages(c.simple_query(
                    "INSERT INTO unique_tbl VALUES (1, 'skip'), (1, 'y') "
                    "ON CONFLICT (i) DO UPDATE SET t = EXCLUDED.t WHERE EXCLUDED.t = 'y'"
                ))
                self.assertIsNone(err)
                _, rows, err = _parse_messages(c.simple_query(
                    "SELECT i, t FROM unique_tbl WHERE i = 1"
                ))
                self.assertIsNone(err)
                self.assertEqual(rows, [[b"1", b"y"]])

                # Case D: newly inserted row conflicted by later tuple in same INSERT -> 21000
                _, _, err = _parse_messages(c.simple_query(
                    "INSERT INTO unique_tbl VALUES (3, 'x'), (3, 'y') "
                    "ON CONFLICT (i) DO UPDATE SET t = EXCLUDED.t"
                ))
                self.assertEqual(_err_sqlstate(err), "21000")
                _, rows, err = _parse_messages(c.simple_query(
                    "SELECT i, t FROM unique_tbl WHERE i = 3"
                ))
                self.assertIsNone(err)
                self.assertEqual(rows, [])

                # Case E: ON CONFLICT DO NOTHING still allows duplicates in same INSERT
                _, _, err = _parse_messages(c.simple_query(
                    "INSERT INTO unique_tbl VALUES (3, 'first'), (3, 'second') "
                    "ON CONFLICT (i) DO NOTHING"
                ))
                self.assertIsNone(err)
                _, rows, err = _parse_messages(c.simple_query(
                    "SELECT i, t FROM unique_tbl WHERE i = 3"
                ))
                self.assertIsNone(err)
                self.assertEqual(rows, [[b"3", b"first"]])
            finally:
                c.close()
        finally:
            _stop_server(proc)
            shutil.rmtree(tmpdir, ignore_errors=True)

    def test_sqlite_on_conflict_do_update_same_row_twice_preserved(self):
        sql = (
            "CREATE TABLE unique_tbl (i INTEGER UNIQUE, t TEXT);"
            "INSERT INTO unique_tbl VALUES (1, 'one'), (2, 'two');"
            "INSERT INTO unique_tbl VALUES (1, 'a'), (2, 'b'), (2, 'b') "
            "ON CONFLICT (i) DO UPDATE SET t = 'ok';"
            "SELECT i, t FROM unique_tbl ORDER BY i;"
        )
        res = self._eval(sql, "sqlite")
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(res.stdout.strip().splitlines(), ["1\tok", "2\tok"])

    # ------------------------------------------------------------------
    # 2. constraints.sql:231 — UPDATE INSERT_TBL SET x = z, z = x -> 23514
    # ------------------------------------------------------------------
    def test_pg_update_column_swap_enforces_check_constraint(self):
        sql = (
            "CREATE TABLE INSERT_TBL (x INT, y TEXT, z INT, "
            "CONSTRAINT INSERT_TBL_CON CHECK (x >= 3 AND y <> 'check failed' AND x < 8), "
            "CHECK (x + z = 0));"
            "INSERT INTO INSERT_TBL VALUES (4, 'Y', -4), (7, 'try again', -7);"
            "UPDATE INSERT_TBL SET x = z, z = x;"
        )
        res = self._eval(sql, "pg")
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("23514", res.stdout + res.stderr)

    def test_pg_update_column_swap_column_level_check(self):
        sql = (
            "CREATE TABLE t (x INT CHECK (x >= 3), z INT);"
            "INSERT INTO t VALUES (4, -4);"
            "UPDATE t SET x = z, z = x;"
        )
        res = self._eval(sql, "pg")
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("23514", res.stdout + res.stderr)

    # ------------------------------------------------------------------
    # 3. json.sql:323 & :325 — json_array_length non-array/scalar -> 22023
    # ------------------------------------------------------------------
    def test_pg_json_array_length_errors_on_non_array_and_scalar(self):
        for expr, needle in [
            ("SELECT json_array_length('{\"f1\":1,\"f2\":[5,6]}')", "non-array"),
            ("SELECT json_array_length('4')", "scalar"),
            ("SELECT json_array_length('\"hello\"')", "scalar"),
            ("SELECT json_array_length('true')", "scalar"),
            ("SELECT json_array_length('null')", "scalar"),
        ]:
            with self.subTest(expr=expr):
                res = self._eval(expr + ";", "pg")
                self.assertNotEqual(res.returncode, 0, res.stdout + res.stderr)
                self.assertIn("22023", res.stdout + res.stderr)
                self.assertIn(needle, res.stdout + res.stderr)

    def test_pg_json_array_length_valid_arrays_and_null(self):
        res = self._eval("SELECT json_array_length('[1,2,3,{\"f1\":1,\"f2\":[5,6]},4]');", "pg")
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(res.stdout.strip(), "5")

        res = self._eval("SELECT json_array_length('[]');", "pg")
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(res.stdout.strip(), "0")

        res = self._eval("SELECT json_array_length(NULL);", "pg")
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(res.stdout.strip(), "\\N")

    def test_sqlite_json_array_length_non_array_returns_zero(self):
        for expr in [
            "SELECT json_array_length('{\"f1\":1,\"f2\":[5,6]}')",
            "SELECT json_array_length('4')",
        ]:
            with self.subTest(expr=expr):
                res = self._eval(expr + ";", "sqlite")
                self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
                self.assertEqual(res.stdout.strip(), "0")

    # ------------------------------------------------------------------
    # 4. delete.sql:16 — DELETE FROM t alias WHERE t.col -> 42P01
    # ------------------------------------------------------------------
    def test_pg_delete_hidden_table_ref_raises_42P01_even_when_empty(self):
        sql = (
            "CREATE TABLE delete_test (id INT PRIMARY KEY, a INT, b text);"
            "DELETE FROM delete_test dt WHERE delete_test.a > 25;"
        )
        res = self._eval(sql, "pg")
        self.assertNotEqual(res.returncode, 0)
        self.assertIn("42P01", res.stdout + res.stderr)
        self.assertIn('invalid reference to FROM-clause entry for table "delete_test"',
                      res.stdout + res.stderr)

    def test_pg_delete_hidden_table_ref_in_returning_and_pk_fast_path(self):
        for stmt in [
            "DELETE FROM delete_test dt WHERE delete_test.id = 1;",
            "DELETE FROM delete_test dt RETURNING delete_test.a;",
        ]:
            with self.subTest(stmt=stmt):
                sql = (
                    "CREATE TABLE delete_test (id INTEGER PRIMARY KEY, a INT);"
                    "INSERT INTO delete_test VALUES (1, 10);"
                    + stmt
                )
                res = self._eval(sql, "pg")
                self.assertNotEqual(res.returncode, 0)
                self.assertIn("42P01", res.stdout + res.stderr)

    def test_pg_delete_alias_allows_valid_alias_and_subquery_shadow(self):
        sql = (
            "CREATE TABLE delete_test (id INT PRIMARY KEY, a INT);"
            "INSERT INTO delete_test VALUES (1, 10), (2, 50), (3, 100);"
            "DELETE FROM delete_test AS dt WHERE dt.a > 75;"
            "DELETE FROM delete_test dt WHERE EXISTS "
            "(SELECT 1 FROM delete_test WHERE delete_test.a = dt.a AND dt.a = 50);"
            "SELECT id, a FROM delete_test ORDER BY id;"
        )
        res = self._eval(sql, "pg")
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)
        self.assertEqual(res.stdout.strip().splitlines(), ["1\t10"])

    def test_sqlite_delete_alias_empty_table_preserved(self):
        sql = (
            "CREATE TABLE delete_test (id INTEGER PRIMARY KEY, a INT);"
            "DELETE FROM delete_test dt WHERE delete_test.a > 25;"
        )
        res = self._eval(sql, "sqlite")
        self.assertEqual(res.returncode, 0, res.stdout + res.stderr)


if __name__ == "__main__":
    unittest.main()
