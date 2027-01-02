"""Wave 36 Slice S155: Constraints & FK helpers (PG dialect).

Covers:
1. fk-key-change-map in PostgreSQL dialect records float sign-bit changes
   (-0.0d0 -> +0.0d0 and +0.0d0 -> -0.0d0) even though both share SQL-VALUE-KEY 0,
   matching PG foreign_key.sql:1184-1197 ON UPDATE CASCADE semantics.
2. fk-key-change-map emits no update entry when float sign bits are unchanged.
3. fk-apply-cascade-update-rows propagates the updated sign bit to child rows.
4. SQLite dialect parity: fk-key-change-map does not record sign-only float changes
   when *sql-dialect* is :sqlite.
5. Core PG constraint checks: CHECK (NULL passes, FALSE raises 23514),
   MATCH FULL (mixed NULL raises 23503, all-NULL passes), and
   DEFERRABLE INITIALLY DEFERRED FK (fails with 23503 on COMMIT).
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


class TestPgW36S155Constraints(unittest.TestCase):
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

    def test_fk_key_change_map_float_sign_pg(self) -> None:
        body = """(let ((asql.util:*sql-dialect* :postgres))
  ;; Composite key (-0.0d0, -0.0d0) -> (+0.0d0, -0.0d0)
  (multiple-value-bind (rem upd)
      (asql.exec:fk-key-change-map
       (list (vector -0.0d0 -0.0d0))
       (list (vector 0.0d0 -0.0d0))
       '(0 1))
    (let ((vals (gethash '(0 0) upd)))
      (format t "KV\tcomp_rem\t~D~%" (hash-table-count rem))
      (format t "KV\tcomp_upd\t~D~%" (hash-table-count upd))
      (format t "KV\tcomp_s0\t~A~%" (if vals (float-sign (first vals)) "NIL"))
      (format t "KV\tcomp_s1\t~A~%" (if vals (float-sign (second vals)) "NIL"))))
  ;; Single-column key +0.0d0 -> -0.0d0
  (multiple-value-bind (rem upd)
      (asql.exec:fk-key-change-map
       (list (vector 0.0d0))
       (list (vector -0.0d0))
       '(0))
    (declare (ignore rem))
    (let ((vals (gethash 0 upd)))
      (format t "KV\trev_upd\t~D~%" (hash-table-count upd))
      (format t "KV\trev_s0\t~A~%" (if vals (float-sign (first vals)) "NIL"))))
  ;; Unchanged sign (-0.0d0, -0.0d0) -> (-0.0d0, -0.0d0) must not emit update
  (multiple-value-bind (rem upd)
      (asql.exec:fk-key-change-map
       (list (vector -0.0d0 -0.0d0))
       (list (vector -0.0d0 -0.0d0))
       '(0 1))
    (declare (ignore rem))
    (format t "KV\tsame_upd\t~D~%" (hash-table-count upd))))"""
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["comp_rem"], "0")
        self.assertEqual(kv["comp_upd"], "1")
        self.assertEqual(kv["comp_s0"], "1.0d0")
        self.assertEqual(kv["comp_s1"], "-1.0d0")
        self.assertEqual(kv["rev_upd"], "1")
        self.assertEqual(kv["rev_s0"], "-1.0d0")
        self.assertEqual(kv["same_upd"], "0")

    def test_fk_apply_cascade_update_rows_float_sign_pg(self) -> None:
        body = """(let* ((asql.util:*sql-dialect* :postgres)
       (db (asql.exec:open-db)))
  (asql.exec:execute-sql db "CREATE TABLE p (a float8, b float8, PRIMARY KEY (a, b))")
  (asql.exec:execute-sql db "CREATE TABLE c (x float8, y float8, FOREIGN KEY (x, y) REFERENCES p (a, b) ON UPDATE CASCADE)")
  (asql.exec:execute-sql db "INSERT INTO p VALUES (-0.0, -0.0)")
  (asql.exec:execute-sql db "INSERT INTO c VALUES (-0.0, -0.0)")
  (let* ((ctbl (asql.exec::find-table db "c"))
         (old-rows (list (vector -0.0d0 -0.0d0)))
         (new-rows (list (vector 0.0d0 -0.0d0))))
    (multiple-value-bind (rem upd)
        (asql.exec:fk-key-change-map old-rows new-rows '(0 1))
      (declare (ignore rem))
      (multiple-value-bind (out changed)
          (asql.exec:fk-apply-cascade-update-rows ctbl '(0 1) upd db nil)
        (declare (ignore out))
        (format t "KV\tchanged\t~D~%" (length changed))
        (format t "KV\tx_sign\t~A~%" (float-sign (aref (first changed) 0)))
        (format t "KV\ty_sign\t~A~%" (float-sign (aref (first changed) 1)))))))"""
        kv = _parse_kv_lines(_run_lisp(body, dialect="pg"))
        self.assertEqual(kv["changed"], "1")
        self.assertEqual(kv["x_sign"], "1.0d0")
        self.assertEqual(kv["y_sign"], "-1.0d0")

    def test_fk_key_change_map_sqlite_parity(self) -> None:
        body = """(let ((asql.util:*sql-dialect* :sqlite))
  (multiple-value-bind (rem upd)
      (asql.exec:fk-key-change-map
       (list (vector -0.0d0 -0.0d0))
       (list (vector 0.0d0 -0.0d0))
       '(0 1))
    (format t "KV\tsqlite_rem\t~D~%" (hash-table-count rem))
    (format t "KV\tsqlite_upd\t~D~%" (hash-table-count upd))))"""
        kv = _parse_kv_lines(_run_lisp(body, dialect="sqlite"))
        self.assertEqual(kv["sqlite_rem"], "0")
        self.assertEqual(kv["sqlite_upd"], "0")

    def test_pg_check_match_full_and_deferred_fk(self) -> None:
        queries = [
            "CREATE TABLE chk (x int, z int, CHECK (x >= 0 AND z < 0))",
            "INSERT INTO chk VALUES (1, -1)",
            "INSERT INTO chk VALUES (NULL, -1)",
            "INSERT INTO chk VALUES (-1, -1)",
            "CREATE TABLE pm (a int, b int, PRIMARY KEY (a, b))",
            "CREATE TABLE cm (x int, y int, FOREIGN KEY (x, y) REFERENCES pm (a, b) MATCH FULL)",
            "INSERT INTO pm VALUES (1, 2)",
            "INSERT INTO cm VALUES (NULL, NULL)",
            "INSERT INTO cm VALUES (1, NULL)",
            "CREATE TABLE pd (id int PRIMARY KEY)",
            "CREATE TABLE cd (id int PRIMARY KEY, fk int REFERENCES pd DEFERRABLE INITIALLY DEFERRED)",
            "BEGIN",
            "INSERT INTO cd VALUES (1, 999)",
            "COMMIT",
        ]
        kv = self._eval_queries(queries, dialect="pg")
        self.assertTrue(kv["q1"].startswith("OK:"), kv)
        self.assertTrue(kv["q2"].startswith("OK:"), kv)
        self.assertEqual(kv["q3"], "ERR:23514", kv)
        self.assertTrue(kv["q7"].startswith("OK:"), kv)
        self.assertEqual(kv["q8"], "ERR:23503", kv)
        self.assertTrue(kv["q12"].startswith("OK:"), kv)
        self.assertEqual(kv["q13"], "ERR:23503", kv)


if __name__ == "__main__":
    unittest.main()
