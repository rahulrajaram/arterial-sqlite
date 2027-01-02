"""Wave 32 Slice S128: PG UPDATE ... FROM ... RETURNING and hidden-alias checks.

Covers:
- UPDATE ... FROM ... RETURNING * expands target + FROM columns in PG dialect
  (post-UPDATE target values + matched FROM row), matching PostgreSQL 17.12.
- UPDATE ... FROM ... RETURNING foo.*, bar.b2 AS bval / bar.* / nonexistent.*
- UPDATE ... AS t SET b = update_test.b + 10 (update.sql:89) -> 42P01 when the
  base table name is hidden by alias t; allowed when re-exposed in FROM.
- DELETE ... USING ... RETURNING * sanity check.
- SQLite parity: UPDATE ... FROM ... RETURNING * returns target columns only.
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
if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

from pg_regress_diff import EphemeralPostgres  # noqa: E402


def _find_arterial() -> str:
    bin_path = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial")
    if not bin_path:
        raise unittest.SkipTest("ARTERIAL_BIN not set and arterial not on PATH")
    return bin_path


def _find_pg_bin() -> str | None:
    cand = os.environ.get("PG_BIN")
    if cand and os.path.isfile(os.path.join(cand, "initdb")):
        return cand
    found = shutil.which("initdb")
    return os.path.dirname(os.path.realpath(found)) if found else None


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
            _, k, v = line.split("\t", 2)
            res[k] = v
    return res


def _pg_exec_rows(client, sql: str) -> tuple[list[str] | None, list[list[str | None]], str | None]:
    res = client.query(sql)
    if res.get("error"):
        return None, [], res["error"]["code"]
    cols = res.get("columns")
    rows = res.get("rows") or []
    return cols, rows, None


class TestPgW32S128Returning(unittest.TestCase):
    def test_update_from_returning_pg(self) -> None:
        lisp = r'''
(defun fmt-res (db sql)
  (handler-case
      (let* ((r (asql.exec:execute-sql db sql))
             (cols (asql.exec::exec-result-columns r))
             (rows (asql.exec::exec-result-rows r)))
        (format nil "OK|~{~A~^,~}|~{~{~A~^,~}~^;~}"
                cols
                (mapcar (lambda (row)
                          (mapcar (lambda (v) (if (asql.exec::sql-null-p v) "<NULL>" (princ-to-string v)))
                                  row))
                        rows)))
    (asql.util:asql-error (e)
      (format nil "ERR|~A" (asql.util:asql-error-code e)))))

(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* :postgres))
  (asql.exec:execute-sql db "CREATE TABLE foo (f1 int, f2 text)")
  (asql.exec:execute-sql db "INSERT INTO foo VALUES (1, 'a'), (2, 'b')")
  (asql.exec:execute-sql db "CREATE TABLE bar (b1 int, b2 text)")
  (asql.exec:execute-sql db "INSERT INTO bar VALUES (1, 'x'), (2, 'y')")
  (format t "KV~Cupd_star~C~A~%" #\Tab #\Tab
          (fmt-res db "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING *"))
  (format t "KV~Cupd_qual~C~A~%" #\Tab #\Tab
          (fmt-res db "UPDATE foo SET f2 = bar.b2 || '2' FROM bar WHERE foo.f1 = bar.b1 RETURNING foo.*, bar.b2 AS bval"))
  (format t "KV~Cupd_bar~C~A~%" #\Tab #\Tab
          (fmt-res db "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING bar.*"))
  (format t "KV~Cupd_bad_tbl~C~A~%" #\Tab #\Tab
          (fmt-res db "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING nope.*"))
  (format t "KV~Cdel_star~C~A~%" #\Tab #\Tab
          (fmt-res db "DELETE FROM foo USING bar WHERE foo.f1 = bar.b1 AND foo.f1 = 1 RETURNING *"))
  (format t "KV~Cupd_hidden_set~C~A~%" #\Tab #\Tab
          (fmt-res db "UPDATE foo AS t SET f2 = foo.f2 WHERE t.f1 = 2"))
  (format t "KV~Cupd_hidden_ret~C~A~%" #\Tab #\Tab
          (fmt-res db "UPDATE foo AS t SET f2 = 'z' WHERE t.f1 = 2 RETURNING foo.*"))
  (format t "KV~Cupd_hidden_reexposed~C~A~%" #\Tab #\Tab
          (fmt-res db "UPDATE foo AS t SET f2 = foo.f2 FROM foo WHERE t.f1 = foo.f1 AND t.f1 = 2 RETURNING t.f1, foo.f2")))
'''
        kv = _parse_kv_lines(_run_lisp(lisp, dialect="pg"))
        self.assertEqual(kv["upd_star"], "OK|f1,f2,b1,b2|1,x,1,x;2,y,2,y")
        self.assertEqual(kv["upd_qual"], "OK|f1,f2,bval|1,x2,x;2,y2,y")
        self.assertEqual(kv["upd_bar"], "OK|b1,b2|1,x;2,y")
        self.assertEqual(kv["upd_bad_tbl"], "ERR|42P01")
        self.assertEqual(kv["del_star"], "OK|f1,f2,b1,b2|1,x,1,x")
        self.assertEqual(kv["upd_hidden_set"], "ERR|42P01")
        self.assertEqual(kv["upd_hidden_ret"], "ERR|42P01")
        self.assertEqual(kv["upd_hidden_reexposed"], "OK|f1,f2|2,y")

    def test_update_from_returning_sqlite_parity(self) -> None:
        lisp = r'''
(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* :sqlite))
  (asql.exec:execute-sql db "CREATE TABLE foo (f1 int, f2 text)")
  (asql.exec:execute-sql db "INSERT INTO foo VALUES (1, 'a'), (2, 'b')")
  (asql.exec:execute-sql db "CREATE TABLE bar (b1 int, b2 text)")
  (asql.exec:execute-sql db "INSERT INTO bar VALUES (1, 'x'), (2, 'y')")
  (let* ((r (asql.exec:execute-sql db "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING *"))
         (cols (asql.exec::exec-result-columns r)))
    (format t "KV~Ccols~C~{~A~^,~}~%" #\Tab #\Tab cols)))
'''
        kv = _parse_kv_lines(_run_lisp(lisp, dialect="sqlite"))
        self.assertEqual(kv["cols"], "f1,f2")


if __name__ == "__main__":
    unittest.main()
