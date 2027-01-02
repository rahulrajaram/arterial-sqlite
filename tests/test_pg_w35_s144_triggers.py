"""Wave 35 Slice S144: PG exec-update-triggered UPDATE ... FROM ... RETURNING.

Covers PR #37 Heretic Medium finding at src/exec/triggers.lisp:959,1019:
- BEFORE UPDATE trigger enabled with UPDATE ... FROM ... RETURNING * / qualified
  FROM column refs / nonexistent table alias (42P01) / target alias.
- BEFORE UPDATE trigger with RAISE(IGNORE) omits skipped rows from RETURNING *.
- AFTER UPDATE trigger enabled with UPDATE ... FROM ... RETURNING * / qualified
  FROM column refs, plus verifying the trigger audit log side effect.
- Live PostgreSQL 17.12 differential checks for columns and rows.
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

import pg_oracle  # noqa: E402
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


def _eval_arterial(
    setup: list[str], queries: list[str], dialect: str = "pg"
) -> dict[str, str]:
    def q(s: str) -> str:
        return '"' + s.replace("\\", "\\\\").replace('"', '\\"') + '"'

    setup_forms = "\n  ".join(f"(asql.exec:execute-sql db {q(s)})" for s in setup)
    query_forms = "\n  ".join(
        f'(format t "KV~Cq{i}~C~A~%" #\\Tab #\\Tab (fmt-res db {q(sql)}))'
        for i, sql in enumerate(queries)
    )
    dialect_sym = ":postgres" if dialect == "pg" else ":sqlite"
    lisp = """
(defun fmt-res (db sql)
  (handler-case
      (let* ((r (asql.exec:execute-sql db sql))
             (cols (asql.exec::exec-result-columns r))
             (rows (asql.exec::exec-result-rows r)))
        (format nil "OK|~{~A~^,~}|~{~{~A~^,~}~^;~}"
                cols
                (mapcar (lambda (row)
                          (mapcar (lambda (v)
                                    (if (asql.exec::sql-null-p v)
                                        "<NULL>"
                                        (princ-to-string v)))
                                  row))
                        rows)))
    (asql.util:asql-error (e)
      (format nil "ERR|~A" (asql.util:asql-error-code e)))))

(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* __DIALECT__))
  __SETUP__
  __QUERIES__)
""".replace("__DIALECT__", dialect_sym).replace("__SETUP__", setup_forms).replace(
        "__QUERIES__", query_forms
    )
    return _parse_kv_lines(_run_lisp(lisp, dialect=dialect))


def _fmt_pg_result(res: dict) -> str:
    if res.get("sqlstate"):
        return f"ERR|{res['sqlstate']}"
    cols = res.get("columns") or []
    rows = res.get("rows") or []
    col_str = ",".join(cols)
    row_str = ";".join(
        ",".join("<NULL>" if v is None else str(v) for v in r) for r in rows
    )
    return f"OK|{col_str}|{row_str}"


class TestPgW35S144Triggers(unittest.TestCase):
    def _run_pg_diff(
        self,
        art_setup: list[str],
        pg_setup: list[str],
        queries: list[str],
    ) -> dict[str, str]:
        art_kv = _eval_arterial(art_setup, queries, dialect="pg")
        pg_bin = _find_pg_bin()
        if not pg_bin:
            raise unittest.SkipTest("PostgreSQL binaries not available")
        with EphemeralPostgres(
            pg_bin, pg_lib=os.environ.get("PG_LIB"), base_tmp="/fast/tmp"
        ) as pg:
            cli = pg_oracle.PgWireClient(
                pg_oracle.PG_DEFAULT_HOST,
                pg.port,
                user=pg_oracle.PG_DEFAULT_USER,
                database=pg_oracle.PG_DEFAULT_DB,
            )
            try:
                for s in pg_setup:
                    res = cli.simple_query(s)
                    self.assertIsNone(
                        res.get("sqlstate"),
                        f"PG setup failed on {s}: {res.get('error_message')}",
                    )
                for i, q in enumerate(queries):
                    res = cli.simple_query(q)
                    expected = _fmt_pg_result(res)
                    self.assertEqual(
                        art_kv.get(f"q{i}"),
                        expected,
                        f"Mismatch on query {i}: {q}\n  arterial: {art_kv.get(f'q{i}')}\n  pg:       {expected}",
                    )
            finally:
                cli.close()
        return art_kv

    def test_before_update_trigger_returning_from_pg_diff(self) -> None:
        base_setup = [
            "CREATE TABLE foo (f1 int, f2 text)",
            "INSERT INTO foo VALUES (1, 'a'), (2, 'b')",
            "CREATE TABLE bar (b1 int, b2 text)",
            "INSERT INTO bar VALUES (1, 'x'), (2, 'y')",
            "CREATE TABLE audit_b (id int, val text)",
        ]
        art_setup = base_setup + [
            "CREATE TRIGGER tr_before_foo BEFORE UPDATE ON foo "
            "BEGIN INSERT INTO audit_b VALUES (NEW.f1, NEW.f2); END",
        ]
        pg_setup = base_setup + [
            "CREATE FUNCTION fn_before_foo() RETURNS trigger AS $$ "
            "BEGIN INSERT INTO audit_b VALUES (NEW.f1, NEW.f2); RETURN NEW; END; "
            "$$ LANGUAGE plpgsql",
            "CREATE TRIGGER tr_before_foo BEFORE UPDATE ON foo "
            "FOR EACH ROW EXECUTE FUNCTION fn_before_foo()",
        ]
        queries = [
            "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING *",
            "UPDATE foo SET f2 = bar.b2 || '2' FROM bar WHERE foo.f1 = bar.b1 RETURNING foo.*, bar.b2 AS bval",
            "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING bar.*",
            "UPDATE foo AS t SET f2 = bar.b2 || 't' FROM bar WHERE t.f1 = bar.b1 RETURNING t.f1, t.f2, bar.b2 AS bval",
            "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING nope.*",
            "SELECT id, val FROM audit_b ORDER BY id, val",
        ]
        self._run_pg_diff(art_setup, pg_setup, queries)

    def test_after_update_trigger_returning_from_pg_diff(self) -> None:
        base_setup = [
            "CREATE TABLE foo (f1 int, f2 text)",
            "INSERT INTO foo VALUES (1, 'a'), (2, 'b')",
            "CREATE TABLE bar (b1 int, b2 text)",
            "INSERT INTO bar VALUES (1, 'x'), (2, 'y')",
            "CREATE TABLE audit_a (id int, old_v text, new_v text)",
        ]
        art_setup = base_setup + [
            "CREATE TRIGGER tr_after_foo AFTER UPDATE ON foo "
            "BEGIN INSERT INTO audit_a VALUES (NEW.f1, OLD.f2, NEW.f2); END",
        ]
        pg_setup = base_setup + [
            "CREATE FUNCTION fn_after_foo() RETURNS trigger AS $$ "
            "BEGIN INSERT INTO audit_a VALUES (NEW.f1, OLD.f2, NEW.f2); RETURN NEW; END; "
            "$$ LANGUAGE plpgsql",
            "CREATE TRIGGER tr_after_foo AFTER UPDATE ON foo "
            "FOR EACH ROW EXECUTE FUNCTION fn_after_foo()",
        ]
        queries = [
            "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING *",
            "UPDATE foo SET f2 = bar.b2 || '!' FROM bar WHERE foo.f1 = bar.b1 RETURNING foo.f1, foo.f2, bar.b2 AS bval",
            "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING bar.b1, bar.b2 AS src_val",
            "SELECT id, old_v, new_v FROM audit_a ORDER BY id, old_v, new_v",
        ]
        self._run_pg_diff(art_setup, pg_setup, queries)

    def test_before_update_ignore_omits_returning_row(self) -> None:
        setup = [
            "CREATE TABLE foo (f1 int, f2 text)",
            "INSERT INTO foo VALUES (1, 'a'), (2, 'b')",
            "CREATE TABLE bar (b1 int, b2 text)",
            "INSERT INTO bar VALUES (1, 'x'), (2, 'y')",
            "CREATE TRIGGER tr_skip_one BEFORE UPDATE ON foo WHEN NEW.f1 = 1 "
            "BEGIN SELECT RAISE(IGNORE); END",
        ]
        queries = [
            "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING *",
        ]
        kv = _eval_arterial(setup, queries, dialect="pg")
        self.assertEqual(kv["q0"], "OK|f1,f2,b1,b2|2,y,2,y")

    def test_update_from_returning_triggered_sqlite_parity(self) -> None:
        setup = [
            "CREATE TABLE foo (f1 int, f2 text)",
            "INSERT INTO foo VALUES (1, 'a'), (2, 'b')",
            "CREATE TABLE bar (b1 int, b2 text)",
            "INSERT INTO bar VALUES (1, 'x'), (2, 'y')",
            "CREATE TABLE audit_s (id int, val text)",
            "CREATE TRIGGER tr_after_foo AFTER UPDATE ON foo "
            "BEGIN INSERT INTO audit_s VALUES (NEW.f1, NEW.f2); END",
        ]
        queries = [
            "UPDATE foo SET f2 = bar.b2 FROM bar WHERE foo.f1 = bar.b1 RETURNING *",
        ]
        kv = _eval_arterial(setup, queries, dialect="sqlite")
        self.assertEqual(kv["q0"], "OK|f1,f2|1,x;2,y")


if __name__ == "__main__":
    unittest.main()
