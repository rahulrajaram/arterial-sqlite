"""Wave 29 Slice S106: INTERSECT ALL / EXCEPT ALL bag semantics,
row_to_json(subquery_alias) timestamp ISO formatting, and exec-dml-with-ctes.

Compares arterial-sql directly against live PostgreSQL 17.12 via pg_oracle.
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


def _run_lisp(body: str) -> str:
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
        env["ASQL_DIALECT"] = "pg"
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


def _pg_rows(sql_setup: list[str], query: str) -> list[tuple[str | None, ...]]:
    pg_bin = _find_pg_bin()
    if not pg_bin:
        raise unittest.SkipTest("PostgreSQL binaries not available")
    with EphemeralPostgres(pg_bin, pg_lib=os.environ.get("PG_LIB"), base_tmp="/fast/tmp") as pg:
        cli = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            pg.port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
        )
        try:
            for s in sql_setup:
                cli.simple_query(s)
            res = cli.simple_query(query)
            if res.get("error_message"):
                raise AssertionError(f"PG error: {res.get('sqlstate')} {res.get('error_message')}")
            return [tuple(r) for r in res["rows"]]
        finally:
            cli.close()


class TestW29S106Select(unittest.TestCase):
    def test_setop_bag_intersect_all_and_except_all(self) -> None:
        """Verify exact bag/multiset semantics with NULLs-equal against PG 17.12."""
        body = """
(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* :postgres)
      (asql.sql:*pg-enable-next-ast* t))
  (asql.exec:execute-sql db "CREATE TABLE s9_a (id INT, grp SMALLINT)")
  (asql.exec:execute-sql db "CREATE TABLE s9_b (id INT, grp BIGINT)")
  (asql.exec:execute-sql db "CREATE TABLE s9_c (id INT, flag BOOLEAN)")
  (asql.exec:execute-sql db "INSERT INTO s9_a VALUES (1, 10), (2, 20), (3, NULL), (5, 10)")
  (asql.exec:execute-sql db "INSERT INTO s9_b VALUES (1, 10), (2, 30), (4, 20), (6, NULL)")
  (asql.exec:execute-sql db "INSERT INTO s9_c VALUES (1, true), (4, false), (7, NULL)")
  (labels ((fmt-rows (rows)
             (with-output-to-string (out)
               (let ((first t))
                 (dolist (r rows)
                   (unless first (write-char #\\, out))
                   (setq first nil)
                   (let ((v (aref r 0)))
                     (write-string (if (eq v :sql-null) "NULL" (princ-to-string v)) out))))))
           (run-setop (op lsql rsql &optional ob)
             (let ((s (asql.sql:make-stmt-setop
                       :op op
                       :left (asql.sql:parse-sql lsql)
                       :right (asql.sql:parse-sql rsql)
                       :order-by ob)))
               (multiple-value-bind (cols rows)
                   (asql.exec::exec-select s db nil nil)
                 (declare (ignore cols))
                 (fmt-rows rows)))))
    (let* ((l10 "(SELECT id FROM s9_a WHERE id IS NOT NULL UNION ALL SELECT id FROM s9_b WHERE id <= 4)")
           (r10 "(SELECT id FROM s9_b UNION SELECT 1)")
           (ia (asql.sql:make-stmt-setop
                :op :intersect-all
                :left (asql.sql:parse-sql l10)
                :right (asql.sql:parse-sql r10)))
           (s9-10 (asql.sql:make-stmt-setop
                   :op :except
                   :left ia
                   :right (asql.sql:parse-sql "SELECT id FROM s9_c WHERE flag IS FALSE")
                   :order-by (list (asql.sql:make-order-item :expr (asql.sql:make-col-expr :name "id")))))
           (s9-11-ob (list (asql.sql:make-order-item
                            :expr (asql.sql:make-col-expr :name "g")
                            :nulls :last))))
      (multiple-value-bind (c10 r10-rows) (asql.exec::exec-select s9-10 db nil nil)
        (declare (ignore c10))
        (format t "KV~Cs9_10~C~A~%" #\\Tab #\\Tab (fmt-rows r10-rows)))
      (format t "KV~Cs9_11~C~A~%" #\\Tab #\\Tab
              (run-setop :except-all
                         "SELECT grp::int AS g FROM s9_a UNION ALL SELECT grp::int FROM s9_b"
                         "SELECT 10 UNION ALL SELECT 20"
                         s9-11-ob))
      (format t "KV~Cia_nulls~C~A~%" #\\Tab #\\Tab
              (run-setop :intersect-all
                         "SELECT 1 AS v UNION ALL SELECT 1 UNION ALL SELECT 1 UNION ALL SELECT NULL UNION ALL SELECT NULL UNION ALL SELECT 2"
                         "SELECT 1 AS v UNION ALL SELECT 1 UNION ALL SELECT NULL UNION ALL SELECT 3"
                         (list (asql.sql:make-order-item :expr (asql.sql:make-col-expr :name "v") :nulls :last))))
      (format t "KV~Cea_nulls~C~A~%" #\\Tab #\\Tab
              (run-setop :except-all
                         "SELECT 1 AS v UNION ALL SELECT 1 UNION ALL SELECT 1 UNION ALL SELECT NULL UNION ALL SELECT NULL UNION ALL SELECT 2"
                         "SELECT 1 AS v UNION ALL SELECT 1 UNION ALL SELECT NULL UNION ALL SELECT 3"
                         (list (asql.sql:make-order-item :expr (asql.sql:make-col-expr :name "v") :nulls :last))))
      (handler-case
          (progn
            (run-setop :intersect-all "SELECT 1, 2" "SELECT 1")
            (format t "KV~Ccol_mismatch~CNO_ERROR~%" #\\Tab #\\Tab))
        (asql.util:sql-runtime-error (e)
          (format t "KV~Ccol_mismatch~C~A~%" #\\Tab #\\Tab (asql.util:asql-error-code e)))))))
"""
        kv = _parse_kv_lines(_run_lisp(body))
        setup = [
            "CREATE TABLE s9_a (id INT, grp SMALLINT)",
            "CREATE TABLE s9_b (id INT, grp BIGINT)",
            "CREATE TABLE s9_c (id INT, flag BOOLEAN)",
            "INSERT INTO s9_a VALUES (1, 10), (2, 20), (3, NULL), (5, 10)",
            "INSERT INTO s9_b VALUES (1, 10), (2, 30), (4, 20), (6, NULL)",
            "INSERT INTO s9_c VALUES (1, true), (4, false), (7, NULL)",
        ]
        pg10 = _pg_rows(
            setup,
            "((SELECT id FROM s9_a WHERE id IS NOT NULL UNION ALL SELECT id FROM s9_b WHERE id <= 4) "
            "INTERSECT ALL (SELECT id FROM s9_b UNION SELECT 1)) "
            "EXCEPT (SELECT id FROM s9_c WHERE flag IS FALSE) ORDER BY id",
        )
        pg11 = _pg_rows(
            setup,
            "(SELECT grp::int AS g FROM s9_a UNION ALL SELECT grp::int FROM s9_b) "
            "EXCEPT ALL (SELECT 10 UNION ALL SELECT 20) ORDER BY g NULLS LAST",
        )
        self.assertEqual(kv["s9_10"], ",".join("NULL" if r[0] is None else r[0] for r in pg10))
        self.assertEqual(kv["s9_11"], ",".join("NULL" if r[0] is None else r[0] for r in pg11))
        self.assertEqual(kv["ia_nulls"], "1,1,NULL")
        self.assertEqual(kv["ea_nulls"], "1,2,NULL")
        self.assertEqual(kv["col_mismatch"], "42601")

    def test_row_to_json_subquery_alias_timestamptz(self) -> None:
        """s10_08: row_to_json(subquery_alias) formats TIMESTAMPTZ as ISO-8601 without mangling plain TEXT."""
        body = """
(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* :postgres)
      (asql.sql:*pg-enable-next-ast* t))
  (asql.exec:execute-sql db "CREATE TABLE tz_events (id INT PRIMARY KEY, label TEXT, ts TIMESTAMPTZ, raw_txt TEXT)")
  (asql.exec:execute-sql db "INSERT INTO tz_events VALUES (1, 'boot', '2026-06-15 12:30:00+00', '2026-06-15 12:30:00+00'), (2, 'sync', '2026-12-20 23:45:00+00', 'plain')")
  (let* ((res1 (asql.exec:execute-sql db "SELECT t.id, row_to_json(t) AS rj FROM (SELECT id, label, ts FROM tz_events ORDER BY id) t"))
         (res2 (asql.exec:execute-sql db "SELECT t.id, row_to_json(t) AS rj FROM (SELECT id, raw_txt FROM tz_events WHERE id = 1) t"))
         (res3 (asql.exec:execute-sql db "SELECT o.id, row_to_json(o) AS rj FROM (SELECT * FROM (SELECT id, ts FROM tz_events WHERE id = 1) inner_t) o")))
    (format t "KV~Cr1~C~A~%" #\\Tab #\\Tab (second (first (asql.exec::exec-result-rows res1))))
    (format t "KV~Cr2~C~A~%" #\\Tab #\\Tab (second (second (asql.exec::exec-result-rows res1))))
    (format t "KV~Cplain_txt~C~A~%" #\\Tab #\\Tab (second (first (asql.exec::exec-result-rows res2))))
    (format t "KV~Cnested~C~A~%" #\\Tab #\\Tab (second (first (asql.exec::exec-result-rows res3))))))
"""
        kv = _parse_kv_lines(_run_lisp(body))
        setup = [
            "CREATE TABLE tz_events (id INT PRIMARY KEY, label TEXT, ts TIMESTAMPTZ, raw_txt TEXT)",
            "INSERT INTO tz_events VALUES (1, 'boot', '2026-06-15 12:30:00+00', '2026-06-15 12:30:00+00'), (2, 'sync', '2026-12-20 23:45:00+00', 'plain')",
        ]
        pg_rows = _pg_rows(
            setup,
            "SELECT t.id, row_to_json(t) AS rj FROM (SELECT id, label, ts FROM tz_events ORDER BY id) t",
        )
        pg_txt = _pg_rows(
            setup,
            "SELECT t.id, row_to_json(t) AS rj FROM (SELECT id, raw_txt FROM tz_events WHERE id = 1) t",
        )
        self.assertEqual(kv["r1"], pg_rows[0][1])
        self.assertEqual(kv["r2"], pg_rows[1][1])
        self.assertEqual(kv["plain_txt"], pg_txt[0][1])
        self.assertEqual(kv["nested"], '{"id":1,"ts":"2026-06-15T12:30:00+00:00"}')

    def test_exec_dml_with_ctes_helper(self) -> None:
        """exec-dml-with-ctes executes UPDATE/DELETE/INSERT CTE bodies and binds RETURNING into *cte-env*."""
        body = """
(let ((db (asql.exec:open-db))
      (asql.util:*sql-dialect* :postgres)
      (asql.sql:*pg-enable-next-ast* t))
  (asql.exec:execute-sql db "CREATE TABLE w_inv (id INT PRIMARY KEY, sku TEXT, qty INT)")
  (asql.exec:execute-sql db "INSERT INTO w_inv VALUES (1, 'A', 10), (2, 'B', 5)")
  (let* ((cte-upd (asql.sql:make-cte-def
                   :name "moved"
                   :query (asql.sql:parse-sql "UPDATE w_inv SET qty = qty - 3 WHERE qty >= 8 RETURNING id, sku, qty")))
         (wstmt (asql.sql:make-stmt-with
                 :ctes (list cte-upd)
                 :query (asql.sql:parse-sql "SELECT id, sku, qty FROM moved ORDER BY id"))))
    (multiple-value-bind (cols rows) (asql.exec::exec-with wstmt db nil nil)
      (format t "KV~Ccols~C~{~A~^,~}~%" #\\Tab #\\Tab (coerce cols 'list))
      (format t "KV~Crows~C~A~%" #\\Tab #\\Tab
              (format nil "~{~A~^,~}" (coerce (first rows) 'list)))))
  (let* ((cte-del (asql.sql:make-cte-def
                   :name "gone"
                   :query (asql.sql:parse-sql "DELETE FROM w_inv WHERE id = 2 RETURNING id, sku")))
         (wstmt (asql.sql:make-stmt-with
                 :ctes (list cte-del)
                 :query (asql.sql:parse-sql "SELECT id, sku FROM gone"))))
    (multiple-value-bind (cols rows) (asql.exec::exec-with wstmt db nil nil)
      (declare (ignore cols))
      (format t "KV~Cdel~C~A~%" #\\Tab #\\Tab
              (format nil "~{~A~^,~}" (coerce (first rows) 'list)))))
  (let ((upd-no-ret (asql.sql:parse-sql "UPDATE w_inv SET qty = qty + 1 WHERE id = 1")))
    (multiple-value-bind (cols rows) (asql.exec::exec-dml-with-ctes upd-no-ret db nil)
      (format t "KV~Cnoret~C~D:~D~%" #\\Tab #\\Tab (length cols) (length rows))))
  (let ((check (asql.exec:execute-sql db "SELECT id, qty FROM w_inv ORDER BY id")))
    (format t "KV~Cafter~C~S~%" #\\Tab #\\Tab (asql.exec::exec-result-rows check))))
"""
        kv = _parse_kv_lines(_run_lisp(body))
        self.assertEqual(kv["cols"], "id,sku,qty")
        self.assertEqual(kv["rows"], "1,A,7")
        self.assertEqual(kv["del"], "2,B")
        self.assertEqual(kv["noret"], "0:0")
        self.assertEqual(kv["after"], "((1 8))")


if __name__ == "__main__":
    unittest.main()
