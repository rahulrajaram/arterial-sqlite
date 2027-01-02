#!/usr/bin/env python3
"""Wave 49 S241 tests for src/exec/select.lisp:

1. JOIN ... USING (...) AS alias (PostgreSQL 17.12 join.sql:131,133,134,136-139,656)
   constructed via S234's `join-ref-using-alias` slot.
2. Propagating `ectx-excluded` into correlated subqueries inside
   `INSERT ... ON CONFLICT DO UPDATE SET` (update.sql:117).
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
        f'(let ((asql.util:*sql-dialect* {dialect_sym})\n'
        f'      (db (open-db ":memory:")))\n'
        f'(labels ((p1 (sql) (first (asql.sql:parse-sql-all sql)))\n'
        f'         (ex (sql) (exec-statement-1 db (p1 sql) nil))\n'
        f'         (q-res (sql)\n'
        f'           (let ((r (ex sql)))\n'
        f'             (list (exec-result-columns r) (exec-result-rows r))))\n'
        f'         (val-str (v)\n'
        f'           (cond ((sql-null-p v) "NULL")\n'
        f'                 ((floatp v) (format nil "~,1F" v))\n'
        f'                 (t (format nil "~A" v))))\n'
        f'         (fmt-cols (cols)\n'
        f'           (format nil "~{{~A~^,~}}" (coerce cols \'list)))\n'
        f'         (fmt-rows (rows)\n'
        f'           (format nil "~{{~A~^;~}}"\n'
        f'                   (mapcar (lambda (r)\n'
        f'                             (format nil "~{{~A~^,~}}"\n'
        f'                                     (mapcar #\'val-str r)))\n'
        f'                           rows)))\n'
        f'         (fmt-res (res)\n'
        f'           (format nil "~A|~A" (fmt-cols (first res)) (fmt-rows (second res))))\n'
        f'         (mk-join (jtype left right using using-alias)\n'
        f'           (asql.sql:make-join-ref :type jtype :left left :right right\n'
        f'                                   :on nil :using using :natural nil\n'
        f'                                   :using-alias using-alias))\n'
        f'         (mk-sel (cols from &key where group-by having order-by)\n'
        f'           (let ((s (p1 (format nil "SELECT ~A FROM t_dummy~@[ WHERE ~A~]~@[ GROUP BY ~A~]~@[ HAVING ~A~]~@[ ORDER BY ~A~]"\n'
        f'                               cols where group-by having order-by))))\n'
        f'             (setf (asql.sql::stmt-select-from s) from)\n'
        f'             s))\n'
        f'         (capture (label fn)\n'
        f'           (handler-case\n'
        f'               (let ((res (funcall fn)))\n'
        f'                 (format t "KV:~A:OK:~A~%" label res))\n'
        f'             (sql-unsupported-error (e)\n'
        f'               (format t "KV:~A:UNSUP:~A~%" label (asql-error-message e)))\n'
        f'             (sql-runtime-error (e)\n'
        f'               (format t "KV:~A:ERR:~A:~A~%" label (asql-error-code e) (asql-error-message e))))))\n'
        f'{expr}\n'
        f'  ))\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        proc = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=85,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if proc.returncode != 0:
        raise AssertionError(
            f"Arterial failed (rc={proc.returncode}):\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
        )
    return proc.stdout


def _parse_kv(stdout: str) -> dict[str, str]:
    out: dict[str, str] = {}
    for line in stdout.splitlines():
        if line.startswith("KV:"):
            _, k, v = line.split(":", 2)
            out[k] = v
    return out


class TestPgW49S241Select(unittest.TestCase):
    def test_join_using_alias_pg_join_sql_131_to_139_and_656(self) -> None:
        expr = r'''
    (ex "CREATE TABLE j1_tbl (i int, j int, t text)")
    (ex "CREATE TABLE j2_tbl (i int, k int)")
    (ex "INSERT INTO j1_tbl VALUES (1, 4, 'one'), (2, 3, 'two'), (3, 2, 'three'), (0, NULL, 'zero')")
    (ex "INSERT INTO j2_tbl VALUES (1, -1), (2, 2), (3, -3), (NULL, 0)")
    (let* ((j1 (asql.sql:make-table-ref :name "j1_tbl"))
           (j2 (asql.sql:make-table-ref :name "j2_tbl"))
           (j-x (mk-join :inner j1 j2 '("i") "x"))
           (j1-a1 (asql.sql:make-table-ref :name "j1_tbl" :alias "a1"))
           (j2-a2 (asql.sql:make-table-ref :name "j2_tbl" :alias "a2"))
           (j-dup (mk-join :inner j1-a1 j2-a2 '("i") "a1")))
      (flet ((run-s (s)
               (let ((r (exec-statement-1 db s nil)))
                 (fmt-res (list (exec-result-columns r) (exec-result-rows r))))))
        ;; join.sql:131: SELECT * FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE J1_TBL.t = 'one'
        (capture "l131" (lambda () (run-s (mk-sel "*" j-x :where "j1_tbl.t = 'one'"))))
        ;; join.sql:133: SELECT * FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE x.i = 1
        (capture "l133" (lambda () (run-s (mk-sel "*" j-x :where "x.i = 1"))))
        ;; unqualified i remains unambiguous and coalesced alongside x.i and j2_tbl.k
        (capture "unqual" (lambda () (run-s (mk-sel "i, x.i AS xi, j1_tbl.t, j2_tbl.k" j-x :where "i = 2"))))
        ;; join.sql:134: SELECT * FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE x.t = 'one' -> 42703
        (capture "l134" (lambda () (run-s (mk-sel "*" j-x :where "x.t = 'one'"))))
        ;; join.sql:136: SELECT * FROM J1_TBL a1 JOIN J2_TBL a2 USING (i) AS a1 -> 42712
        (capture "l136" (lambda () (run-s (mk-sel "*" j-dup))))
        ;; join.sql:137: SELECT x.* FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE J1_TBL.t = 'one'
        (capture "l137" (lambda () (run-s (mk-sel "x.*" j-x :where "j1_tbl.t = 'one'"))))
        ;; join.sql:138: SELECT ROW(x.*) FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE J1_TBL.t = 'one'
        (capture "l138" (lambda () (run-s (mk-sel "ROW(x.*)" j-x :where "j1_tbl.t = 'one'"))))
        ;; join.sql:139: SELECT row_to_json(x.*) FROM J1_TBL JOIN J2_TBL USING (i) AS x WHERE J1_TBL.t = 'one'
        (capture "l139" (lambda () (run-s (mk-sel "row_to_json(x.*)" j-x :where "j1_tbl.t = 'one'"))))
        ;; SELECT *, x.* keeps * free of x while still expanding x.*
        (capture "star_and_x" (lambda () (run-s (mk-sel "*, x.*" j-x :where "x.i = 1"))))
        ;; join.sql:656 shape: cross/comma join with USING alias leaf
        (ex "CREATE TABLE t1 (a int, x int)")
        (ex "CREATE TABLE t2 (a int)")
        (ex "CREATE TABLE t3 (y int)")
        (ex "INSERT INTO t1 VALUES (1, 10)")
        (ex "INSERT INTO t2 VALUES (1)")
        (ex "INSERT INTO t3 VALUES (99)")
        (let ((j656 (asql.sql:make-join-ref
                     :type :cross
                     :left (mk-join :inner
                                    (asql.sql:make-table-ref :name "t1")
                                    (asql.sql:make-table-ref :name "t2")
                                    '("a") "foo")
                     :right (asql.sql:make-table-ref :name "t3" :alias "unnamed_join")
                     :on nil :using nil :natural nil)))
          (capture "l656" (lambda () (run-s (mk-sel "foo.*, unnamed_join.*" j656))))
          (capture "l656_where" (lambda () (run-s (mk-sel "foo.*, unnamed_join.*" j656 :where "foo.a = 1")))))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["l131"], "OK:i,j,t,k|1,4,one,-1")
        self.assertEqual(kv["l133"], "OK:i,j,t,k|1,4,one,-1")
        self.assertEqual(kv["unqual"], "OK:i,xi,t,k|2,2,two,2")
        self.assertTrue(kv["l134"].startswith("ERR:42703:"), kv["l134"])
        self.assertTrue(kv["l136"].startswith("ERR:42712:"), kv["l136"])
        self.assertEqual(kv["l137"], "OK:i|1")
        self.assertEqual(kv["l138"], "OK:row|(1)")
        self.assertEqual(kv["l139"], 'OK:row_to_json|{"i":1}')
        self.assertEqual(kv["star_and_x"], "OK:i,j,t,k,i|1,4,one,-1,1")
        self.assertEqual(kv["l656"], "OK:a,y|1,99")
        self.assertEqual(kv["l656_where"], "OK:a,y|1,99")

    def test_join_using_alias_outer_multicol_chained_empty_and_group_by(self) -> None:
        expr = r'''
    (ex "CREATE TABLE l (b int, a int, lv text)")
    (ex "CREATE TABLE r (a int, b int, rv text)")
    (ex "CREATE TABLE z (a int, zv text)")
    (ex "CREATE TABLE e1 (i int, t text)")
    (ex "CREATE TABLE e2 (i int, k int)")
    (ex "INSERT INTO l VALUES (10, 1, 'L1'), (20, 2, 'L2')")
    (ex "INSERT INTO r VALUES (1, 10, 'R1'), (3, 30, 'R3')")
    (ex "INSERT INTO z VALUES (1, 'Z1'), (3, 'Z3')")
    (let* ((lt (asql.sql:make-table-ref :name "l"))
           (rt (asql.sql:make-table-ref :name "r"))
           (zt (asql.sql:make-table-ref :name "z"))
           (full-x (mk-join :full lt rt '("b" "a") "x"))
           (chained (mk-join :inner full-x zt '("a") "y"))
           (chained-dup (mk-join :inner full-x zt '("a") "x"))
           (empty-x (mk-join :inner
                             (asql.sql:make-table-ref :name "e1")
                             (asql.sql:make-table-ref :name "e2")
                             '("i") "x")))
      (flet ((run-s (s)
               (let ((r (exec-statement-1 db s nil)))
                 (fmt-res (list (exec-result-columns r) (exec-result-rows r))))))
        ;; FULL JOIN coalesces x.b / x.a even when l side is NULL-padded
        (capture "full_x" (lambda () (run-s (mk-sel "x.*, l.a AS la, r.a AS ra" full-x :order-by "x.a"))))
        ;; Chained join uses coalesced x.a for FULL JOIN match on row a=3
        (capture "chained" (lambda () (run-s (mk-sel "x.a AS xa, y.a AS ya, z.zv" chained :order-by "y.a"))))
        ;; Duplicate USING alias across chained joins -> 42712
        (capture "chained_dup" (lambda () (run-s (mk-sel "*" chained-dup))))
        ;; GROUP BY / HAVING with USING alias
        (capture "gby" (lambda () (run-s (mk-sel "x.a, count(*) AS c" full-x :group-by "x.a" :having "x.a >= 2" :order-by "x.a"))))
        ;; Empty tables: * hides x, x.* emits i, x.t fails with 42703
        (capture "empty_star" (lambda () (run-s (mk-sel "*" empty-x))))
        (capture "empty_xstar" (lambda () (run-s (mk-sel "x.*" empty-x))))
        (capture "empty_bad" (lambda () (run-s (mk-sel "x.t" empty-x))))
        (capture "empty_json" (lambda () (run-s (mk-sel "row_to_json(x.*)" empty-x))))))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["full_x"], "OK:b,a,la,ra|10,1,1,1;20,2,2,NULL;30,3,NULL,3")
        self.assertEqual(kv["chained"], "OK:xa,ya,zv|1,1,Z1;3,3,Z3")
        self.assertTrue(kv["chained_dup"].startswith("ERR:42712:"), kv["chained_dup"])
        self.assertEqual(kv["gby"], "OK:a,c|2,1;3,1")
        self.assertEqual(kv["empty_star"], "OK:i,t,k|")
        self.assertEqual(kv["empty_xstar"], "OK:i|")
        self.assertTrue(kv["empty_bad"].startswith("ERR:42703:"), kv["empty_bad"])
        self.assertEqual(kv["empty_json"], "OK:row_to_json|")

    def test_on_conflict_excluded_propagated_to_correlated_subqueries(self) -> None:
        expr = r'''
    (ex "CREATE TABLE upsert_test (a int PRIMARY KEY, b text)")
    (ex "INSERT INTO upsert_test VALUES (1, 'Foo'), (3, 'Zoo')")
    ;; update.sql:113 shape (outer table ref)
    (let ((r1 (ex "INSERT INTO upsert_test VALUES (1, 'Baz'), (3, 'Zaz') ON CONFLICT (a) DO UPDATE SET (b, a) = (SELECT b || ', Correlated', a FROM upsert_test i WHERE i.a = upsert_test.a) RETURNING *")))
      (format t "KV:u113:~A~%" (fmt-res (list (exec-result-columns r1) (exec-result-rows r1)))))
    ;; update.sql:117 exact query (excluded.a in correlated subquery WHERE)
    (let ((r2 (ex "INSERT INTO upsert_test VALUES (1, 'Bat'), (3, 'Zot') ON CONFLICT (a) DO UPDATE SET (b, a) = (SELECT b || ', Excluded', a FROM upsert_test i WHERE i.a = excluded.a) RETURNING *")))
      (format t "KV:u117:~A~%" (fmt-res (list (exec-result-columns r2) (exec-result-rows r2)))))
    ;; Deeply nested correlated subquery (subquery inside subquery) referencing excluded.a
    (let ((r3 (ex "INSERT INTO upsert_test VALUES (1, 'Nest') ON CONFLICT (a) DO UPDATE SET b = (SELECT b || ', N' FROM upsert_test i WHERE i.a = (SELECT j.a FROM upsert_test j WHERE j.a = excluded.a)) RETURNING a, b")))
      (format t "KV:nested:~A~%" (fmt-res (list (exec-result-columns r3) (exec-result-rows r3)))))
    ;; EXISTS inside ON CONFLICT DO UPDATE SET referencing excluded.a
    (let ((r4 (ex "INSERT INTO upsert_test VALUES (3, 'Ex') ON CONFLICT (a) DO UPDATE SET b = CASE WHEN EXISTS (SELECT 1 FROM upsert_test i WHERE i.a = excluded.a) THEN excluded.b ELSE 'no' END RETURNING a, b")))
      (format t "KV:exists:~A~%" (fmt-res (list (exec-result-columns r4) (exec-result-rows r4)))))
    ;; GROUP BY / HAVING inside correlated subquery referencing excluded.a
    (let ((r5 (ex "INSERT INTO upsert_test VALUES (3, 'Grp') ON CONFLICT (a) DO UPDATE SET b = (SELECT b || ', G' FROM upsert_test i WHERE i.a = excluded.a GROUP BY b HAVING count(*) = 1) RETURNING a, b")))
      (format t "KV:gby:~A~%" (fmt-res (list (exec-result-columns r5) (exec-result-rows r5)))))
    ;; SET (b, a) = (VALUES (...)) referencing excluded
    (let ((r6 (ex "INSERT INTO upsert_test VALUES (1, 'Val') ON CONFLICT (a) DO UPDATE SET (b, a) = (VALUES (excluded.b || '!', excluded.a)) RETURNING a, b")))
      (format t "KV:values:~A~%" (fmt-res (list (exec-result-columns r6) (exec-result-rows r6)))))
    ;; UNION inside correlated subquery referencing excluded.a
    (let ((r7 (ex "INSERT INTO upsert_test VALUES (1, 'U') ON CONFLICT (a) DO UPDATE SET b = (SELECT b || 'U' FROM upsert_test i WHERE i.a = excluded.a UNION SELECT b || 'U' FROM upsert_test i WHERE i.a = excluded.a) RETURNING a, b")))
      (format t "KV:union:~A~%" (fmt-res (list (exec-result-columns r7) (exec-result-rows r7)))))
    ;; Inner table aliased 'excluded' MUST shadow outer excluded
    (ex "CREATE TABLE shadow_src (a int, b text)")
    (ex "INSERT INTO shadow_src VALUES (99, 'INNER')")
    (let ((r8 (ex "INSERT INTO upsert_test VALUES (1, 'OUTER') ON CONFLICT (a) DO UPDATE SET b = (SELECT excluded.b FROM shadow_src AS excluded WHERE excluded.a = 99) RETURNING a, b")))
      (format t "KV:shadow:~A~%" (fmt-res (list (exec-result-columns r8) (exec-result-rows r8)))))
    ;; Missing column excluded.nope inside correlated subquery -> 42703
    (capture "badcol"
      (lambda ()
        (ex "INSERT INTO upsert_test VALUES (1, 'Bad') ON CONFLICT (a) DO UPDATE SET b = (SELECT b FROM upsert_test i WHERE i.a = excluded.nope)")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="pg"))
        self.assertEqual(kv["u113"], "a,b|1,Foo, Correlated;3,Zoo, Correlated")
        self.assertEqual(kv["u117"], "a,b|1,Foo, Correlated, Excluded;3,Zoo, Correlated, Excluded")
        self.assertEqual(kv["nested"], "a,b|1,Foo, Correlated, Excluded, N")
        self.assertEqual(kv["exists"], "a,b|3,Ex")
        self.assertEqual(kv["gby"], "a,b|3,Ex, G")
        self.assertEqual(kv["values"], "a,b|1,Val!")
        self.assertEqual(kv["union"], "a,b|1,Val!U")
        self.assertEqual(kv["shadow"], "a,b|1,INNER")
        self.assertTrue(kv["badcol"].startswith("ERR:42703:"), kv["badcol"])

    def test_sqlite_dialect_join_using_and_upsert_preserved(self) -> None:
        expr = r'''
    (ex "CREATE TABLE t1 (i integer, t text)")
    (ex "CREATE TABLE t2 (i integer, k integer)")
    (ex "INSERT INTO t1 VALUES (1, 'one'), (2, 'two')")
    (ex "INSERT INTO t2 VALUES (1, -1)")
    (format t "KV:join:~A~%" (fmt-res (q-res "SELECT * FROM t1 JOIN t2 USING (i) ORDER BY i")))
    (ex "CREATE TABLE u (a integer PRIMARY KEY, b text)")
    (ex "INSERT INTO u VALUES (1, 'old')")
    (ex "INSERT INTO u VALUES (1, 'new') ON CONFLICT(a) DO UPDATE SET b = (SELECT b || ':' || excluded.b FROM u i WHERE i.a = excluded.a)")
    (format t "KV:upsert:~A~%" (fmt-res (q-res "SELECT a, b FROM u")))
'''
        kv = _parse_kv(_run_lisp(expr, dialect="sqlite"))
        self.assertEqual(kv["join"], "i,t,k|1,one,-1")
        self.assertEqual(kv["upsert"], "a,b|1,old:new")


if __name__ == "__main__":
    unittest.main()
