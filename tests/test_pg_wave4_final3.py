#!/usr/bin/env python3
"""Tests for Wave 4 final 3 PostgreSQL 17.12 parity items (S42).

Covers:
  - Step 42: CAST(TRUE/FALSE AS TEXT) and TRUE/FALSE::TEXT -> 'true'/'false'
    (end-to-end over pgwire in PG mode, plus SQLite mode preservation)
  - Step 29: lhs <op> ALL|ANY|SOME (subquery) parsing (quantified-expr) and
    faithful 3-valued NULL/empty-set evaluation via asql.exec:eval-quantified
  - Step 33: STRING_AGG(x, sep ORDER BY ...) parsing (func-expr-order-by) and
    in-aggregate row ordering via asql.exec:agg-order-rows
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
from test_pgwire_wave2 import OID_BOOL, OID_TEXT, _PgConn, _parse_messages  # noqa: E402


def _run_lisp(expr: str, dialect: str = "pg") -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    script = f'(load "{REPO_ROOT / "load.lisp"}")\n{expr}\n'
    return subprocess.run(
        [DEFAULT_ARTERIAL, "run", "--stdin"],
        input=script,
        env=env,
        text=True,
        capture_output=True,
        timeout=60,
    )


def _run_lisp_file(body: str, dialect: str = "pg") -> subprocess.CompletedProcess[str]:
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as fh:
        fh.write(body)
        path = fh.name
    try:
        env = os.environ.copy()
        env["ASQL_ROOT"] = str(REPO_ROOT)
        env["ASQL_DIALECT"] = dialect
        env.pop("ASQL_MODE", None)
        return subprocess.run(
            [DEFAULT_ARTERIAL, "run", path],
            env=env,
            text=True,
            capture_output=True,
            timeout=60,
        )
    finally:
        os.unlink(path)


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable (set ARTERIAL_BIN or add arterial to PATH)",
)
class TestPgWave4Final3(unittest.TestCase):
    _srv: subprocess.Popen[bytes] | None = None
    _client: pg_oracle.PgWireClient | None = None
    _tmp: str = ""

    @classmethod
    def setUpClass(cls) -> None:
        cls._tmp = tempfile.mkdtemp(prefix="asql-wave4-final3-")
        db_path = os.path.join(cls._tmp, "final3.db")
        cls._srv, port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, db_path
        )
        cls._port = port
        cls._client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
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

    def _query(self, sql: str) -> dict:
        assert self._client is not None
        return self._client.simple_query(sql)

    def test_step42_cast_bool_literals_to_text(self) -> None:
        res = self._query(
            "SELECT CAST(TRUE AS TEXT) AS b_true_txt, CAST(FALSE AS TEXT) AS b_false_txt"
        )
        self.assertIsNone(res["sqlstate"])
        self.assertEqual(res["columns"], ["b_true_txt", "b_false_txt"])
        self.assertEqual(res["rows"], [["true", "false"]])

        res_pgcast = self._query("SELECT TRUE::TEXT, FALSE::TEXT")
        self.assertIsNone(res_pgcast["sqlstate"])
        self.assertEqual(res_pgcast["columns"], ["text", "text"])
        self.assertEqual(res_pgcast["rows"], [["true", "false"]])

        res_unaliased = self._query("SELECT CAST(TRUE AS TEXT), CAST(FALSE AS VARCHAR)")
        self.assertIsNone(res_unaliased["sqlstate"])
        self.assertEqual(res_unaliased["columns"], ["text", "varchar"])
        self.assertEqual(res_unaliased["rows"], [["true", "false"]])

        res_parens = self._query("SELECT CAST((TRUE) AS CHAR), CAST((FALSE) AS CHARACTER VARYING)")
        self.assertIsNone(res_parens["sqlstate"])
        self.assertEqual(res_parens["rows"], [["true", "false"]])

    def test_step42_ints_and_bool_cast_unchanged(self) -> None:
        res = self._query(
            "SELECT CAST(1 AS TEXT), CAST(0 AS TEXT), CAST(CAST(TRUE AS INT) AS TEXT), CAST(NULL AS TEXT)"
        )
        self.assertIsNone(res["sqlstate"])
        self.assertEqual(res["rows"], [["1", "0", "1", None]])

        conn = _PgConn(pg_oracle.PG_DEFAULT_HOST, self._port)
        try:
            cols, rows, err = _parse_messages(
                conn.simple_query("SELECT CAST(TRUE AS BOOLEAN), CAST(FALSE AS BOOLEAN), CAST(TRUE AS TEXT)")
            )
            self.assertIsNone(err)
            self.assertEqual([c["type_oid"] for c in cols], [OID_BOOL, OID_BOOL, OID_TEXT])
            self.assertEqual(rows, [[b"t", b"f", b"true"]])
        finally:
            conn.close()

    def test_step42_sqlite_mode_preserves_1_and_0(self) -> None:
        db_path = os.path.join(self._tmp, "sqlite_bool.db")
        body = f"""
(load "{REPO_ROOT / "load.lisp"}")
(let ((asql.util:*sql-dialect* :sqlite)
      (db (asql.exec:open-db "{db_path}")))
  (unwind-protect
       (let ((r (asql.exec:execute-sql db "SELECT CAST(TRUE AS TEXT), CAST(FALSE AS TEXT)")))
         (format t "RESULT=~S~%" (asql.exec:result-rows r)))
    (asql.exec:close-db db)))
"""
        proc = _run_lisp_file(body, dialect="sqlite")
        self.assertEqual(proc.returncode, 0, proc.stderr)
        self.assertIn('RESULT=(("1" "0"))', proc.stdout)

    def test_parser_ast_and_runtime_helpers(self) -> None:
        db_path = os.path.join(self._tmp, "helpers.db")
        body = f"""
(load "{REPO_ROOT / "load.lisp"}")
(let ((asql.util:*sql-dialect* :postgres)
      (db (asql.exec:open-db "{db_path}")))
  (labels ((show (tag val)
             (format t "~A=~S~%" tag val))
           (eval-q-sql (sql lhs-val)
             (let* ((st (asql.sql:parse-sql sql))
                    (qexpr (asql.sql:stmt-select-where st))
                    (ec (asql.exec::make-ectx
                         :frame (asql.exec::make-rowframe
                                 :groups (list (asql.exec::make-colgroup
                                                :alias "o"
                                                :names #("p" "dept_id")
                                                :values (vector lhs-val 1))))
                         :db db)))
               (asql.exec:eval-quantified qexpr ec)))
           (run-agg-order (sql rows groups)
             (let* ((st (asql.sql:parse-sql sql))
                    (fn (asql.sql:select-item-expr (second (asql.sql:stmt-select-columns st))))
                    (ordered (asql.exec:agg-order-rows fn rows groups db nil nil))
                    (pairs (mapcar (lambda (r)
                                     (let ((ec (asql.exec::make-ectx
                                                :frame (asql.exec::row->frame groups r)
                                                :db db)))
                                       (cons (asql.exec::eval-expr (first (asql.sql:func-expr-args fn)) ec)
                                             (asql.exec::eval-expr (second (asql.sql:func-expr-args fn)) ec))))
                                   ordered)))
               (asql.exec:compute-extra-aggregate-2 "string_agg" pairs))))
    (unwind-protect
         (progn
           (asql.exec:execute-sql db "CREATE TABLE w4_item (id INT, dept_id INT, price INT, tag TEXT)")
           (asql.exec:execute-sql db "INSERT INTO w4_item VALUES (1,1,100,'alpha'),(2,1,200,'beta'),(3,2,150,'beta'),(4,2,50,'gamma'),(5,1,0,'delta')")
           (asql.exec:execute-sql db "CREATE TABLE null_t (grp INT, v INT)")
           (asql.exec:execute-sql db "INSERT INTO null_t VALUES (1,50),(1,NULL),(2,NULL),(3,100),(3,200)")

           ;; 1. AST checks for Step 29
           (let* ((st (asql.sql:parse-sql "SELECT id, tag FROM w4_item WHERE price >= ALL (SELECT price FROM w4_item WHERE dept_id = 2) ORDER BY id"))
                  (w (asql.sql:stmt-select-where st)))
             (show "S29_QUANT_P" (asql.sql:quantified-expr-p w))
             (show "S29_OP" (asql.sql:quantified-expr-op w))
             (show "S29_QUANT" (asql.sql:quantified-expr-quantifier w)))
           ;; = ANY and <> ALL preserve in-expr lowering
           (let ((s-any (asql.sql:stmt-select-where (asql.sql:parse-sql "SELECT id FROM w4_item WHERE price = ANY (SELECT price FROM w4_item)")))
                 (s-ne  (asql.sql:stmt-select-where (asql.sql:parse-sql "SELECT id FROM w4_item WHERE price <> ALL (SELECT price FROM w4_item)")))
                 (s-eq  (asql.sql:stmt-select-where (asql.sql:parse-sql "SELECT id FROM w4_item WHERE price = ALL (SELECT price FROM w4_item)")))
                 (s-na  (asql.sql:stmt-select-where (asql.sql:parse-sql "SELECT id FROM w4_item WHERE price <> ANY (SELECT price FROM w4_item)"))))
             (show "LOWER_EQ_ANY" (asql.sql:in-expr-p s-any))
             (show "LOWER_NE_ALL" (and (asql.sql:in-expr-p s-ne) (asql.sql:in-expr-not-p s-ne)))
             (show "LOWER_EQ_ALL" (asql.sql:quantified-expr-p s-eq))
             (show "LOWER_NE_ANY" (asql.sql:quantified-expr-p s-na)))

           ;; 2. Step 29 exact matching rows via eval-quantified
           (let* ((st (asql.sql:parse-sql "SELECT id, tag FROM w4_item WHERE price >= ALL (SELECT price FROM w4_item WHERE dept_id = 2)"))
                  (qexpr (asql.sql:stmt-select-where st))
                  (items (asql.exec:result-rows (asql.exec:execute-sql db "SELECT id, dept_id, price, tag FROM w4_item ORDER BY id")))
                  (matched nil))
             (dolist (r items)
               (let* ((rv (asql.exec::list-to-vec r))
                      (ec (asql.exec::make-ectx
                           :frame (asql.exec::make-rowframe
                                   :groups (list (asql.exec::make-colgroup
                                                  :alias "w4_item"
                                                  :names #("id" "dept_id" "price" "tag")
                                                  :values rv)))
                           :db db)))
                 (when (asql.exec:sql-truthy-p (asql.exec:eval-quantified qexpr ec))
                   (push (list (aref rv 0) (aref rv 3)) matched))))
             (show "S29_ROWS" (nreverse matched)))

           ;; 3. 3VL NULL and empty-set matrix for ALL / ANY / SOME
           (show "ALL_EMPTY_VAL"  (eval-q-sql "SELECT 1 WHERE o.p >= ALL (SELECT v FROM null_t WHERE grp = 999)" 10))
           (show "ALL_EMPTY_NULL" (eval-q-sql "SELECT 1 WHERE o.p >= ALL (SELECT v FROM null_t WHERE grp = 999)" :sql-null))
           (show "ANY_EMPTY_VAL"  (eval-q-sql "SELECT 1 WHERE o.p >= ANY (SELECT v FROM null_t WHERE grp = 999)" 10))
           (show "ANY_EMPTY_NULL" (eval-q-sql "SELECT 1 WHERE o.p >= ANY (SELECT v FROM null_t WHERE grp = 999)" :sql-null))
           (show "ALL_MIX_FAIL"   (eval-q-sql "SELECT 1 WHERE o.p >= ALL (SELECT v FROM null_t WHERE grp = 1)" 20))
           (show "ALL_MIX_UNK"    (eval-q-sql "SELECT 1 WHERE o.p >= ALL (SELECT v FROM null_t WHERE grp = 1)" 100))
           (show "ANY_MIX_TRUE"   (eval-q-sql "SELECT 1 WHERE o.p >= ANY (SELECT v FROM null_t WHERE grp = 1)" 100))
           (show "ANY_MIX_UNK"    (eval-q-sql "SELECT 1 WHERE o.p >= ANY (SELECT v FROM null_t WHERE grp = 1)" 20))
           (show "ALL_ONLY_NULL"  (eval-q-sql "SELECT 1 WHERE o.p >= ALL (SELECT v FROM null_t WHERE grp = 2)" 20))
           (show "ANY_ONLY_NULL"  (eval-q-sql "SELECT 1 WHERE o.p >= ANY (SELECT v FROM null_t WHERE grp = 2)" 20))
           (show "ALL_LHS_NULL"   (eval-q-sql "SELECT 1 WHERE o.p >= ALL (SELECT v FROM null_t WHERE grp = 3)" :sql-null))
           (show "ANY_LHS_NULL"   (eval-q-sql "SELECT 1 WHERE o.p >= ANY (SELECT v FROM null_t WHERE grp = 3)" :sql-null))
           (show "GT_ALL_150"     (eval-q-sql "SELECT 1 WHERE o.p > ALL (SELECT v FROM null_t WHERE grp = 3)" 150))
           (show "GT_ALL_201"     (eval-q-sql "SELECT 1 WHERE o.p > ALL (SELECT v FROM null_t WHERE grp = 3)" 201))
           (show "LE_ALL_100"     (eval-q-sql "SELECT 1 WHERE o.p <= ALL (SELECT v FROM null_t WHERE grp = 3)" 100))
           (show "LT_ALL_100"     (eval-q-sql "SELECT 1 WHERE o.p < ALL (SELECT v FROM null_t WHERE grp = 3)" 100))
           (show "SOME_GE_100"    (eval-q-sql "SELECT 1 WHERE o.p >= SOME (SELECT v FROM null_t WHERE grp = 3)" 100))
           (show "EQ_ALL_100"     (eval-q-sql "SELECT 1 WHERE o.p = ALL (SELECT v FROM null_t WHERE grp = 3)" 100))
           (show "NE_ANY_100"     (eval-q-sql "SELECT 1 WHERE o.p <> ANY (SELECT v FROM null_t WHERE grp = 3)" 100))
           (show "CORR_GE_ALL"    (eval-q-sql "SELECT 1 WHERE o.p >= ALL (SELECT price FROM w4_item WHERE dept_id = o.dept_id)" 200))
           (show "CORR_GE_ALL_NO" (eval-q-sql "SELECT 1 WHERE o.p >= ALL (SELECT price FROM w4_item WHERE dept_id = o.dept_id)" 150))
           (show "ERR_21000"
                 (handler-case
                     (eval-q-sql "SELECT 1 WHERE o.p >= ALL (SELECT id, price FROM w4_item)" 100)
                   (asql.util:sql-runtime-error (e) (asql.util:asql-error-code e))))

           ;; 4. Step 33 AST & ordering checks via agg-order-rows
           (let* ((st (asql.sql:parse-sql "SELECT dept_id, STRING_AGG(tag, ',' ORDER BY tag DESC NULLS FIRST) AS tags FROM w4_item GROUP BY dept_id"))
                  (fn (asql.sql:select-item-expr (second (asql.sql:stmt-select-columns st))))
                  (oi (first (asql.sql:func-expr-order-by fn))))
             (show "S33_OB_LEN" (length (asql.sql:func-expr-order-by fn)))
             (show "S33_OB_DIR" (asql.sql:order-item-dir oi))
             (show "S33_OB_NULLS" (asql.sql:order-item-nulls oi)))
           (let* ((st (asql.sql:parse-sql "SELECT dept_id, STRING_AGG(tag, ',' ORDER BY tag) FILTER (WHERE tag IS NOT NULL) FROM w4_item GROUP BY dept_id"))
                  (fn (asql.sql:select-item-expr (second (asql.sql:stmt-select-columns st)))))
             (show "S33_OB_AND_FILTER" (and (not (null (asql.sql:func-expr-order-by fn)))
                                            (not (null (asql.sql:func-expr-filter fn))))))
           (show "S33_NON_AGG_ERR"
                 (handler-case
                     (progn (asql.sql:parse-sql "SELECT UPPER(tag ORDER BY tag) FROM w4_item") "OK")
                   (asql.util:sql-syntax-error (e) (asql.util:asql-error-code e))))
           (let ((groups (list (cons "w4_item" #("id" "grp" "tag" "note"))))
                 (r-d1 (list (vector 1 1 "delta" :sql-null)
                             (vector 2 1 "alpha" "a")
                             (vector 3 1 "beta" "b")))
                 (r-d2 (list (vector 4 2 "gamma" "g")
                             (vector 5 2 "beta" "b")))
                 (r-nulls (list (vector 1 1 "b" "k2")
                                (vector 2 1 "a" :sql-null)
                                (vector 3 1 "c" "k1")
                                (vector 4 1 "d" :sql-null))))
             (show "S33_D1_ASC" (run-agg-order "SELECT dept_id, STRING_AGG(tag, ',' ORDER BY tag) FROM w4_item" r-d1 groups))
             (show "S33_D2_ASC" (run-agg-order "SELECT dept_id, STRING_AGG(tag, ',' ORDER BY tag) FROM w4_item" r-d2 groups))
             (show "S33_D1_DESC" (run-agg-order "SELECT dept_id, STRING_AGG(tag, ',' ORDER BY tag DESC) FROM w4_item" r-d1 groups))
             ;; Default PG NULL ordering: ASC -> NULLS LAST, DESC -> NULLS FIRST
             (show "S33_PG_ASC_NULLS" (run-agg-order "SELECT dept_id, STRING_AGG(tag, ',' ORDER BY note ASC, id ASC) FROM w4_item" r-nulls groups))
             (show "S33_PG_DESC_NULLS" (run-agg-order "SELECT dept_id, STRING_AGG(tag, ',' ORDER BY note DESC, id ASC) FROM w4_item" r-nulls groups))
             ;; Explicit NULLS FIRST / LAST overrides
             (show "S33_ASC_NF" (run-agg-order "SELECT dept_id, STRING_AGG(tag, ',' ORDER BY note ASC NULLS FIRST, id ASC) FROM w4_item" r-nulls groups))
             (show "S33_DESC_NL" (run-agg-order "SELECT dept_id, STRING_AGG(tag, ',' ORDER BY note DESC NULLS LAST, id ASC) FROM w4_item" r-nulls groups))))
      (asql.exec:close-db db))))
"""
        proc = _run_lisp_file(body, dialect="pg")
        self.assertEqual(proc.returncode, 0, f"stderr:\n{proc.stderr}\nstdout:\n{proc.stdout}")
        out = proc.stdout
        expected = [
            "S29_QUANT_P=T",
            "S29_OP=:GE",
            "S29_QUANT=:ALL",
            "LOWER_EQ_ANY=T",
            "LOWER_NE_ALL=T",
            "LOWER_EQ_ALL=T",
            "LOWER_NE_ANY=T",
            'S29_ROWS=((2 "beta") (3 "beta"))',
            "ALL_EMPTY_VAL=1",
            "ALL_EMPTY_NULL=1",
            "ANY_EMPTY_VAL=0",
            "ANY_EMPTY_NULL=0",
            "ALL_MIX_FAIL=0",
            "ALL_MIX_UNK=:SQL-NULL",
            "ANY_MIX_TRUE=1",
            "ANY_MIX_UNK=:SQL-NULL",
            "ALL_ONLY_NULL=:SQL-NULL",
            "ANY_ONLY_NULL=:SQL-NULL",
            "ALL_LHS_NULL=:SQL-NULL",
            "ANY_LHS_NULL=:SQL-NULL",
            "GT_ALL_150=0",
            "GT_ALL_201=1",
            "LE_ALL_100=1",
            "LT_ALL_100=0",
            "SOME_GE_100=1",
            "EQ_ALL_100=0",
            "NE_ANY_100=1",
            "CORR_GE_ALL=1",
            "CORR_GE_ALL_NO=0",
            'ERR_21000="21000"',
            "S33_OB_LEN=1",
            "S33_OB_DIR=:DESC",
            "S33_OB_NULLS=:FIRST",
            "S33_OB_AND_FILTER=T",
            'S33_NON_AGG_ERR="42601"',
            'S33_D1_ASC="alpha,beta,delta"',
            'S33_D2_ASC="beta,gamma"',
            'S33_D1_DESC="delta,beta,alpha"',
            'S33_PG_ASC_NULLS="c,b,a,d"',
            'S33_PG_DESC_NULLS="a,d,b,c"',
            'S33_ASC_NF="a,d,c,b"',
            'S33_DESC_NL="b,c,a,d"',
        ]
        for line in expected:
            self.assertIn(line, out, f"missing {line!r} in output:\n{out}")


if __name__ == "__main__":
    unittest.main()
