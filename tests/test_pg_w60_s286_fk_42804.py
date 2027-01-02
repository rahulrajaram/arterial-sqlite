#!/usr/bin/env python3
"""Wave 60 S286: ALTER TABLE / runtime FOREIGN KEY SQLSTATE parity (42804/42830/42704/42703).

Covers:
1. Synthetic TEMP-table validation probes resolve TEMP parents when
   *FK-VALIDATION-CHILD-TEMP-P* is bound (no column-name heuristic), including
   the 12-case foreign_key.sql:826-895 type matrix verified against live PG 17.12.
2. Empty permanent child + shadowing empty TEMP child with identical column names
   and opposite parent type compatibility resolve strictly according to
   *FK-VALIDATION-CHILD-TEMP-P* (NIL -> permanent INT4 OK, T -> TEMP TEXT 42804).
3. Incompatible referencing/referenced column types raise SQLSTATE 42804 (matching
   PG 17.12), including composite FKs where the 1st position matches and only the
   2nd position is incompatible, plus directional int->numeric (OK) vs numeric->int (42804).
4. Missing explicit parent column raises 42703 (checked before count/uniqueness),
   column-count mismatch raises 42830 with exact grammar ("disagree"), missing
   PK/UNIQUE constraint raises 42830, and omitted parent columns with no PK raise 42704.
5. Permanent child referencing a TEMP-only parent preserves S67's deferred XX000
   contract (never silently binding to TEMP).
6. SQLite dialect raises exact SQLSTATE XX000 with 'foreign key mismatch - "c_sq" referencing "p_sq"'.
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
from pg_regress_diff import EphemeralPostgres, run_query_safe  # noqa: E402

DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""
DEFAULT_PG_BIN = os.environ.get("PG_BIN") or ""
DEFAULT_PG_LIB = os.environ.get("PG_LIB") or ""


def _close_proc(proc: subprocess.Popen[bytes] | None) -> None:
    if proc is None:
        return
    if proc.poll() is None:
        proc.terminate()
        try:
            proc.wait(timeout=10)
        except subprocess.TimeoutExpired:
            proc.kill()
            proc.wait(timeout=5)
    for stream in (proc.stdout, proc.stderr):
        if stream is not None:
            try:
                stream.close()
            except OSError:
                pass


def _run_lisp(lisp_body: str, dialect: str = "pg") -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ASQL_ROOT"] = str(REPO_ROOT)
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    dial_kw = ":postgres" if dialect == "pg" else ":sqlite"
    prog = (
        f'(load "{REPO_ROOT}/load.lisp")\n'
        f'(in-package #:asql.exec)\n'
        f'(let ((asql.util:*sql-dialect* {dial_kw}))\n'
        f'{lisp_body}\n)\n'
    )
    return subprocess.run(
        [DEFAULT_ARTERIAL, "eval", "-p", prog],
        env=env,
        text=True,
        capture_output=True,
        timeout=30,
    )


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL)
    and pathlib.Path(DEFAULT_ARTERIAL).is_file()
    and bool(DEFAULT_PG_BIN)
    and pathlib.Path(DEFAULT_PG_BIN).is_dir(),
    "ARTERIAL_BIN or PG_BIN unavailable",
)
class TestPgFkAlterConstraint42804S286(unittest.TestCase):
    _tmp: str = ""
    _pg_cm: EphemeralPostgres | None = None
    _pg_srv: EphemeralPostgres | None = None
    _art_proc: subprocess.Popen[bytes] | None = None
    _art_port: int = 0

    @classmethod
    def setUpClass(cls) -> None:
        base_dir = os.environ.get("TMPDIR", "/fast/tmp")
        if not os.path.isdir(base_dir):
            base_dir = "/tmp"
        cls._tmp = tempfile.mkdtemp(prefix="asql_s286_", dir=base_dir)
        cls._pg_cm = EphemeralPostgres(
            DEFAULT_PG_BIN,
            pg_lib=DEFAULT_PG_LIB or None,
            base_tmp=cls._tmp,
        )
        cls._pg_srv = cls._pg_cm.__enter__()
        art_db = os.path.join(cls._tmp, "art_s286.db")
        cls._art_proc, cls._art_port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, art_db
        )

    @classmethod
    def tearDownClass(cls) -> None:
        _close_proc(cls._art_proc)
        cls._art_proc = None
        if cls._pg_cm is not None:
            cls._pg_cm.__exit__(None, None, None)
            cls._pg_cm = None
            cls._pg_srv = None
        if cls._tmp:
            shutil.rmtree(cls._tmp, ignore_errors=True)
            cls._tmp = ""

    def _connect_pair(self, db_name: str):
        assert self._pg_srv is not None
        self._pg_srv.create_db(db_name)
        pg_c = self._pg_srv.connect(db_name, timeout=10.0)
        art_c = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            self._art_port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=10.0,
        )
        return pg_c, art_c

    def test_temp_table_fk_type_matrix_and_binding_vs_pg17(self) -> None:
        """Verify foreign_key.sql:826-895 against live PG 17.12 and Arterial's
        VALIDATE-FOREIGN-KEYS with *FK-VALIDATION-CHILD-TEMP-P* bound to T
        (matching the caller binding wired at engine-ddl-core.lisp:9988)."""
        assert self._pg_srv is not None
        self._pg_srv.create_db("s286_temp_fk")
        pg_c = self._pg_srv.connect("s286_temp_fk", timeout=10.0)
        cases = [
            ("fk_2_3", ["x2"], ["id3"], "42804"),
            ("fk_2_1", ["x2"], ["id1"], "42804"),
            ("fk_3_1", ["x3"], ["id1"], "42804"),
            ("fk_1_2", ["x1"], ["id2"], "42804"),
            ("fk_1_3", ["x1"], ["id3"], None),
            ("fk_4_2", ["x4"], ["id2"], None),
            ("fk_5_1", ["x5"], ["id1"], None),
            ("fk_123_123", ["x1", "x2", "x3"], ["id1", "id2", "id3"], None),
            ("fk_213_213", ["x2", "x1", "x3"], ["id2", "id1", "id3"], None),
            ("fk_253_213", ["x2", "x5", "x3"], ["id2", "id1", "id3"], None),
            ("fk_123_231", ["x1", "x2", "x3"], ["id2", "id3", "id1"], "42804"),
            ("fk_241_132", ["x2", "x4", "x1"], ["id1", "id3", "id2"], "42804"),
        ]
        try:
            self.assertIsNone(
                run_query_safe(
                    pg_c,
                    "CREATE TEMP TABLE pktable_s286 ("
                    "id1 INT4 PRIMARY KEY, id2 VARCHAR(4) UNIQUE, "
                    "id3 REAL UNIQUE, UNIQUE(id1, id2, id3))",
                    timeout_s=5.0,
                )["sqlstate"]
            )
            self.assertIsNone(
                run_query_safe(
                    pg_c,
                    "CREATE TEMP TABLE fktable_s286 ("
                    "x1 INT4 REFERENCES pktable_s286(id1), "
                    "x2 VARCHAR(4) REFERENCES pktable_s286(id2), "
                    "x3 REAL REFERENCES pktable_s286(id3), "
                    "x4 TEXT, x5 INT2)",
                    timeout_s=5.0,
                )["sqlstate"]
            )
            for cname, ccols, pcols, expected in cases:
                sql = (
                    f"ALTER TABLE fktable_s286 ADD CONSTRAINT {cname} "
                    f"FOREIGN KEY ({','.join(ccols)}) REFERENCES pktable_s286({','.join(pcols)})"
                )
                pg_res = run_query_safe(pg_c, sql, timeout_s=5.0)
                self.assertEqual(pg_res["sqlstate"], expected, f"PG mismatch on {sql}: {pg_res}")
        finally:
            pg_c.close()
            self._pg_srv.drop_db("s286_temp_fk")

        lisp_checks = "\n".join(
            f'(run-case "{cname}" \'({" ".join(chr(34)+c+chr(34) for c in ccols)}) '
            f'\'({" ".join(chr(34)+p+chr(34) for p in pcols)}))'
            for cname, ccols, pcols, _ in cases
        )
        res = _run_lisp(
            f'''
(let ((db (open-db)))
  (execute-sql db "CREATE TEMP TABLE pktable_s286 (id1 INT4 PRIMARY KEY, id2 VARCHAR(4) UNIQUE, id3 REAL UNIQUE, UNIQUE(id1, id2, id3))")
  (execute-sql db "CREATE TEMP TABLE fktable_s286 (x1 INT4, x2 VARCHAR(4), x3 REAL, x4 TEXT, x5 INT2)")
  (setf (asql-db-foreign-keys db) t)
  (let ((tbl (find-table-for-query db "fktable_s286")))
    (flet ((run-case (label ccols pcols)
             (let* ((fk (asql.sql::make-fk-def :parent "pktable_s286" :cols pcols))
                    (probe (make-asql-table :name (asql-table-name tbl)
                                            :columns (asql-table-columns tbl)
                                            :rows nil
                                            :foreign-keys (list (list ccols fk))))
                    (got "OK"))
               (handler-case
                   (let ((*fk-validation-child-temp-p* t))
                     (validate-foreign-keys probe nil db t))
                 (sql-runtime-error (e)
                   (setq got (asql.util:asql-error-code e))))
               (format t "~A=~A~%" label got))))
      {lisp_checks})))
''',
            dialect="pg",
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        got = dict(
            line.split("=", 1)
            for line in res.stdout.strip().splitlines()
            if "=" in line
        )
        for cname, _, _, expected in cases:
            self.assertEqual(got.get(cname), expected or "OK", f"{cname}: {got}")

    def test_empty_shadowed_perm_and_temp_opposite_parent_types(self) -> None:
        """Empty permanent child and empty shadowing TEMP child with identical
        column names must resolve to different parents based solely on
        *FK-VALIDATION-CHILD-TEMP-P* (no column-name / NIL-row heuristic)."""
        res = _run_lisp(
            '''
(let ((db (open-db)))
  (execute-sql db "CREATE TABLE sh_p (id INT4 PRIMARY KEY)")
  (execute-sql db "CREATE TABLE sh_c (id INT4, pid INT4)")
  (execute-sql db "CREATE TEMP TABLE sh_p (id TEXT PRIMARY KEY)")
  (execute-sql db "CREATE TEMP TABLE sh_c (id INT4, pid INT4)")
  (setf (asql-db-foreign-keys db) t)
  (let* ((fk (asql.sql::make-fk-def :parent "sh_p" :cols '("id")))
         (probe (make-asql-table :name "sh_c"
                                 :columns (asql-table-columns (find-table db "sh_c"))
                                 :rows nil
                                 :foreign-keys (list (list '("pid") fk))))
         (perm-res "OK")
         (temp-res "OK")
         (unspec-res "OK"))
    (handler-case
        (let ((*fk-validation-child-temp-p* nil))
          (validate-foreign-keys probe nil db t))
      (sql-runtime-error (e) (setq perm-res (asql.util:asql-error-code e))))
    (handler-case
        (let ((*fk-validation-child-temp-p* t))
          (validate-foreign-keys probe nil db t))
      (sql-runtime-error (e) (setq temp-res (asql.util:asql-error-code e))))
    (handler-case
        (validate-foreign-keys probe nil db t)
      (sql-runtime-error (e) (setq unspec-res (asql.util:asql-error-code e))))
    (format t "PERM=~A~%TEMP=~A~%UNSPEC=~A~%" perm-res temp-res unspec-res)))
''',
            dialect="pg",
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        got = dict(
            line.split("=", 1)
            for line in res.stdout.strip().splitlines()
            if "=" in line
        )
        self.assertEqual(got.get("PERM"), "OK", got)
        self.assertEqual(got.get("TEMP"), "42804", got)
        # Without explicit binding, fresh probe is not EQ to TEMP catalog entry -> permanent.
        self.assertEqual(got.get("UNSPEC"), "OK", got)

    def test_perm_fk_42804_42830_42704_42703_composite_and_s67(self) -> None:
        assert self._pg_srv is not None
        pg_c, art_c = self._connect_pair("s286_perm_fk")
        try:
            stmts = [
                ("CREATE TABLE p_int_s286 (a INT4 PRIMARY KEY)", None),
                ("CREATE TABLE f_txt_s286 (a TEXT)", None),
                ("ALTER TABLE f_txt_s286 ADD CONSTRAINT fk_ti FOREIGN KEY (a) REFERENCES p_int_s286(a)", "42804"),
                ("CREATE TABLE f_i2_s286 (a INT2)", None),
                ("ALTER TABLE f_i2_s286 ADD CONSTRAINT fk_i2 FOREIGN KEY (a) REFERENCES p_int_s286(a)", None),
                # Directional numeric vs int
                ("CREATE TABLE p_num_s286 (a NUMERIC PRIMARY KEY)", None),
                ("CREATE TABLE f_i4n_s286 (a INT4)", None),
                ("ALTER TABLE f_i4n_s286 ADD CONSTRAINT fk_in FOREIGN KEY (a) REFERENCES p_num_s286(a)", None),
                ("CREATE TABLE f_ni4_s286 (a NUMERIC)", None),
                ("ALTER TABLE f_ni4_s286 ADD CONSTRAINT fk_ni FOREIGN KEY (a) REFERENCES p_int_s286(a)", "42804"),
                # Composite FK: 1st column matches (INT4 -> INT4), ONLY 2nd position incompatible (TEXT -> INT4)
                ("CREATE TABLE p_c2_s286 (a INT4, b INT4, UNIQUE(a, b))", None),
                ("CREATE TABLE f_c2_s286 (a INT4, b TEXT)", None),
                ("ALTER TABLE f_c2_s286 ADD CONSTRAINT fk_c2 FOREIGN KEY (a, b) REFERENCES p_c2_s286(a, b)", "42804"),
                # Missing unique constraint (42830) and omitted cols with no PK (42704)
                ("CREATE TABLE p_nu_s286 (a INT4)", None),
                ("CREATE TABLE f_nu_s286 (a INT4)", None),
                ("ALTER TABLE f_nu_s286 ADD CONSTRAINT fk_nu FOREIGN KEY (a) REFERENCES p_nu_s286(a)", "42830"),
                # CREATE TABLE path hits 42704 (engine-ddl-core.lisp:9973 ALTER path still emits 42830).
                ("CREATE TABLE f_nn_s286 (a INT4 REFERENCES p_nu_s286)", "42704"),
                # Missing explicit parent column -> 42703
                ("ALTER TABLE f_nu_s286 ADD CONSTRAINT fk_mc FOREIGN KEY (a) REFERENCES p_nu_s286(no_such_col)", "42703"),
                # Column count mismatch -> 42830
                ("ALTER TABLE f_nu_s286 ADD CONSTRAINT fk_cnt FOREIGN KEY (a) REFERENCES p_c2_s286(a, b)", "42830"),
                ("CREATE TABLE p_comp_s286 (a INT4, b TEXT, UNIQUE(a, b))", None),
                ("CREATE TABLE f_sub_s286 (a INT4)", None),
                ("ALTER TABLE f_sub_s286 ADD CONSTRAINT fk_sub FOREIGN KEY (a) REFERENCES p_comp_s286(a)", "42830"),
                ("CREATE TABLE p_part_s286 (a INT4)", None),
                ("CREATE UNIQUE INDEX p_part_s286_ix ON p_part_s286(a) WHERE a > 0", None),
                ("CREATE TABLE f_part_s286 (a INT4)", None),
                ("ALTER TABLE f_part_s286 ADD CONSTRAINT fk_part FOREIGN KEY (a) REFERENCES p_part_s286(a)", "42830"),
            ]
            for sql, expected in stmts:
                pg_res = run_query_safe(pg_c, sql, timeout_s=5.0)
                art_res = run_query_safe(art_c, sql, timeout_s=5.0)
                self.assertEqual(pg_res["sqlstate"], expected, f"PG mismatch on {sql}: {pg_res}")
                self.assertEqual(art_res["sqlstate"], expected, f"ART mismatch on {sql}: {art_res}")

            # Preserve S67 contract: permanent child referencing TEMP-only parent raises XX000 at INSERT.
            self.assertIsNone(
                run_query_safe(art_c, "CREATE TEMP TABLE p_only_temp_s286 (id INT PRIMARY KEY)", timeout_s=5.0)["sqlstate"]
            )
            self.assertIsNone(
                run_query_safe(art_c, "CREATE TABLE c_perm_bad_s286 (id INT PRIMARY KEY, pid INT REFERENCES p_only_temp_s286)", timeout_s=5.0)["sqlstate"]
            )
            ins_res = run_query_safe(art_c, "INSERT INTO c_perm_bad_s286 VALUES (1, 1)", timeout_s=5.0)
            self.assertEqual(ins_res["sqlstate"], "XX000", ins_res)
            self.assertIn('foreign key mismatch - "c_perm_bad_s286" referencing "p_only_temp_s286"', ins_res["error_message"])
        finally:
            pg_c.close()
            art_c.close()
            self._pg_srv.drop_db("s286_perm_fk")

    def test_constraints_fk_resolve_parent_cols_42703_42830_42704(self) -> None:
        """Directly exercise FK-RESOLVE-PARENT-COLS in constraints.lisp for
        42703 (missing explicit parent col checked before count/uniqueness),
        42830 ('disagree' grammar on count mismatch), and 42704 (no PK)."""
        res = _run_lisp(
            '''
(let ((db (open-db)))
  (execute-sql db "CREATE TABLE p_no_pk (a INT4, b INT4)")
  (execute-sql db "CREATE TABLE c_tbl (x INT4, y INT4)")
  (flet ((check (label spec)
           (handler-case
               (progn (fk-resolve-parent-cols db (find-table db "c_tbl") spec)
                      (format t "~A=OK|~%" label))
             (sql-runtime-error (e)
               (format t "~A=~A|~A~%" label (asql.util:asql-error-code e)
                       (asql.util:asql-error-message e))))))
    (check "NO_PK" (list 0 "p_no_pk" nil))
    (check "MISSING_COL" (list 0 "p_no_pk" '("no_such_col")))
    (check "MISSING_AND_ARITY" (list 0 "p_no_pk" '("a" "no_such_col")))
    (check "ARITY" (list 0 "p_no_pk" '("a" "b")))
    (check "NO_UNIQ" (list 0 "p_no_pk" '("a")))))
''',
            dialect="pg",
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        got = {}
        for line in res.stdout.strip().splitlines():
            if "=" in line:
                k, v = line.split("=", 1)
                got[k] = v.split("|", 1)
        self.assertEqual(got["NO_PK"], ["42704", 'there is no primary key for referenced table "p_no_pk"'])
        self.assertEqual(got["MISSING_COL"], ["42703", 'column "no_such_col" referenced in foreign key constraint does not exist'])
        self.assertEqual(got["MISSING_AND_ARITY"], ["42703", 'column "no_such_col" referenced in foreign key constraint does not exist'])
        self.assertEqual(got["ARITY"], ["42830", "number of referencing and referenced columns for foreign key disagree"])
        self.assertEqual(got["NO_UNIQ"], ["42830", 'there is no unique constraint matching given keys for referenced table "p_no_pk"'])


class TestSqliteFkMismatchUnchangedS286(unittest.TestCase):
    def test_sqlite_keeps_exact_xx000_foreign_key_mismatch(self) -> None:
        res = _run_lisp(
            '''
(let ((db (open-db)))
  (execute-sql db "PRAGMA foreign_keys = ON")
  (execute-sql db "CREATE TABLE p_sq (a INTEGER)")
  (execute-sql db "CREATE TABLE c_sq (id INTEGER PRIMARY KEY, pid INTEGER REFERENCES p_sq(a))")
  (handler-case
      (progn (execute-sql db "INSERT INTO c_sq VALUES (1, 1)")
             (format t "CODE=OK|~%"))
    (sql-runtime-error (e)
      (format t "CODE=~A|~A~%" (asql.util:asql-error-code e)
              (asql.util:asql-error-message e)))))
''',
            dialect="sqlite",
        )
        self.assertEqual(res.returncode, 0, res.stderr)
        self.assertIn(
            'CODE=XX000|foreign key mismatch - "c_sq" referencing "p_sq"',
            res.stdout.splitlines(),
        )


if __name__ == "__main__":
    unittest.main()
