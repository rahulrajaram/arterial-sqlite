"""Focused tests for Wave 23 S72: CoW unique-cache, window misuse before DML
mutation, TEMP-table parent FK referential actions & multi-FK child tables,
self-referencing ON UPDATE CASCADE ordering, and MATCH FULL engine/catalog support.
"""
from __future__ import annotations

import os
import subprocess
import tempfile
import unittest
from pathlib import Path

import sys

REPO_ROOT = Path(__file__).resolve().parent.parent
if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import pg_oracle  # noqa: E402


def _arterial_bin() -> str:
    return os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")


def _run_lisp(code: str, dialect: str = "pg", timeout: int = 30) -> subprocess.CompletedProcess[str]:
    env = os.environ.copy()
    env["ARTERIAL_BIN"] = _arterial_bin()
    env["ASQL_DIALECT"] = dialect
    env.pop("ASQL_MODE", None)
    wrapped = (
        f'(load "{REPO_ROOT / "load.lisp"}")\n'
        "(in-package #:asql.exec)\n"
        f"(let ((asql.util::*sql-dialect* :{ 'postgres' if dialect == 'pg' else 'sqlite' }))\n"
        f"{code}\n"
        ")\n"
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", prefix="s72_", dir="/fast/tmp", delete=False) as tf:
        tf.write(wrapped)
        tf_path = tf.name
    try:
        return subprocess.run(
            [_arterial_bin(), tf_path],
            capture_output=True,
            text=True,
            cwd=str(REPO_ROOT),
            env=env,
            timeout=timeout,
        )
    finally:
        try:
            os.unlink(tf_path)
        except OSError:
            pass


def _q(client: pg_oracle.PgWireClient, sql: str) -> tuple[list[str], list[list[str | None]], str | None]:
    res = client.simple_query(sql)
    if res["sqlstate"]:
        return [], [], res["sqlstate"]
    return res["columns"], res["rows"], None


class TestS72LispUnits(unittest.TestCase):
    def test_cow_uc_node_immutability_and_compaction(self) -> None:
        code = """
(let* ((ht (make-hash-table :test 'equal))
       (_ (progn (dotimes (i 200) (setf (gethash i ht) t)) nil))
       (base (make-uc-node :ht ht :parent nil :size 200 :depth 0 :shared-p nil)))
  (declare (ignore _))
  (setf (uc-node-shared-p base) t)
  ;; Child write must not mutate shared base.
  (let ((c1 (uc-node-ensure-mutable base 1)))
    (assert (not (eq c1 base)))
    (uc-node-add-key c1 999)
    (assert (not (uc-node-has-key-p base 999)))
    (assert (uc-node-has-key-p c1 999))
    (assert (uc-node-has-key-p c1 0))
    ;; Simulate 15 serial commits sharing each tip to exercise compaction.
    (let ((tip c1))
      (dotimes (k 15)
        (setf (uc-node-shared-p tip) t)
        (let ((next (uc-node-ensure-mutable tip 1)))
          (uc-node-add-key next (+ 1000 k))
          (assert (not (uc-node-has-key-p tip (+ 1000 k))))
          (setq tip next)))
      (assert (< (uc-node-depth tip) 8))
      (assert (uc-node-has-key-p tip 0))
      (assert (uc-node-has-key-p tip 199))
      (assert (uc-node-has-key-p tip 999))
      (dotimes (k 15)
        (assert (uc-node-has-key-p tip (+ 1000 k))))
      (assert (not (uc-node-has-key-p base 1000)))
      (format t "OK depth=~D~%" (uc-node-depth tip)))))
"""
        proc = _run_lisp(code)
        self.assertEqual(proc.returncode, 0, f"stdout={proc.stdout} stderr={proc.stderr}")
        self.assertIn("OK depth=", proc.stdout)

    def test_match_full_enforcement_and_catalog_roundtrip(self) -> None:
        code = """
(let ((db (open-db ":memory:")))
  (setf (asql-db-foreign-keys db) t)
  (execute-sql db "CREATE TABLE p (a INT, b INT, PRIMARY KEY (a, b))")
  (execute-sql db "INSERT INTO p VALUES (1, 10), (2, 20)")
  (execute-sql db "CREATE TABLE c (id INT PRIMARY KEY, x INT, y INT)")
  ;; Attach a MATCH FULL composite FK directly (S73 owns parser.lisp).
  (let* ((ctbl (find-table db "c"))
         (fk (asql.sql::make-fk-def :parent "p" :cols '("a" "b")
                                    :on-delete :no-action :on-update :no-action
                                    :deferrable nil :initially-deferred nil
                                    :match-type :full)))
    (setf (asql-table-foreign-keys ctbl) (list (list '("x" "y") fk)))
    ;; 1. All NULL passes.
    (assert (null (row-fk-violation ctbl (vector 1 +sql-null+ +sql-null+) db)))
    (validate-foreign-keys ctbl (list (vector 1 +sql-null+ +sql-null+)) db)
    ;; 2. Full matching key passes.
    (assert (null (row-fk-violation ctbl (vector 2 1 10) db)))
    (validate-foreign-keys ctbl (list (vector 2 1 10)) db)
    ;; 3. Full non-matching key fails 23503.
    (let ((v (row-fk-violation ctbl (vector 3 9 99) db)))
      (assert (and v (string= (car v) "23503"))))
    ;; 4. Mixed NULL/non-NULL fails 23503 in BOTH row-fk-violation and validate-foreign-keys.
    (let ((v1 (row-fk-violation ctbl (vector 4 1 +sql-null+) db))
          (v2 (row-fk-violation ctbl (vector 5 +sql-null+ 10) db)))
      (assert (and v1 (string= (car v1) "23503")))
      (assert (and v2 (string= (car v2) "23503"))))
    (let ((got-err nil))
      (handler-case
          (validate-foreign-keys ctbl (list (vector 4 1 +sql-null+)) db)
        (sql-runtime-error (e)
          (setq got-err (asql-error-code e))))
      (assert (equal got-err "23503")))
    ;; 5. Catalog encode/decode preserves :full, :partial, :simple and rejects bad flags/tails.
    (let* ((cat (db->catalog db (make-hash-table :test 'equal) (make-hash-table :test 'equal)))
           (bytes (p1-catalog-encode cat))
           (dec (p1-catalog-decode bytes))
           (ctspec (find-if (lambda (t0) (string= (getf t0 :name) "c")) (getf dec :tables)))
           (cfk (second (first (getf ctspec :foreign-keys))))
           (restored (%catalog-entry->fk-def cfk)))
      (assert (eq (asql.sql::fk-def-match-type restored) :full)))
    ;; Legacy 2-element and 6-element entries decode to :simple.
    (assert (eq (asql.sql::fk-def-match-type (%catalog-entry->fk-def '("p" ("a")))) :simple))
    (assert (eq (asql.sql::fk-def-match-type
                 (%catalog-entry->fk-def '("p" ("a") :cascade :restrict t nil)))
                :simple))
    ;; Invalid match flags (#b11 = 12 and upper bits #x10) must signal io-error.
    (let ((bad1 nil) (bad2 nil))
      (handler-case (%u8->fk-match-type 12)
        (io-error () (setq bad1 t)))
      (handler-case (%u8->fk-match-type #x10)
        (io-error () (setq bad2 t)))
      (assert bad1)
      (assert bad2))
    ;; Partial match-type round-trips cleanly.
    (let* ((pfk (asql.sql::make-fk-def :parent "p" :cols '("a" "b") :match-type :partial))
           (ent (%fk-def->catalog-entry pfk))
           (rt (%catalog-entry->fk-def ent)))
      (assert (eq (asql.sql::fk-def-match-type rt) :partial)))
    ;; Truncated 2-byte tail still signals io-error.
    (let* ((cat (db->catalog db (make-hash-table :test 'equal) (make-hash-table :test 'equal)))
           (bytes (p1-catalog-encode cat))
           (trunc (make-array (+ (length bytes) 2) :element-type '(unsigned-byte 8) :initial-element 0))
           (got-trunc nil))
      (dotimes (i (length bytes)) (setf (aref trunc i) (aref bytes i)))
      (handler-case (p1-catalog-decode trunc)
        (io-error () (setq got-trunc t)))
      (assert got-trunc))
    (format t "OK~%")))
"""
        proc = _run_lisp(code)
        self.assertEqual(proc.returncode, 0, f"stdout={proc.stdout} stderr={proc.stderr}")
        self.assertIn("OK", proc.stdout)


class TestS72PgWire(unittest.TestCase):
    def setUp(self) -> None:
        self.tmpdir = tempfile.TemporaryDirectory()
        self.db_path = str(Path(self.tmpdir.name) / "test.db")
        self.proc, self.port = pg_oracle._start_arterial_server(REPO_ROOT, _arterial_bin(), self.db_path)

    def tearDown(self) -> None:
        self.proc.terminate()
        try:
            self.proc.wait(timeout=5)
        except subprocess.TimeoutExpired:
            self.proc.kill()
            self.proc.wait(timeout=5)
        if self.proc.stdout is not None:
            self.proc.stdout.close()
        if self.proc.stderr is not None:
            self.proc.stderr.close()
        self.tmpdir.cleanup()

    def _client(self) -> pg_oracle.PgWireClient:
        return pg_oracle.PgWireClient("127.0.0.1", self.port, timeout=10.0)

    def test_cow_unique_cache_isolation_and_serial_commits(self) -> None:
        c1 = self._client()
        c2 = self._client()
        try:
            _, _, err = _q(c1, "CREATE TABLE items (id INT PRIMARY KEY, code TEXT UNIQUE)")
            self.assertIsNone(err)
            for i in range(1, 51):
                _, _, err = _q(c1, f"INSERT INTO items VALUES ({i}, 'k{i}')")
                self.assertIsNone(err)

            # Session 1 starts TX, Session 2 inserts & commits id=100.
            _, _, err = _q(c1, "BEGIN")
            self.assertIsNone(err)
            _, _, err = _q(c2, "INSERT INTO items VALUES (100, 'k100')")
            self.assertIsNone(err)

            # Session 1 snapshot must NOT see id=100 on insert, so local insert succeeds.
            _, _, err = _q(c1, "INSERT INTO items VALUES (100, 'local100')")
            self.assertIsNone(err)
            # Commit replay detects the conflict with Session 2 and refuses atomically.
            _, _, err = _q(c1, "COMMIT")
            self.assertEqual(err, "23505")
            _, _, err = _q(c1, "ROLLBACK")
            self.assertIsNone(err)

            # Session 2's row must remain intact and unique.
            _, rows, err = _q(c2, "SELECT id, code FROM items WHERE id = 100")
            self.assertIsNone(err)
            self.assertEqual(rows, [["100", "k100"]])

            # Savepoint rollback + 15 serial transactions (exercises CoW compaction).
            _, _, err = _q(c1, "BEGIN")
            self.assertIsNone(err)
            _, _, err = _q(c1, "INSERT INTO items VALUES (200, 'k200')")
            self.assertIsNone(err)
            _, _, err = _q(c1, "SAVEPOINT sp1")
            self.assertIsNone(err)
            _, _, err = _q(c1, "INSERT INTO items VALUES (201, 'k201')")
            self.assertIsNone(err)
            _, _, err = _q(c1, "ROLLBACK TO sp1")
            self.assertIsNone(err)
            _, _, err = _q(c1, "INSERT INTO items VALUES (201, 'k201-new')")
            self.assertIsNone(err)
            _, _, err = _q(c1, "COMMIT")
            self.assertIsNone(err)

            for i in range(300, 315):
                _, _, err = _q(c1, "BEGIN")
                self.assertIsNone(err)
                _, _, err = _q(c1, f"INSERT INTO items VALUES ({i}, 'k{i}')")
                self.assertIsNone(err)
                _, _, err = _q(c1, "COMMIT")
                self.assertIsNone(err)

            # Duplicate against base and compacted keys must still fail 23505.
            _, _, err = _q(c1, "INSERT INTO items VALUES (1, 'dup1')")
            self.assertEqual(err, "23505")
            _, _, err = _q(c1, "INSERT INTO items VALUES (310, 'dup310')")
            self.assertEqual(err, "23505")
        finally:
            c1.close()
            c2.close()

    def test_window_misuse_rejected_before_dml_mutation(self) -> None:
        c = self._client()
        try:
            _, _, err = _q(c, "CREATE TABLE emp (id INT PRIMARY KEY, salary INT)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO emp VALUES (1, 100), (2, 200), (3, 300)")
            self.assertIsNone(err)

            for sql in (
                "DELETE FROM emp WHERE (rank() OVER (ORDER BY salary)) > 0",
                "DELETE FROM emp RETURNING rank() OVER (ORDER BY salary)",
                "UPDATE emp SET salary = rank() OVER (ORDER BY salary)",
                "UPDATE emp SET salary = 0 RETURNING rank() OVER (ORDER BY salary)",
                "INSERT INTO emp VALUES (4, 400) RETURNING rank() OVER (ORDER BY salary)",
            ):
                _, _, err = _q(c, sql)
                self.assertEqual(err, "42P20", f"expected 42P20 for: {sql}")

            _, rows, err = _q(c, "SELECT id, salary FROM emp ORDER BY id")
            self.assertIsNone(err)
            self.assertEqual(rows, [["1", "100"], ["2", "200"], ["3", "300"]])

            # Valid window inside scalar subquery in RETURNING is still permitted.
            _, rows, err = _q(
                c,
                "DELETE FROM emp WHERE id = 3 RETURNING id, (SELECT count(*) OVER () FROM emp WHERE id = 1)",
            )
            self.assertIsNone(err)
            self.assertEqual(rows, [["3", "1"]])
        finally:
            c.close()

    def test_temp_parent_fk_multi_col_and_selfref_cascade(self) -> None:
        c = self._client()
        try:
            # Multi-FK TEMP child table (mirrors foreign_key.sql users/tasks).
            _, _, err = _q(c, "CREATE TEMP TABLE users (id INT PRIMARY KEY, name TEXT NOT NULL)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO users VALUES (1, 'a'), (2, 'b'), (3, 'c')")
            self.assertIsNone(err)
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE tasks ("
                "id INT PRIMARY KEY, "
                "owner INT REFERENCES users ON UPDATE CASCADE ON DELETE SET NULL, "
                "worker INT REFERENCES users ON UPDATE CASCADE ON DELETE SET NULL, "
                "checked_by INT REFERENCES users ON UPDATE CASCADE ON DELETE SET NULL)",
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO tasks VALUES (1,1,NULL,NULL), (2,2,2,NULL), (3,3,3,3)")
            self.assertIsNone(err)

            _, _, err = _q(c, "UPDATE users SET id = 4 WHERE id = 3")
            self.assertIsNone(err)
            _, rows, err = _q(c, "SELECT id, owner, worker, checked_by FROM tasks ORDER BY id")
            self.assertIsNone(err)
            self.assertEqual(rows, [["1", "1", None, None], ["2", "2", "2", None], ["3", "4", "4", "4"]])

            _, _, err = _q(c, "DELETE FROM users WHERE id = 4")
            self.assertIsNone(err)
            _, rows, err = _q(c, "SELECT id, owner, worker, checked_by FROM tasks ORDER BY id")
            self.assertIsNone(err)
            self.assertEqual(rows, [["1", "1", None, None], ["2", "2", "2", None], ["3", None, None, None]])

            # Self-referencing ON UPDATE CASCADE on TEMP table.
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE selfref (a INT PRIMARY KEY, b INT, "
                "FOREIGN KEY (b) REFERENCES selfref (a) ON UPDATE CASCADE ON DELETE CASCADE)",
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO selfref VALUES (0, 0), (1, 1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "UPDATE selfref SET a = 123 WHERE a = 0")
            self.assertIsNone(err)
            _, _, err = _q(c, "UPDATE selfref SET a = 456 WHERE a = 123")
            self.assertIsNone(err)
            _, rows, err = _q(c, "SELECT a, b FROM selfref ORDER BY a")
            self.assertIsNone(err)
            self.assertEqual(rows, [["1", "1"], ["456", "456"]])

            # Invalid explicit b value during self-FK UPDATE must roll back atomically.
            _, _, err = _q(c, "UPDATE selfref SET a = 999, b = 888 WHERE a = 456")
            self.assertEqual(err, "23503")
            _, rows, err = _q(c, "SELECT a, b FROM selfref ORDER BY a")
            self.assertIsNone(err)
            self.assertEqual(rows, [["1", "1"], ["456", "456"]])

            # Permanent/TEMP parent isolation.
            _, _, err = _q(c, "CREATE TABLE p_iso (id INT PRIMARY KEY)")
            self.assertIsNone(err)
            _, _, err = _q(c, "CREATE TABLE c_iso (pid INT REFERENCES p_iso ON DELETE CASCADE)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO p_iso VALUES (1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO c_iso VALUES (1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "CREATE TEMP TABLE p_iso (id INT PRIMARY KEY)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO p_iso VALUES (1)")
            self.assertIsNone(err)
            # Deleting from temp p_iso must NOT cascade into permanent c_iso.
            _, _, err = _q(c, "DELETE FROM p_iso WHERE id = 1")
            self.assertIsNone(err)
            _, rows, err = _q(c, "SELECT pid FROM c_iso")
            self.assertIsNone(err)
            self.assertEqual(rows, [["1"]])
        finally:
            c.close()

    def test_astra_p1_multi_fk_snapshot_and_no_action_deferral(self) -> None:
        c = self._client()
        try:
            # P1 #1: SET DEFAULT before composite DELETE CASCADE on original row (1, 1)
            # must NOT lose the cascade when (0, 1) already exists in parent.
            _, _, err = _q(c, "CREATE TEMP TABLE p1 (id INT PRIMARY KEY, b INT, UNIQUE (id, b))")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO p1 VALUES (0, 1), (1, 1)")
            self.assertIsNone(err)
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE c1 ("
                "a INT DEFAULT 0 REFERENCES p1(id) ON DELETE SET DEFAULT, "
                "b INT, "
                "FOREIGN KEY (a, b) REFERENCES p1(id, b) ON DELETE CASCADE)",
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO c1 VALUES (1, 1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "DELETE FROM p1 WHERE id = 1")
            self.assertIsNone(err)
            _, rows, err = _q(c, "SELECT a, b FROM c1")
            self.assertIsNone(err)
            self.assertEqual(rows, [])

            # P1 #2a: NO ACTION declared before ON DELETE CASCADE must succeed when
            # the cascade removes the referencing child row.
            _, _, err = _q(c, "CREATE TEMP TABLE p2 (id INT PRIMARY KEY)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO p2 VALUES (1), (2), (3), (4)")
            self.assertIsNone(err)
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE c_na_cas ("
                "a INT REFERENCES p2(id) ON DELETE NO ACTION, "
                "b INT REFERENCES p2(id) ON DELETE CASCADE)",
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO c_na_cas VALUES (1, 1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "DELETE FROM p2 WHERE id = 1")
            self.assertIsNone(err)
            _, rows, err = _q(c, "SELECT a, b FROM c_na_cas")
            self.assertIsNone(err)
            self.assertEqual(rows, [])

            # P1 #2b: NO ACTION + SET NULL must still fail 23503 and roll back.
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE c_na_sn ("
                "a INT REFERENCES p2(id) ON DELETE NO ACTION, "
                "b INT REFERENCES p2(id) ON DELETE SET NULL)",
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO c_na_sn VALUES (2, 2)")
            self.assertIsNone(err)
            _, _, err = _q(c, "DELETE FROM p2 WHERE id = 2")
            self.assertEqual(err, "23503")
            _, rows, err = _q(c, "SELECT a, b FROM c_na_sn")
            self.assertIsNone(err)
            self.assertEqual(rows, [["2", "2"]])

            # P1 #2c: RESTRICT declared before CASCADE must fail 23503 immediately.
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE c_res_cas ("
                "a INT REFERENCES p2(id) ON DELETE RESTRICT, "
                "b INT REFERENCES p2(id) ON DELETE CASCADE)",
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO c_res_cas VALUES (3, 3)")
            self.assertIsNone(err)
            _, _, err = _q(c, "DELETE FROM p2 WHERE id = 3")
            self.assertEqual(err, "23503")
            _, rows, err = _q(c, "SELECT a, b FROM c_res_cas")
            self.assertIsNone(err)
            self.assertEqual(rows, [["3", "3"]])

            # P1 #2d: CASCADE declared before RESTRICT must still fail 23503 immediately.
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE c_cas_res ("
                "a INT REFERENCES p2(id) ON DELETE CASCADE, "
                "b INT REFERENCES p2(id) ON DELETE RESTRICT)",
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO c_cas_res VALUES (4, 4)")
            self.assertIsNone(err)
            _, _, err = _q(c, "DELETE FROM p2 WHERE id = 4")
            self.assertEqual(err, "23503")
            _, rows, err = _q(c, "SELECT a, b FROM c_cas_res")
            self.assertIsNone(err)
            self.assertEqual(rows, [["4", "4"]])
        finally:
            c.close()

    def test_astra_r2_diamond_cascade_and_cross_frame_no_action(self) -> None:
        c = self._client()
        try:
            # Diamond #1: P -> A -> B (DELETE CASCADE) plus P -> B (SET NULL).
            # Deleting P(1) must NOT let B's pre-recursion snapshot resurrect B.
            _, _, err = _q(c, "CREATE TEMP TABLE dp (id INT PRIMARY KEY)")
            self.assertIsNone(err)
            _, _, err = _q(c, "CREATE TEMP TABLE da (id INT PRIMARY KEY, pid INT REFERENCES dp(id) ON DELETE CASCADE)")
            self.assertIsNone(err)
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE db ("
                "id INT PRIMARY KEY, "
                "aid INT REFERENCES da(id) ON DELETE CASCADE, "
                "pid INT REFERENCES dp(id) ON DELETE SET NULL)",
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO dp VALUES (1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO da VALUES (1, 1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO db VALUES (1, 1, 1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "DELETE FROM dp WHERE id = 1")
            self.assertIsNone(err)
            for tbl in ("dp", "da", "db"):
                _, rows, err = _q(c, f"SELECT id FROM {tbl}")
                self.assertIsNone(err)
                self.assertEqual(rows, [], f"{tbl} should be empty after diamond cascade")

            # Diamond #2: P -> A and P -> B CASCADE, with C -> A NO ACTION and C -> B CASCADE.
            # Deleting P(1) must succeed because B's cascade removes C.
            _, _, err = _q(c, "CREATE TEMP TABLE xp (id INT PRIMARY KEY)")
            self.assertIsNone(err)
            _, _, err = _q(c, "CREATE TEMP TABLE xa (id INT PRIMARY KEY, pid INT REFERENCES xp(id) ON DELETE CASCADE)")
            self.assertIsNone(err)
            _, _, err = _q(c, "CREATE TEMP TABLE xb (id INT PRIMARY KEY, pid INT REFERENCES xp(id) ON DELETE CASCADE)")
            self.assertIsNone(err)
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE xc ("
                "id INT PRIMARY KEY, "
                "aid INT REFERENCES xa(id) ON DELETE NO ACTION, "
                "bid INT REFERENCES xb(id) ON DELETE CASCADE)",
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO xp VALUES (1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO xa VALUES (1, 1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO xb VALUES (1, 1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO xc VALUES (1, 1, 1)")
            self.assertIsNone(err)
            _, _, err = _q(c, "DELETE FROM xp WHERE id = 1")
            self.assertIsNone(err)
            for tbl in ("xp", "xa", "xb", "xc"):
                _, rows, err = _q(c, f"SELECT id FROM {tbl}")
                self.assertIsNone(err)
                self.assertEqual(rows, [], f"{tbl} should be empty after cross-frame NO ACTION + CASCADE")

            # Negative control: C -> A NO ACTION and C -> B SET NULL must still fail 23503 and roll back.
            _, _, err = _q(
                c,
                "CREATE TEMP TABLE xc_fail ("
                "id INT PRIMARY KEY, "
                "aid INT REFERENCES xa(id) ON DELETE NO ACTION, "
                "bid INT REFERENCES xb(id) ON DELETE SET NULL)",
            )
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO xp VALUES (2)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO xa VALUES (2, 2)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO xb VALUES (2, 2)")
            self.assertIsNone(err)
            _, _, err = _q(c, "INSERT INTO xc_fail VALUES (2, 2, 2)")
            self.assertIsNone(err)
            _, _, err = _q(c, "DELETE FROM xp WHERE id = 2")
            self.assertEqual(err, "23503")
            for tbl in ("xp", "xa", "xb", "xc_fail"):
                _, rows, err = _q(c, f"SELECT id FROM {tbl}")
                self.assertIsNone(err)
                self.assertEqual(rows, [["2"]], f"{tbl} should be rolled back on 23503")
        finally:
            c.close()


if __name__ == "__main__":
    unittest.main()
