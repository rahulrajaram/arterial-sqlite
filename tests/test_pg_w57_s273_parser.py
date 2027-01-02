#!/usr/bin/env python3
"""Wave 57 S273 tests: PG parser batch.

Covers:
1. FETCH / MOVE / CLOSE cursor commands:
   - FETCH [direction] [FROM | IN] <cursor_name> -> (:fetch dir count cursor-name)
   - MOVE [direction] [FROM | IN] <cursor_name>  -> (:move dir count cursor-name)
   - CLOSE { <cursor_name> | ALL }               -> (:close cursor-name-or-all)
   - All PG directions: NEXT, PRIOR, FIRST, LAST, ABSOLUTE n, RELATIVE n,
     FORWARD [n | ALL], BACKWARD [n | ALL], ALL, bare count, omitted direction.
2. ON CONFLICT ON CONSTRAINT <name> DO NOTHING | DO UPDATE SET ... [WHERE ...]
   -> stmt-insert-upsert-target = (:constraint "<name>")
3. Alias on a parenthesized join:
   - Plain alias (no col alias list, no inner using-alias) -> sets join-ref-using-alias
   - Column alias list (ii, jj, ...) -> crisp 0A000
   - Outer alias over inner USING (...) AS x -> preserves 0A000
4. Real PG 17.12 regress lines from /fast/tmp/wave56.json
5. Flag-off (*pg-enable-next-ast* nil) preserves legacy 0A000/42601
6. SQLite dialect unchanged
7. Invalid syntax raises sql-syntax-error (42601)
"""

from __future__ import annotations

import json
import os
import subprocess
import tempfile
import unittest

REPO_ROOT = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
ARTERIAL_BIN = os.environ.get("ARTERIAL_BIN", "/fast/tmp/arterial-c56/arterial")
LOAD_LISP = os.path.join(REPO_ROOT, "load.lisp")
WAVE56_JSON = "/fast/tmp/wave56.json"
PG17_SQL_DIR = "/workspace/.agent-state/arterial-sql/pg17-regress/sql"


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
        f'(in-package #:asql.sql)\n'
        f'(let ((asql.util:*sql-dialect* {dialect_sym}))\n'
        f'{expr}\n'
        f')\n'
    )
    with tempfile.NamedTemporaryFile("w", suffix=".lisp", delete=False) as tf:
        tf.write(driver)
        tf_path = tf.name
    try:
        res = subprocess.run(
            [ARTERIAL_BIN, tf_path],
            cwd=REPO_ROOT,
            env=env,
            capture_output=True,
            text=True,
            timeout=60,
        )
    finally:
        if os.path.exists(tf_path):
            os.unlink(tf_path)
    if res.returncode != 0:
        raise AssertionError(
            f"arterial exited {res.returncode}\nSTDOUT:\n{res.stdout}\nSTDERR:\n{res.stderr}"
        )
    return res.stdout


def _lisp_escape(s: str) -> str:
    return s.replace("\\", "\\\\").replace('"', '\\"')


def _read_sql_stmt(filename: str, start_line: int) -> str:
    path = os.path.join(PG17_SQL_DIR, filename)
    with open(path) as f:
        lines = f.read().splitlines()
    buf = []
    for i in range(start_line - 1, len(lines)):
        line = lines[i]
        buf.append(line)
        if ";" in line:
            break
    stmt = "\n".join(buf).strip()
    semi = stmt.find(";")
    if semi >= 0:
        stmt = stmt[:semi]
    return stmt.strip()


class TestW57S273Parser(unittest.TestCase):
    def test_cursor_fetch_move_close(self) -> None:
        expr = r'''
(labels ((assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  ;; FETCH defaults and prepositions
  (assert-equal (parse-sql "FETCH ok") '(:fetch :next 1 "ok") "fetch bare")
  (assert-equal (parse-sql "fetch from foo") '(:fetch :next 1 "foo") "fetch from")
  (assert-equal (parse-sql "FETCH IN foo") '(:fetch :next 1 "foo") "fetch in")
  ;; All directions on FETCH
  (assert-equal (parse-sql "FETCH NEXT c") '(:fetch :next 1 "c") "fetch next")
  (assert-equal (parse-sql "FETCH NEXT FROM c") '(:fetch :next 1 "c") "fetch next from")
  (assert-equal (parse-sql "FETCH PRIOR IN c") '(:fetch :prior 1 "c") "fetch prior in")
  (assert-equal (parse-sql "FETCH FIRST FROM c") '(:fetch :first 1 "c") "fetch first")
  (assert-equal (parse-sql "FETCH LAST c") '(:fetch :last 1 "c") "fetch last")
  (assert-equal (parse-sql "FETCH ABSOLUTE 5 FROM c") '(:fetch :absolute 5 "c") "fetch abs 5")
  (assert-equal (parse-sql "FETCH ABSOLUTE -1 IN c") '(:fetch :absolute -1 "c") "fetch abs -1")
  (assert-equal (parse-sql "FETCH ABSOLUTE +2 c") '(:fetch :absolute 2 "c") "fetch abs +2")
  (assert-equal (parse-sql "FETCH ABSOLUTE 0 FROM c") '(:fetch :absolute 0 "c") "fetch abs 0")
  (assert-equal (parse-sql "FETCH RELATIVE 3 FROM c") '(:fetch :relative 3 "c") "fetch rel 3")
  (assert-equal (parse-sql "FETCH RELATIVE -2 IN c") '(:fetch :relative -2 "c") "fetch rel -2")
  (assert-equal (parse-sql "FETCH FORWARD c") '(:fetch :forward 1 "c") "fetch fwd")
  (assert-equal (parse-sql "FETCH FORWARD FROM c") '(:fetch :forward 1 "c") "fetch fwd from")
  (assert-equal (parse-sql "FETCH FORWARD 7 IN c") '(:fetch :forward 7 "c") "fetch fwd 7")
  (assert-equal (parse-sql "FETCH FORWARD -4 c") '(:fetch :forward -4 "c") "fetch fwd -4")
  (assert-equal (parse-sql "FETCH FORWARD ALL FROM c") '(:fetch :forward :all "c") "fetch fwd all")
  (assert-equal (parse-sql "FETCH BACKWARD c") '(:fetch :backward 1 "c") "fetch bwd")
  (assert-equal (parse-sql "FETCH BACKWARD IN c") '(:fetch :backward 1 "c") "fetch bwd in")
  (assert-equal (parse-sql "FETCH BACKWARD 3 FROM c") '(:fetch :backward 3 "c") "fetch bwd 3")
  (assert-equal (parse-sql "fetch backward all in c1") '(:fetch :backward :all "c1") "fetch bwd all")
  (assert-equal (parse-sql "FETCH ALL FROM c") '(:fetch :forward :all "c") "fetch all")
  (assert-equal (parse-sql "FETCH ALL c") '(:fetch :forward :all "c") "fetch all bare")
  (assert-equal (parse-sql "FETCH 10 FROM c") '(:fetch :forward 10 "c") "fetch 10 from")
  (assert-equal (parse-sql "FETCH -5 IN c") '(:fetch :forward -5 "c") "fetch -5 in")
  (assert-equal (parse-sql "FETCH +5 c") '(:fetch :forward 5 "c") "fetch +5 bare")
  ;; Quoted identifiers matching keywords
  (assert-equal (parse-sql "FETCH \"from\"") '(:fetch :next 1 "from") "fetch qident from")
  (assert-equal (parse-sql "FETCH \"next\"") '(:fetch :next 1 "next") "fetch qident next")
  (assert-equal (parse-sql "FETCH FORWARD \"all\"") '(:fetch :forward 1 "all") "fetch fwd qident all")
  ;; MOVE
  (assert-equal (parse-sql "move forward all in c1") '(:move :forward :all "c1") "move fwd all")
  (assert-equal (parse-sql "MOVE c") '(:move :next 1 "c") "move bare")
  (assert-equal (parse-sql "MOVE BACKWARD 2 FROM c") '(:move :backward 2 "c") "move bwd 2")
  (assert-equal (parse-sql "MOVE ABSOLUTE -1 c") '(:move :absolute -1 "c") "move abs -1")
  (assert-equal (parse-sql "MOVE RELATIVE +4 IN c") '(:move :relative 4 "c") "move rel +4")
  (assert-equal (parse-sql "MOVE 10 FROM c") '(:move :forward 10 "c") "move 10")
  (assert-equal (parse-sql "MOVE ALL c") '(:move :forward :all "c") "move all")
  ;; CLOSE
  (assert-equal (parse-sql "CLOSE c") '(:close "c") "close c")
  (assert-equal (parse-sql "CLOSE ALL") '(:close :all) "close all")
  (assert-equal (parse-sql "close all") '(:close :all) "close all lower")
  (assert-equal (parse-sql "CLOSE \"all\"") '(:close "all") "close qident all")
  (format t "CURSORS_OK~%"))
'''
        self.assertIn("CURSORS_OK", _run_lisp(expr))

    def test_on_conflict_on_constraint(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b))))
  (let ((st (parse-sql "INSERT INTO circles VALUES('<(20,20), 10>', '<(0,0), 4>') ON CONFLICT ON CONSTRAINT circles_c1_c2_excl DO NOTHING")))
    (assert-true (stmt-insert-p st) "struct")
    (assert-equal (stmt-insert-upsert-target st) '(:constraint "circles_c1_c2_excl") "target")
    (assert-equal (stmt-insert-upsert-action st) :nothing "action")
    (assert-equal (stmt-insert-upsert-sets st) nil "sets")
    (assert-equal (stmt-insert-upsert-where st) nil "where"))

  (let ((st (parse-sql "INSERT INTO circles VALUES('<(20,20), 10>', '<(0,0), 4>') ON CONFLICT ON CONSTRAINT circles_c1_c2_excl DO UPDATE SET c2 = EXCLUDED.c2 WHERE circles.c2 IS NOT NULL")))
    (assert-equal (stmt-insert-upsert-target st) '(:constraint "circles_c1_c2_excl") "upd target")
    (assert-equal (stmt-insert-upsert-action st) :update "upd action")
    (assert-equal (length (stmt-insert-upsert-sets st)) 1 "upd sets")
    (assert-true (not (null (stmt-insert-upsert-where st))) "upd where"))

  ;; Quoted constraint name (lexer lower-cases :qident) and chained ON CONFLICT
  (let ((st (parse-sql "INSERT INTO t VALUES (1) ON CONFLICT ON CONSTRAINT \"MyCon\" DO NOTHING ON CONFLICT (id) DO UPDATE SET v = 2")))
    (assert-equal (stmt-insert-upsert-target st) '(:constraint "mycon") "quoted name")
    (assert-equal (length (stmt-insert-extra-conflicts st)) 1 "chained extra")
    (assert-equal (first (first (stmt-insert-extra-conflicts st))) '("id") "chained second target"))

  (format t "ON_CONSTRAINT_OK~%"))
'''
        self.assertIn("ON_CONSTRAINT_OK", _run_lisp(expr))

    def test_paren_join_alias(self) -> None:
        expr = r'''
(labels ((assert-true (cond msg)
           (unless cond (error "ASSERT-FAIL: ~A" msg)))
         (assert-equal (a b msg)
           (unless (equal a b)
             (error "ASSERT-FAIL: ~A (got ~S expected ~S)" msg a b)))
         (assert-err (sql expected-code msg)
           (let ((code nil))
             (handler-case (parse-sql sql)
               (sql-unsupported-error (e) (setq code (asql-error-code e)))
               (sql-syntax-error (e) (setq code (asql-error-code e))))
             (assert-equal code expected-code msg))))
  ;; Plain alias with AS
  (let* ((st (parse-sql "SELECT * FROM (J1_TBL JOIN J2_TBL USING (i)) AS x WHERE J1_TBL.t = 'one'"))
         (fr (stmt-select-from st)))
    (assert-true (join-ref-p fr) "join-ref")
    (assert-equal (join-ref-using-alias fr) "x" "using-alias x"))

  ;; Implicit alias without AS
  (let* ((st (parse-sql "SELECT * FROM int8_tbl x join (int4_tbl x cross join int4_tbl y) j on q1 = f1"))
         (fr (stmt-select-from st))
         (rhs (join-ref-right fr)))
    (assert-true (join-ref-p rhs) "rhs join-ref")
    (assert-equal (join-ref-using-alias rhs) "j" "implicit alias j"))

  ;; Column alias list on paren join parses cleanly via %pg-col-alias-sentinel-ref (W60 S285)
  (let ((st (parse-sql "SELECT ii, tt, kk FROM (J1_TBL CROSS JOIN J2_TBL) AS tx (ii, jj, tt, ii2, kk)")))
    (assert-true (subquery-ref-p (stmt-select-from st)) "join:89 wrapped subquery-ref"))
  (let ((st (parse-sql "SELECT tx.ii, tx.jj, tx.kk FROM (J1_TBL t1 (a, b, c) CROSS JOIN J2_TBL t2 (d, e)) AS tx (ii, jj, tt, ii2, kk)")))
    (assert-true (subquery-ref-p (stmt-select-from st)) "join:93 wrapped subquery-ref"))
  (let ((st (parse-sql "SELECT * FROM (int8_tbl i cross join int4_tbl j) ss(a,b,c,d)")))
    (assert-true (subquery-ref-p (stmt-select-from st)) "join:3097 wrapped subquery-ref"))

  ;; Outer alias over inner USING (...) AS x preserves 0A000 (join:135, join:664)
  (assert-err "SELECT * FROM (J1_TBL JOIN J2_TBL USING (i) AS x) AS xx WHERE x.i = 1"
              "0A000" "join:135 nested using-alias 0A000")
  (assert-err "select bar.*, unnamed_join.* from (t1 join t2 using (a) as foo) as bar, t3 as unnamed_join for update of foo"
              "0A000" "join:664 nested using-alias 0A000")

  (format t "PAREN_JOIN_OK~%"))
'''
        self.assertIn("PAREN_JOIN_OK", _run_lisp(expr))

    def test_wave56_regress_lines(self) -> None:
        if not os.path.exists(WAVE56_JSON):
            self.skipTest(f"{WAVE56_JSON} not present")
        with open(WAVE56_JSON) as f:
            data = json.load(f)

        parse_ok = []
        expect_0a000 = []
        for s in data["suites"]:
            suite = s["suite"]
            for d in s.get("divergences", []):
                art = d.get("art") or {}
                msg = art.get("error_message") or ""
                code = art.get("sqlstate") or ""
                sql = (d.get("sql") or "").strip()
                ln = d.get("line")
                label = f"{suite}:L{ln}"

                if code == "42601" and sql.lower().startswith(("fetch", "move", "close")):
                    parse_ok.append((label, sql))
                elif code == "0A000" and msg == "ON CONFLICT ON CONSTRAINT is not supported":
                    parse_ok.append((label, sql))
                elif code == "0A000" and msg == "alias on a parenthesized join is not supported":
                    # Read untruncated line if wave56 truncated with "..."
                    if "..." in sql and os.path.exists(os.path.join(PG17_SQL_DIR, f"{suite}.sql")):
                        sql = _read_sql_stmt(f"{suite}.sql", int(ln))
                    if (suite, ln) in {("join", 135), ("join", 664)}:
                        expect_0a000.append((label, sql))
                    elif (suite, ln) == ("subselect", 471):
                        # Gets past parenthesized join alias; hits unrelated TABLESAMPLE SYSTEM (...) 42601.
                        continue
                    else:
                        parse_ok.append((label, sql))

        # Include CLOSE c from transactions.sql:284
        parse_ok.append(("transactions:L284", "CLOSE c"))

        self.assertGreaterEqual(len(parse_ok), 35, f"expected >=35 parse_ok cases, got {len(parse_ok)}")
        self.assertEqual(len(expect_0a000), 2, f"expected 2 0A000 cases, got {expect_0a000}")

        forms = []
        for label, sql in parse_ok:
            esc = _lisp_escape(sql)
            forms.append(
                f'(let ((st (parse-sql "{esc}"))) '
                f'(unless st (error "NIL-AST for {label}")) '
                f'(incf ok-count))'
            )
        for label, sql in expect_0a000:
            esc = _lisp_escape(sql)
            forms.append(
                f'(let ((code nil)) '
                f'(handler-case (parse-sql "{esc}") '
                f'(sql-unsupported-error (e) (setq code (asql-error-code e)))) '
                f'(unless (equal code "0A000") (error "EXPECTED-0A000 for {label}, got ~S" code)) '
                f'(incf u-count))'
            )

        expr = (
            '(let ((ok-count 0) (u-count 0))\n'
            + "\n".join(forms)
            + '\n(format t "WAVE56_OK=~D WAVE56_0A000=~D~%" ok-count u-count))'
        )
        out = _run_lisp(expr)
        self.assertIn(f"WAVE56_OK={len(parse_ok)} WAVE56_0A000={len(expect_0a000)}", out)

    def test_flag_off_and_sqlite_fail_closed(self) -> None:
        cases = [
            ("FETCH 10 FROM c", "42601", "42601"),
            ("MOVE FORWARD ALL IN c1", "42601", "42601"),
            ("CLOSE c", "42601", "42601"),
            ("CLOSE ALL", "42601", "42601"),
            ("INSERT INTO t VALUES (1) ON CONFLICT ON CONSTRAINT pk DO NOTHING", "0A000", "42601"),
            ("SELECT * FROM (t1 CROSS JOIN t2) AS tx", "0A000", "0A000"),
            ("SELECT * FROM (t1 CROSS JOIN t2) AS tx (a, b)", "0A000", "0A000"),
        ]
        pg_forms = []
        sq_forms = []
        for sql, flag_off_code, sqlite_code in cases:
            esc = _lisp_escape(sql)
            pg_cond = "sql-unsupported-error" if flag_off_code == "0A000" else "sql-syntax-error"
            pg_forms.append(
                f'(let ((code nil)) '
                f'(handler-case (parse-sql "{esc}") ({pg_cond} (e) (setq code (asql-error-code e)))) '
                f'(unless (equal code "{flag_off_code}") (error "FLAG-OFF {esc} expected {flag_off_code} got ~S" code)))'
            )
            sq_cond = "sql-unsupported-error" if sqlite_code == "0A000" else "sql-syntax-error"
            sq_forms.append(
                f'(let ((code nil)) '
                f'(handler-case (parse-sql "{esc}") ({sq_cond} (e) (setq code (asql-error-code e)))) '
                f'(unless (equal code "{sqlite_code}") (error "SQLITE {esc} expected {sqlite_code} got ~S" code)))'
            )
        pg_expr = '(let ((*pg-enable-next-ast* nil))\n' + "\n".join(pg_forms) + '\n(format t "FLAG_OFF_OK~%"))'
        sq_expr = "(progn\n" + "\n".join(sq_forms) + '\n(format t "SQLITE_OK~%"))'
        self.assertIn("FLAG_OFF_OK", _run_lisp(pg_expr, dialect="pg"))
        self.assertIn("SQLITE_OK", _run_lisp(sq_expr, dialect="sqlite"))

    def test_invalid_syntax_42601(self) -> None:
        bad = [
            "FETCH",
            "FETCH FROM",
            "FETCH IN",
            "FETCH NEXT",
            "FETCH PRIOR",
            "FETCH FIRST",
            "FETCH LAST",
            "FETCH ALL",
            "FETCH FORWARD",
            "FETCH BACKWARD",
            "FETCH 10",
            "FETCH FORWARD 10",
            "FETCH FORWARD 10.5 FROM c",
            "FETCH 10.5 FROM c",
            "FETCH ABSOLUTE FROM c",
            "FETCH ABSOLUTE + FROM c",
            "FETCH RELATIVE - FROM c",
            "FETCH ALL 5 FROM c",
            "FETCH NEXT 5 FROM c",
            "FETCH 10 20 FROM c",
            "FETCH FROM FROM c",
            "FETCH \"ALL\" c",
            "FETCH c extra",
            "MOVE",
            "MOVE FORWARD FROM",
            "MOVE ABSOLUTE 1.5 c",
            "CLOSE",
            "CLOSE c extra",
            "CLOSE ALL c",
            "INSERT INTO t VALUES (1) ON CONFLICT ON foo DO NOTHING",
            "INSERT INTO t VALUES (1) ON CONFLICT ON CONSTRAINT DO NOTHING",
            "INSERT INTO t VALUES (1) ON CONFLICT ON CONSTRAINT c1",
            "INSERT INTO t VALUES (1) ON CONFLICT ON CONSTRAINT c1 WHERE a > 0 DO NOTHING",
            "INSERT INTO t VALUES (1) ON CONFLICT ON CONSTRAINT c1.c2 DO NOTHING",
            "SELECT * FROM (t1 CROSS JOIN t2) AS tx ()",
            "SELECT * FROM (t1 CROSS JOIN t2) AS tx (a, )",
        ]
        forms = []
        for sql in bad:
            esc = _lisp_escape(sql)
            forms.append(
                f'(let ((code nil)) '
                f'(handler-case (parse-sql "{esc}") '
                f'(sql-syntax-error (e) (setq code (asql-error-code e)))) '
                f'(unless (equal code "42601") (error "BAD {esc} expected 42601 got ~S" code)))'
            )
        expr = "(progn\n" + "\n".join(forms) + f'\n(format t "BAD_OK=~D~%" {len(bad)}))'
        out = _run_lisp(expr)
        self.assertIn(f"BAD_OK={len(bad)}", out)


if __name__ == "__main__":
    unittest.main()
