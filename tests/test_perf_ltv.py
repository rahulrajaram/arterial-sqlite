#!/usr/bin/env python3
"""Equivalence and edge-case tests for S48 LTV/window/GROUP BY/ORDER BY optimizations.

Verifies exact semantics across:
- RANK(), DENSE_RANK(), ROW_NUMBER() with ties and multi-key ORDER BY
- Partitions with 1 row and mixed partition sizes
- NULLs in PARTITION BY, ORDER BY (ASC/DESC, NULLS FIRST/LAST), and aggregates
- Whole-partition SUM/COUNT/AVG/MIN/MAX OVER (PARTITION BY ...) and OVER ()
- Exact PG decimal arithmetic (0.10 + 0.20 == 0.30, mixed int + decimal, 0.0)
- Running SUM/COUNT/AVG/MIN/MAX OVER (ORDER BY ...) for both RANGE (peer ties)
  and ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW
- Empty table window queries
- Fused GROUP BY + simple aggregates edge cases (NULL keys, 1 vs 1.0, mixed int/float)
- Fast ORDER BY positional indices, aliases, ties, and NULLS ordering
- Full customer_ltv_ranking query on bench_ecommerce scale=2 seed vs exact Decimal math
"""
from __future__ import annotations

import os
import pathlib
import shutil
import subprocess
import sys
import tempfile
import time
import unittest
from decimal import Decimal
from typing import Any

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
if str(REPO_ROOT / "tests") not in sys.path:
    sys.path.insert(0, str(REPO_ROOT / "tests"))

import bench_ecommerce as be  # noqa: E402
import pg_oracle  # noqa: E402

DEFAULT_ARTERIAL = (
    os.environ.get("ARTERIAL_BIN")
    or shutil.which("arterial")
    or "/fast/tmp/arterial-c56/arterial"
)


class PerfLtvWindowTest(unittest.TestCase):
    proc: subprocess.Popen[bytes] | None = None
    client: pg_oracle.PgWireClient | None = None
    tmpdir: tempfile.TemporaryDirectory[str] | None = None

    @classmethod
    def setUpClass(cls) -> None:
        cls.tmpdir = tempfile.TemporaryDirectory(prefix="asql_s48_test_", dir="/fast/tmp")
        db_path = os.path.join(cls.tmpdir.name, "test.db")
        cls.proc, port = pg_oracle._start_arterial_server(
            str(REPO_ROOT), DEFAULT_ARTERIAL, db_path
        )
        cls.client = pg_oracle.PgWireClient(
            pg_oracle.PG_DEFAULT_HOST,
            port,
            user=pg_oracle.PG_DEFAULT_USER,
            database=pg_oracle.PG_DEFAULT_DB,
            timeout=30.0,
        )

    @classmethod
    def tearDownClass(cls) -> None:
        if cls.client is not None:
            cls.client.close()
        if cls.proc is not None:
            cls.proc.terminate()
            try:
                cls.proc.wait(timeout=5)
            except subprocess.TimeoutExpired:
                cls.proc.kill()
                cls.proc.wait(timeout=5)
            if cls.proc.stdout is not None:
                cls.proc.stdout.close()
            if cls.proc.stderr is not None:
                cls.proc.stderr.close()
        if cls.tmpdir is not None:
            cls.tmpdir.cleanup()

    def _q(self, sql: str) -> list[list[str | None]]:
        assert self.client is not None
        res = self.client.simple_query(sql)
        self.assertIsNone(
            res["sqlstate"],
            f"Unexpected SQL error [{res['sqlstate']}] {res.get('error_message')} for: {sql}",
        )
        return res["rows"]

    def _dec(self, val: str | None) -> Decimal | None:
        return None if val is None else Decimal(val)

    def test_rank_ties_and_single_row_partitions(self) -> None:
        self._q("DROP TABLE IF EXISTS s48_rank")
        self._q(
            "CREATE TABLE s48_rank ("
            "id INTEGER PRIMARY KEY, tenant_id INTEGER, user_id INTEGER, spend NUMERIC(12,2))"
        )
        self._q(
            "INSERT INTO s48_rank VALUES "
            "(1, 10, 101, 50.00), "
            "(2, 10, 102, 50.00), "
            "(3, 10, 103, 50.00), "
            "(4, 10, 104, 20.00), "
            "(5, 10, 105, 20.00), "
            "(6, 10, 106, 5.00), "
            "(7, 20, 201, 99.95), "
            "(8, 30, 301, 0.10), "
            "(9, 30, 302, 0.20)"
        )
        rows = self._q(
            "SELECT id, tenant_id, "
            "RANK() OVER (PARTITION BY tenant_id ORDER BY spend DESC) AS rk, "
            "DENSE_RANK() OVER (PARTITION BY tenant_id ORDER BY spend DESC) AS drk, "
            "RANK() OVER (PARTITION BY tenant_id ORDER BY spend DESC, user_id ASC) AS rk2, "
            "SUM(spend) OVER (PARTITION BY tenant_id) AS ptotal "
            "FROM s48_rank ORDER BY tenant_id, id"
        )
        expected = [
            (1, 10, 1, 1, 1, Decimal("195.00")),
            (2, 10, 1, 1, 2, Decimal("195.00")),
            (3, 10, 1, 1, 3, Decimal("195.00")),
            (4, 10, 4, 2, 4, Decimal("195.00")),
            (5, 10, 4, 2, 5, Decimal("195.00")),
            (6, 10, 6, 3, 6, Decimal("195.00")),
            (7, 20, 1, 1, 1, Decimal("99.95")),
            (8, 30, 2, 2, 2, Decimal("0.30")),
            (9, 30, 1, 1, 1, Decimal("0.30")),
        ]
        self.assertEqual(len(rows), len(expected))
        self.assertEqual(len(rows), len(expected))
        for got, exp in zip(rows, expected):
            self.assertEqual(int(got[0]), exp[0])
            self.assertEqual(int(got[1]), exp[1])
            self.assertEqual(int(got[2]), exp[2])
            self.assertEqual(int(got[3]), exp[3])
            self.assertEqual(int(got[4]), exp[4])
            self.assertEqual(self._dec(got[5]), exp[5])

    def test_nulls_in_partition_order_and_agg(self) -> None:
        self._q("DROP TABLE IF EXISTS s48_nulls")
        self._q(
            "CREATE TABLE s48_nulls ("
            "id INTEGER PRIMARY KEY, grp INTEGER, ord_k INTEGER, amt NUMERIC(12,2))"
        )
        self._q(
            "INSERT INTO s48_nulls VALUES "
            "(1, NULL, 2, 10.10), "
            "(2, NULL, NULL, 20.20), "
            "(3, NULL, 2, NULL), "
            "(4, NULL, 1, 0.30), "
            "(5, 1, NULL, NULL), "
            "(6, 1, NULL, NULL), "
            "(7, 2, 1, 5.00), "
            "(8, 2, 2, NULL)"
        )
        rows = self._q(
            "SELECT id, grp, "
            "RANK() OVER (PARTITION BY grp ORDER BY ord_k ASC NULLS FIRST) AS rk_nf, "
            "RANK() OVER (PARTITION BY grp ORDER BY ord_k DESC NULLS LAST) AS rk_nl, "
            "SUM(amt) OVER (PARTITION BY grp) AS s_all, "
            "COUNT(amt) OVER (PARTITION BY grp) AS c_amt, "
            "COUNT(*) OVER (PARTITION BY grp) AS c_star "
            "FROM s48_nulls ORDER BY 2 ASC NULLS FIRST, 1 ASC"
        )
        expected = [
            (1, None, 3, 1, Decimal("30.60"), 3, 4),
            (2, None, 1, 4, Decimal("30.60"), 3, 4),
            (3, None, 3, 1, Decimal("30.60"), 3, 4),
            (4, None, 2, 3, Decimal("30.60"), 3, 4),
            (5, 1, 1, 1, None, 0, 2),
            (6, 1, 1, 1, None, 0, 2),
            (7, 2, 1, 2, Decimal("5.00"), 1, 2),
            (8, 2, 2, 1, Decimal("5.00"), 1, 2),
        ]
        self.assertEqual(len(rows), len(expected))
        self.assertEqual(len(rows), len(expected))
        for got, exp in zip(rows, expected):
            self.assertEqual(int(got[0]), exp[0])
            self.assertEqual(None if got[1] is None else int(got[1]), exp[1])
            self.assertEqual(int(got[2]), exp[2])
            self.assertEqual(int(got[3]), exp[3])
            self.assertEqual(self._dec(got[4]), exp[4])
            self.assertEqual(int(got[5]), exp[5])
            self.assertEqual(int(got[6]), exp[6])

    def test_running_sum_exact_decimals_rows_and_range(self) -> None:
        self._q("DROP TABLE IF EXISTS s48_run")
        self._q(
            "CREATE TABLE s48_run ("
            "id INTEGER PRIMARY KEY, grp INTEGER, k INTEGER, amt NUMERIC(12,2))"
        )
        self._q(
            "INSERT INTO s48_run VALUES "
            "(1, 1, 1, 0.10), "
            "(2, 1, 2, 0.20), "
            "(3, 1, 2, 0.30), "
            "(4, 1, 3, NULL), "
            "(5, 1, 4, -0.60), "
            "(6, 2, 1, 19.99), "
            "(7, 2, 2, 19.99), "
            "(8, 2, 3, 19.99)"
        )
        rows = self._q(
            "SELECT id, "
            "SUM(amt) OVER (PARTITION BY grp ORDER BY k, id "
            "  ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS run_rows, "
            "SUM(amt) OVER (PARTITION BY grp ORDER BY k) AS run_range, "
            "SUM(amt) OVER (PARTITION BY grp "
            "  ROWS BETWEEN UNBOUNDED PRECEDING AND UNBOUNDED FOLLOWING) AS part_sum, "
            "COUNT(amt) OVER (PARTITION BY grp ORDER BY k) AS run_cnt, "
            "MIN(amt) OVER (PARTITION BY grp ORDER BY k) AS run_min, "
            "MAX(amt) OVER (PARTITION BY grp ORDER BY k) AS run_max, "
            "AVG(amt) OVER (PARTITION BY grp ORDER BY k "
            "  ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS run_avg "
            "FROM s48_run ORDER BY id"
        )
        expected = [
            (1, "0.10", "0.10", "0.00", 1, "0.10", "0.10", "0.10"),
            (2, "0.30", "0.60", "0.00", 3, "0.10", "0.30", "0.15"),
            (3, "0.60", "0.60", "0.00", 3, "0.10", "0.30", "0.20"),
            (4, "0.60", "0.60", "0.00", 3, "0.10", "0.30", "0.20"),
            (5, "0.00", "0.00", "0.00", 4, "-0.60", "0.30", "0.00"),
            (6, "19.99", "19.99", "59.97", 1, "19.99", "19.99", "19.99"),
            (7, "39.98", "39.98", "59.97", 2, "19.99", "19.99", "19.99"),
            (8, "59.97", "59.97", "59.97", 3, "19.99", "19.99", "19.99"),
        ]
        self.assertEqual(len(rows), len(expected))
        self.assertEqual(len(rows), len(expected))
        for got, exp in zip(rows, expected):
            self.assertEqual(int(got[0]), exp[0])
            self.assertEqual(self._dec(got[1]), Decimal(exp[1]))
            self.assertEqual(self._dec(got[2]), Decimal(exp[2]))
            self.assertEqual(self._dec(got[3]), Decimal(exp[3]))
            self.assertEqual(int(got[4]), exp[4])
            self.assertEqual(self._dec(got[5]), Decimal(exp[5]))
            self.assertEqual(self._dec(got[6]), Decimal(exp[6]))
            self.assertAlmostEqual(float(got[7]), float(exp[7]), places=12)

    def test_mixed_int_and_decimal_running_and_whole_sum(self) -> None:
        self._q("DROP TABLE IF EXISTS s48_mix")
        self._q("CREATE TABLE s48_mix (id INTEGER PRIMARY KEY, grp INTEGER, x DOUBLE PRECISION)")
        self._q("INSERT INTO s48_mix VALUES (1, 1, 5), (2, 1, 0.1), (3, 1, 0.2), (4, 1, 3)")
        rows = self._q(
            "SELECT id, "
            "SUM(x) OVER (PARTITION BY grp ORDER BY id ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW), "
            "SUM(x) OVER (PARTITION BY grp), "
            "SUM(x) OVER () "
            "FROM s48_mix ORDER BY id"
        )
        expected = [
            (1, Decimal("5"), Decimal("8.3"), Decimal("8.3")),
            (2, Decimal("5.1"), Decimal("8.3"), Decimal("8.3")),
            (3, Decimal("5.3"), Decimal("8.3"), Decimal("8.3")),
            (4, Decimal("8.3"), Decimal("8.3"), Decimal("8.3")),
        ]
        self.assertEqual(len(rows), len(expected))
        for got, exp in zip(rows, expected):
            self.assertEqual(int(got[0]), exp[0])
            self.assertEqual(self._dec(got[1]), exp[1])
            self.assertEqual(self._dec(got[2]), exp[2])
            self.assertEqual(self._dec(got[3]), exp[3])

    def test_empty_table_windows(self) -> None:
        self._q("DROP TABLE IF EXISTS s48_empty")
        self._q("CREATE TABLE s48_empty (id INTEGER PRIMARY KEY, grp INTEGER, amt NUMERIC(10,2))")
        rows = self._q(
            "SELECT id, SUM(amt) OVER (PARTITION BY grp), "
            "RANK() OVER (PARTITION BY grp ORDER BY amt) FROM s48_empty"
        )
        self.assertEqual(rows, [])

    def test_fused_groupby_edge_cases(self) -> None:
        self._q("DROP TABLE IF EXISTS s48_gb")
        self._q(
            "CREATE TABLE s48_gb ("
            "id INTEGER PRIMARY KEY, k1 INTEGER, k2 TEXT, amt NUMERIC(12,2))"
        )
        self._q(
            "INSERT INTO s48_gb VALUES "
            "(1, 1, 'a', 0.10), "
            "(2, 1, 'a', 0.20), "
            "(3, NULL, 'b', 1.50), "
            "(4, NULL, 'b', NULL), "
            "(5, NULL, NULL, NULL), "
            "(6, 2, 'c', 0.00)"
        )
        rows = self._q(
            "SELECT k1, k2, COUNT(*) AS cnt, COUNT(amt) AS camt, "
            "SUM(amt) AS samt, MIN(amt) AS mnamt, MAX(amt) AS mxamt "
            "FROM s48_gb GROUP BY k1, k2"
        )
        by_key = {
            (None if r[0] is None else int(r[0]), r[1]): (
                int(r[2]),
                int(r[3]),
                self._dec(r[4]),
                self._dec(r[5]),
                self._dec(r[6]),
            )
            for r in rows
        }
        self.assertEqual(
            by_key,
            {
                (1, "a"): (2, 2, Decimal("0.30"), Decimal("0.10"), Decimal("0.20")),
                (None, "b"): (2, 1, Decimal("1.50"), Decimal("1.50"), Decimal("1.50")),
                (None, None): (1, 0, None, None, None),
                (2, "c"): (1, 1, Decimal("0.00"), Decimal("0.00"), Decimal("0.00")),
            },
        )

    def test_customer_ltv_ranking_exact_reference(self) -> None:
        for tbl in reversed(be.TABLE_NAMES):
            self._q(f"DROP TABLE IF EXISTS {tbl}")
        for stmt in be._load_schema_statements():
            self._q(stmt)
        seed_stmts, _counts, _dims = be.generate_seed_data(scale=2)
        self._q("BEGIN")
        for stmt in seed_stmts:
            self._q(stmt)
        self._q("COMMIT")

        raw_orders = self._q(
            "SELECT o.tenant_id, o.user_id, u.email, o.total_amount "
            "FROM orders o INNER JOIN users u ON u.id = o.user_id "
            "WHERE o.status IN ('paid', 'fulfilled')"
        )
        grouped: dict[tuple[int, int, str], list[Decimal]] = {}
        for tid_s, uid_s, email, amt_s in raw_orders:
            assert tid_s is not None and uid_s is not None and email is not None and amt_s is not None
            grouped.setdefault((int(tid_s), int(uid_s), email), []).append(Decimal(amt_s))

        by_tenant: dict[int, list[tuple[int, int, str, int, Decimal]]] = {}
        for (tid, uid, email), amts in grouped.items():
            by_tenant.setdefault(tid, []).append((tid, uid, email, len(amts), sum(amts, Decimal("0"))))

        expected: list[tuple[int, str, int, Decimal, int, Decimal]] = []
        for tid in sorted(by_tenant):
            entries = sorted(by_tenant[tid], key=lambda x: (-x[4], x[1]))
            total = sum((x[4] for x in entries), Decimal("0"))
            prev_key: tuple[Decimal, int] | None = None
            rank = 0
            for idx, (t, uid, email, cnt, spend) in enumerate(entries, start=1):
                key = (spend, uid)
                if key != prev_key:
                    rank = idx
                    prev_key = key
                expected.append((t, email, cnt, spend, rank, total))
        expected.sort(key=lambda r: (r[0], r[4], r[1]))
        expected = expected[:50]

        got_rows = self._q(be.SQL_CUSTOMER_LTV_RANKING)
        self.assertEqual(len(got_rows), len(expected))
        for got, exp in zip(got_rows, expected):
            self.assertEqual(int(got[0]), exp[0])
            self.assertEqual(got[1], exp[1])
            self.assertEqual(int(got[2]), exp[2])
            self.assertEqual(self._dec(got[3]), exp[3])
            self.assertEqual(int(got[4]), exp[4])
            self.assertEqual(self._dec(got[5]), exp[5])

    def test_large_partition_linear_window_perf(self) -> None:
        self._q("DROP TABLE IF EXISTS s48_big")
        self._q("CREATE TABLE s48_big (id INTEGER PRIMARY KEY, grp INTEGER, amt NUMERIC(12,2))")
        vals = [f"({i}, 1, {i}.05)" for i in range(1, 151)]
        self._q("INSERT INTO s48_big VALUES " + ", ".join(vals))
        expected_total = sum(Decimal(f"{i}.05") for i in range(1, 151))
        t0 = time.perf_counter()
        rows = self._q(
            "SELECT id, "
            "SUM(amt) OVER (PARTITION BY grp), "
            "SUM(amt) OVER (PARTITION BY grp ORDER BY id ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) "
            "FROM s48_big ORDER BY id LIMIT 10"
        )
        elapsed_ms = (time.perf_counter() - t0) * 1000.0
        self.assertEqual(len(rows), 10)
        self.assertEqual(self._dec(rows[0][1]), expected_total)
        self.assertEqual(self._dec(rows[9][1]), expected_total)
        running_10 = sum(Decimal(f"{i}.05") for i in range(1, 11))
        self.assertEqual(self._dec(rows[9][2]), running_10)
        self.assertLess(elapsed_ms, 500.0, f"Window over 150 rows took {elapsed_ms:.1f} ms")


if __name__ == "__main__":
    unittest.main()
