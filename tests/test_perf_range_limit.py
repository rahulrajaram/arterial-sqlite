#!/usr/bin/env python3
"""Unit tests for range-scan + ORDER BY + LIMIT fast path in src/exec/select.lisp."""

from __future__ import annotations

import os
import pathlib
import shutil
import sys
import tempfile
import unittest

REPO_ROOT = pathlib.Path(__file__).resolve().parent.parent
DEFAULT_ARTERIAL = os.environ.get("ARTERIAL_BIN") or shutil.which("arterial") or ""

sys.path.insert(0, str(REPO_ROOT / "tests"))
import bench_m5  # noqa: E402


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL) and pathlib.Path(DEFAULT_ARTERIAL).is_file(),
    "arterial binary unavailable",
)
class TestRangeLimitFastPath(unittest.TestCase):
    SCHEMA_AND_DATA = (
        "CREATE TABLE t (id INTEGER PRIMARY KEY, k INTEGER, tie INTEGER, v INTEGER)",
        "CREATE INDEX idx_t_k ON t (k)",
        (
            "INSERT INTO t VALUES "
            "(10, 5, 2, 100), (2, 5, 1, 101), (8, 5, NULL, 102), (4, 5, 3, 103), "
            "(1, 3, 9, 104), (3, 3, 1, 105), (5, 7, 4, 106), (7, 7, 2, 107), "
            "(9, 7, NULL, 108), (11, NULL, 1, 109), (12, NULL, 2, 110), "
            "(6, 10, 0, 111), (13, 1, 5, 112), (14, 1, 5, 113)"
        ),
    )

    def _with_client(self, dialect: str, fn) -> None:
        with tempfile.TemporaryDirectory() as td:
            db_path = os.path.join(td, "test.asql")
            proc, port = bench_m5._start_arterial_server(
                DEFAULT_ARTERIAL, str(REPO_ROOT), db_path, workers=1, dialect=dialect
            )
            client = None
            try:
                client = bench_m5.PgPreparedClient("127.0.0.1", port)
                for stmt in self.SCHEMA_AND_DATA:
                    client.simple_query(stmt)
                fn(client)
            finally:
                if client is not None:
                    client.close()
                bench_m5._stop_server(proc)

    def test_boundaries_and_directions_both_dialects(self) -> None:
        wheres = [
            "k >= 5",
            "k > 5",
            "k <= 5",
            "k < 5",
            "5 <= k",
            "5 < k",
            "5 >= k",
            "5 > k",
            "k >= 999",
            "k < -999",
            "k >= NULL",
        ]
        orders = [
            "k ASC, id ASC",
            "k ASC, id DESC",
            "k DESC, id ASC",
            "k DESC, id DESC",
            "k ASC",
            "k DESC",
        ]
        limits = ["0", "1", "3", "5", "100"]

        for dialect in ("sqlite", "pg"):
            def check(client: bench_m5.PgPreparedClient, d: str = dialect) -> None:
                for w in wheres:
                    for o in orders:
                        for lim in limits:
                            fast_sql = f"SELECT id, v FROM t WHERE {w} ORDER BY {o} LIMIT {lim}"
                            slow_sql = f"SELECT id, v FROM t WHERE {w} AND 1 = 1 ORDER BY {o} LIMIT {lim}"
                            self.assertEqual(
                                client.simple_query(fast_sql),
                                client.simple_query(slow_sql),
                                f"dialect={d} where={w!r} order={o!r} limit={lim!r}",
                            )
            self._with_client(dialect, check)

    def test_null_tie_breaker_ordering_both_dialects(self) -> None:
        orders = [
            "k ASC, tie ASC",
            "k ASC, tie DESC",
            "k ASC, tie ASC NULLS FIRST",
            "k ASC, tie ASC NULLS LAST",
            "k ASC, tie DESC NULLS FIRST",
            "k ASC, tie DESC NULLS LAST",
            "k DESC, tie ASC",
            "k DESC, tie DESC",
            "k DESC, tie ASC NULLS LAST",
            "k DESC, tie DESC NULLS FIRST",
        ]
        for dialect in ("sqlite", "pg"):
            def check(client: bench_m5.PgPreparedClient, d: str = dialect) -> None:
                for w in ("k >= 3", "k <= 7"):
                    for o in orders:
                        fast_sql = f"SELECT id, v FROM t WHERE {w} ORDER BY {o} LIMIT 6"
                        slow_sql = f"SELECT id, v FROM t WHERE {w} AND 1 = 1 ORDER BY {o} LIMIT 6"
                        self.assertEqual(
                            client.simple_query(fast_sql),
                            client.simple_query(slow_sql),
                            f"dialect={d} where={w!r} order={o!r}",
                        )
            self._with_client(dialect, check)

    def test_output_alias_shadowing_bails_correctly(self) -> None:
        for dialect in ("sqlite", "pg"):
            def check(client: bench_m5.PgPreparedClient) -> None:
                fast_sql = "SELECT v AS k, id FROM t WHERE k >= 3 ORDER BY k ASC LIMIT 5"
                slow_sql = "SELECT v AS k, id FROM t WHERE k >= 3 AND 1 = 1 ORDER BY k ASC LIMIT 5"
                self.assertEqual(client.simple_query(fast_sql), client.simple_query(slow_sql))
            self._with_client(dialect, check)

    def test_prepared_cache_and_dml_invalidation(self) -> None:
        with tempfile.TemporaryDirectory() as td:
            db_path = os.path.join(td, "test.asql")
            proc, port = bench_m5._start_arterial_server(
                DEFAULT_ARTERIAL, str(REPO_ROOT), db_path, workers=1, dialect="pg"
            )
            client = None
            try:
                client = bench_m5.PgPreparedClient("127.0.0.1", port)
                client.simple_query(
                    "CREATE TABLE bench_a (id INTEGER PRIMARY KEY, k INTEGER, v INTEGER)"
                )
                client.simple_query("CREATE INDEX idx_bench_a_k ON bench_a (k)")
                client.prepare(
                    "p_ins", "INSERT INTO bench_a (id, k, v) VALUES ($1, $2, $3)"
                )
                client.prepare(
                    "p_rng",
                    "SELECT id, v FROM bench_a WHERE k >= $1 ORDER BY k ASC, id ASC LIMIT 5",
                )
                client.prepare(
                    "p_rng_slow",
                    "SELECT id, v FROM bench_a WHERE k >= $1 AND 1 = 1 ORDER BY k ASC, id ASC LIMIT 5",
                )
                client.prepare(
                    "p_rng_lim",
                    "SELECT id, v FROM bench_a WHERE k >= $1 ORDER BY k ASC, id ASC LIMIT $2",
                )
                client.prepare(
                    "p_rng_lim_slow",
                    "SELECT id, v FROM bench_a WHERE k >= $1 AND 1 = 1 ORDER BY k ASC, id ASC LIMIT $2",
                )

                client.simple_query("BEGIN")
                for i in range(1, 51):
                    client.exec_prepared("p_ins", (i, i % 7, i * 10))
                client.simple_query("COMMIT")

                # Repeated calls exercise the prepared cache hit path.
                for k in (0, 2, 5, 6, 7, 100):
                    self.assertEqual(
                        client.exec_prepared("p_rng", (k,)),
                        client.exec_prepared("p_rng_slow", (k,)),
                    )
                for lim in (0, 1, 3, 20):
                    self.assertEqual(
                        client.exec_prepared("p_rng_lim", (2, lim)),
                        client.exec_prepared("p_rng_lim_slow", (2, lim)),
                    )

                # Mutate table (INSERT, UPDATE, DELETE) and verify cache invalidates cleanly.
                client.exec_prepared("p_ins", (999, 2, 9990))
                client.simple_query("UPDATE bench_a SET k = 2 WHERE id = 1")
                client.simple_query("DELETE FROM bench_a WHERE id = 2")
                for k in (0, 2, 6):
                    self.assertEqual(
                        client.exec_prepared("p_rng", (k,)),
                        client.exec_prepared("p_rng_slow", (k,)),
                    )
            finally:
                if client is not None:
                    client.close()
                bench_m5._stop_server(proc)


if __name__ == "__main__":
    unittest.main()
