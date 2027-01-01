#!/usr/bin/env python3
"""Slice S40: incremental append + unindexed in-place UPDATE fast path tests."""
import os
import shutil
import tempfile
import unittest

from tests.test_perf_delete import _decode_rows, _err_sqlstate, _start_server, _stop_server
from tests.test_pgwire_wave2 import _PgConn, _parse_messages


class PerfIncrAppendTest(unittest.TestCase):
    def setUp(self):
        self.repo = os.path.dirname(os.path.dirname(os.path.abspath(__file__)))
        self.tmpdir = tempfile.mkdtemp(prefix="asql_s40_")
        self.db_path = os.path.join(self.tmpdir, "test.db")

    def tearDown(self):
        shutil.rmtree(self.tmpdir, ignore_errors=True)

    def _exec(self, conn, sql):
        _, rows, err = _parse_messages(conn.simple_query(sql))
        self.assertIsNone(err, f"SQL error {_err_sqlstate(err)} for {sql}: {err}")
        return _decode_rows(rows)

    def _setup_schema(self, conn):
        self._exec(conn, "CREATE TABLE products (id INTEGER PRIMARY KEY, tenant_id INTEGER NOT NULL, category TEXT NOT NULL, stock_qty INTEGER NOT NULL)")
        self._exec(conn, "CREATE INDEX idx_products_tc ON products (tenant_id, category)")
        self._exec(conn, "CREATE TABLE orders (id INTEGER PRIMARY KEY, tenant_id INTEGER NOT NULL, user_id INTEGER NOT NULL, status TEXT NOT NULL, total INTEGER NOT NULL, notes TEXT)")
        self._exec(conn, "CREATE INDEX idx_orders_ts ON orders (tenant_id, status)")
        self._exec(conn, "CREATE INDEX idx_orders_user ON orders (user_id)")
        self._exec(conn, "CREATE TABLE order_items (id INTEGER PRIMARY KEY, order_id INTEGER NOT NULL, product_id INTEGER NOT NULL, qty INTEGER NOT NULL)")
        self._exec(conn, "CREATE INDEX idx_oi_op ON order_items (order_id, product_id)")

    def test_multitable_tx_insert_update_reopen(self):
        """Multi-table BEGIN + INSERT (indexed) + INSERT (indexed) + UPDATE (unindexed) + COMMIT persists across reopen."""
        proc, port = _start_server(self.repo, self.db_path)
        try:
            conn = _PgConn("127.0.0.1", port)
            try:
                self._setup_schema(conn)
                self._exec(conn, "BEGIN")
                for pid in range(1, 21):
                    self._exec(conn, f"INSERT INTO products VALUES ({pid}, {(pid % 4) + 1}, 'cat_{pid % 3}', 100)")
                for oid in range(1, 21):
                    self._exec(conn, f"INSERT INTO orders VALUES ({oid}, {(oid % 4) + 1}, {(oid % 5) + 1}, 'paid', {oid * 10}, 'init')")
                for iid in range(1, 21):
                    self._exec(conn, f"INSERT INTO order_items VALUES ({iid}, {iid}, {iid}, 1)")
                self._exec(conn, "COMMIT")

                # 1. Exact PK UPDATE + 2 indexed INSERTs
                self._exec(conn, "BEGIN")
                self._exec(conn, "INSERT INTO orders VALUES (101, 2, 3, 'pending', 555, 'order101')")
                self._exec(conn, "INSERT INTO order_items VALUES (101, 101, 5, 2), (102, 101, 6, 3)")
                self._exec(conn, "UPDATE products SET stock_qty = stock_qty - 2 WHERE id = 5")
                self._exec(conn, "COMMIT")

                # 2. Spine-replacing UPDATE ... WHERE id IN (...) + 2 indexed INSERTs (matches bench_ecommerce.py)
                self._exec(conn, "BEGIN")
                self._exec(conn, "INSERT INTO orders VALUES (102, 2, 4, 'pending', 777, 'order102')")
                self._exec(conn, "INSERT INTO order_items VALUES (103, 102, 7, 1), (104, 102, 8, 4)")
                self._exec(conn, "UPDATE products SET stock_qty = stock_qty - 1 WHERE id IN (7, 8)")
                self._exec(conn, "COMMIT")

                # 3. Verify live state
                self.assertEqual(self._exec(conn, "SELECT COUNT(*) FROM orders"), [["22"]])
                self.assertEqual(self._exec(conn, "SELECT COUNT(*) FROM order_items"), [["24"]])
                self.assertEqual(self._exec(conn, "SELECT id, stock_qty FROM products WHERE id IN (5, 7, 8) ORDER BY id"),
                                 [["5", "98"], ["7", "99"], ["8", "99"]])
            finally:
                conn.close()
        finally:
            _stop_server(proc)

        # Reopen and verify full durability + secondary index lookups + ORDER BY
        proc, port = _start_server(self.repo, self.db_path)
        try:
            conn = _PgConn("127.0.0.1", port)
            try:
                self.assertEqual(self._exec(conn, "SELECT COUNT(*) FROM orders"), [["22"]])
                self.assertEqual(self._exec(conn, "SELECT COUNT(*) FROM order_items"), [["24"]])
                self.assertEqual(
                    self._exec(conn, "SELECT id, status, total, notes FROM orders WHERE tenant_id = 2 AND status = 'pending' ORDER BY id"),
                    [["101", "pending", "555", "order101"], ["102", "pending", "777", "order102"]],
                )
                self.assertEqual(
                    self._exec(conn, "SELECT id, total FROM orders WHERE user_id = 3 ORDER BY id DESC LIMIT 1"),
                    [["101", "555"]],
                )
                self.assertEqual(
                    self._exec(conn, "SELECT id, product_id, qty FROM order_items WHERE order_id = 102 ORDER BY product_id"),
                    [["103", "7", "1"], ["104", "8", "4"]],
                )
                self.assertEqual(
                    self._exec(conn, "SELECT id, stock_qty FROM products WHERE id IN (5, 7, 8) ORDER BY id"),
                    [["5", "98"], ["7", "99"], ["8", "99"]],
                )
            finally:
                conn.close()
        finally:
            _stop_server(proc)

    def test_heap_tail_growth_and_btree_splits_reopen(self):
        """Many incremental appends that allocate new heap tail pages and split B+tree leaves persist cleanly."""
        proc, port = _start_server(self.repo, self.db_path)
        try:
            conn = _PgConn("127.0.0.1", port)
            try:
                self._exec(conn, "CREATE TABLE big_orders (id INTEGER PRIMARY KEY, tenant_id INTEGER NOT NULL, tag TEXT NOT NULL, payload TEXT NOT NULL)")
                self._exec(conn, "CREATE INDEX idx_big_tenant_tag ON big_orders (tenant_id, tag)")
                self._exec(conn, "CREATE INDEX idx_big_id ON big_orders (id)")
                self._exec(conn, "INSERT INTO big_orders VALUES (1, 1, 't0', 'seed-payload-0000000000000000000000000000')")

                # Insert 300 rows across many separate commits with ~120B payloads (> 9 heap pages + B+tree splits)
                pad = "X" * 96
                for batch in range(30):
                    self._exec(conn, "BEGIN")
                    for j in range(10):
                        rid = 2 + batch * 10 + j
                        tid = (rid % 7) + 1
                        tag = f"tag-{rid % 19:02d}"
                        self._exec(conn, f"INSERT INTO big_orders VALUES ({rid}, {tid}, '{tag}', '{rid:04d}-{pad}')")
                    self._exec(conn, "COMMIT")
                self.assertEqual(self._exec(conn, "SELECT COUNT(*) FROM big_orders"), [["301"]])
            finally:
                conn.close()
        finally:
            _stop_server(proc)

        proc, port = _start_server(self.repo, self.db_path)
        try:
            conn = _PgConn("127.0.0.1", port)
            try:
                self.assertEqual(self._exec(conn, "SELECT COUNT(*) FROM big_orders"), [["301"]])
                self.assertEqual(self._exec(conn, "SELECT MIN(id), MAX(id) FROM big_orders"), [["1", "301"]])
                # Check secondary index lookup across split leaves
                rows_t3 = self._exec(conn, "SELECT id, tag FROM big_orders WHERE tenant_id = 3 AND tag = 'tag-02' ORDER BY id")
                expected_t3 = [[str(rid), f"tag-{rid % 19:02d}"] for rid in range(2, 302) if (rid % 7) + 1 == 3 and rid % 19 == 2]
                self.assertEqual(rows_t3, expected_t3)
                # Check descending ORDER BY across all rows
                top3 = self._exec(conn, "SELECT id FROM big_orders ORDER BY id DESC LIMIT 3")
                self.assertEqual(top3, [["301"], ["300"], ["299"]])
            finally:
                conn.close()
        finally:
            _stop_server(proc)

    def test_same_table_update_and_insert_and_fallback(self):
        """Same-table UPDATE + INSERT, slot-growing UPDATE, indexed UPDATE, and DELETE+INSERT fallback all persist accurately."""
        proc, port = _start_server(self.repo, self.db_path)
        try:
            conn = _PgConn("127.0.0.1", port)
            try:
                self._setup_schema(conn)
                self._exec(conn, "BEGIN")
                self._exec(conn, "INSERT INTO orders VALUES (1, 1, 10, 'pending', 100, 'a')")
                self._exec(conn, "INSERT INTO orders VALUES (2, 1, 10, 'pending', 200, 'bb')")
                self._exec(conn, "INSERT INTO orders VALUES (3, 2, 20, 'paid', 300, 'ccc')")
                self._exec(conn, "COMMIT")

                # Same-table unindexed update + insert in one tx
                self._exec(conn, "BEGIN")
                self._exec(conn, "UPDATE orders SET notes = 'x' WHERE id = 1")
                self._exec(conn, "INSERT INTO orders VALUES (4, 2, 20, 'paid', 400, 'dddd')")
                self._exec(conn, "COMMIT")

                # Slot-growing update + insert in one tx (must fall back safely)
                self._exec(conn, "BEGIN")
                self._exec(conn, "UPDATE orders SET notes = 'much-longer-note-than-before' WHERE id = 1")
                self._exec(conn, "INSERT INTO orders VALUES (5, 3, 30, 'pending', 500, 'e')")
                self._exec(conn, "COMMIT")

                # Indexed column update + insert in one tx (must fall back safely)
                self._exec(conn, "BEGIN")
                self._exec(conn, "UPDATE orders SET status = 'fulfilled' WHERE id = 2")
                self._exec(conn, "INSERT INTO orders VALUES (6, 3, 30, 'pending', 600, 'f')")
                self._exec(conn, "COMMIT")

                # Mixed DELETE + INSERT in one tx (must fall back safely)
                self._exec(conn, "BEGIN")
                self._exec(conn, "DELETE FROM orders WHERE id = 3")
                self._exec(conn, "INSERT INTO orders VALUES (7, 2, 20, 'paid', 700, 'g')")
                self._exec(conn, "COMMIT")
            finally:
                conn.close()
        finally:
            _stop_server(proc)

        proc, port = _start_server(self.repo, self.db_path)
        try:
            conn = _PgConn("127.0.0.1", port)
            try:
                rows = self._exec(conn, "SELECT id, tenant_id, status, total, notes FROM orders ORDER BY id")
                self.assertEqual(rows, [
                    ["1", "1", "pending", "100", "much-longer-note-than-before"],
                    ["2", "1", "fulfilled", "200", "bb"],
                    ["4", "2", "paid", "400", "dddd"],
                    ["5", "3", "pending", "500", "e"],
                    ["6", "3", "pending", "600", "f"],
                    ["7", "2", "paid", "700", "g"],
                ])
                # Verify secondary index reflects updated status and deleted row
                self.assertEqual(
                    self._exec(conn, "SELECT id FROM orders WHERE tenant_id = 1 AND status = 'fulfilled' ORDER BY id"),
                    [["2"]],
                )
                self.assertEqual(
                    self._exec(conn, "SELECT id FROM orders WHERE tenant_id = 2 AND status = 'paid' ORDER BY id"),
                    [["4"], ["7"]],
                )
            finally:
                conn.close()
        finally:
            _stop_server(proc)


if __name__ == "__main__":
    unittest.main()
