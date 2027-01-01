#!/usr/bin/env python3
"""Live differential complex-workload harness comparing arterial-sql vs PostgreSQL 17.12.

Covers 12 multi-feature composite scenarios combining 4-8 interacting PG features
each over TCP loopback pgwire v3:
  1. Multi-CTE WITH RECURSIVE + LIMIT + ORDER BY + window RANK/LAG/FILTER + RANGE
  2. LATERAL + generate_series + GROUP BY + HAVING + DISTINCT ON + correlated scalar subquery
  3. jsonb end-to-end pipeline (agg, navigation, containment/jsonpath, mutate, populate, errors)
  4. Array end-to-end pipeline (multi-D, custom bounds, slice, trim/pos/remove, unnest, errors)
  5. Data-modifying CTEs + ON CONFLICT DO UPDATE + UPDATE FROM + DELETE USING + subscript UPDATE + TRUNCATE + REPLACE VIEW
  6. Schema migrations & constraints (ALTER ADD CONSTRAINT, RENAME SERIAL, DROP COLUMN/TABLE, MATCH FULL, FK cascades)
  7. Transaction/savepoint chaos (BEGIN, SAVEPOINT, 25P02, ROLLBACK TO, TEMP shadow, SERIAL non-tx, concurrent isolation)
  8. Temporal/numeric/regex stress (INTERVAL, TIME(3) TZ, pg_input_is_valid, regexp 255 cap, numeric, float8 math/Ryu)
  9. Joins, USING & set-ops (multi-way outer/CROSS joins, USING SELECT * order, coerced USING+GROUP BY, setops ALL/parens, 3VL EXISTS/NOT IN)
 10. JSON/TZ/text matrix (SET LOCAL TIME ZONE, timestamptz/to_json/to_jsonb/row_to_json, json(b)_each, json(b)_array_elements, jsonb_object_agg, array_to_json 22P02, json_extract_path 42883, to_json text)
 11. Window temporal frames & aggregates (time/timetz/interval +-infinity/date/timestamp/timestamptz RANGE, GROUPS, EXCLUDE TIES/GROUP/CURRENT ROW, FILTER, floor/ceil VAR_SAMP/STDDEV_POP)
 12. DDL, views, TEMP & SERIAL chaos (CREATE OR REPLACE [TEMP] VIEW, RENAME unused/used SERIAL + TRUNCATE RESTART + ROLLBACK, TEMP/perm view in isolated TX 0A000, DROP CASCADE/RESTRICT, 2-session DROP+ADD + SERIAL, pg_temp.t)

Modes:
  python3 tests/test_pg_complex_workloads.py --report [--json-out PATH]
      Prints scenario pass/fail breakdown and root-cause failure cluster report; exits 0.
  python3 -m unittest tests.test_pg_complex_workloads
      Runs all 12 scenarios against live PG 17.12 and arterial-sql, asserting zero crashes
      and zero regressions on the known-passing subset while tracking known XFAIL gaps.
"""
from __future__ import annotations

import argparse
from collections import Counter, defaultdict
from dataclasses import dataclass, field
import json
import os
import pathlib
import re
import shutil
import socket
import subprocess
import sys
import tempfile
import time
import unittest
from typing import Any

_SCRIPT_DIR = os.path.dirname(os.path.abspath(__file__))
_REPO_ROOT = os.path.dirname(_SCRIPT_DIR)
if _SCRIPT_DIR not in sys.path:
    sys.path.insert(0, _SCRIPT_DIR)

from pg_oracle import (  # noqa: E402
    PG_DEFAULT_DB,
    PG_DEFAULT_HOST,
    PG_DEFAULT_USER,
    PgWireClient,
    _start_arterial_server,
)
from pg_regress_diff import (  # noqa: E402
    ART_ERROR_PG_OK,
    ART_RUNTIME_ERR,
    CRASH,
    MATCH,
    PG_ERROR_ART_OK,
    SILENT_DIVERGENCE,
    SQLSTATE_DIFF,
    SYNTAX_42601,
    UNSUPPORTED_0A000,
    EphemeralPostgres,
    _compact_res,
    _start_stderr_drainer,
    _stderr_tail,
    _stop_proc,
    classify_result,
    run_query_safe,
)

TX_STATUS_DIFF = "TX_STATUS_DIFF"

DEFAULT_ARTERIAL = (
    os.environ.get("ARTERIAL_BIN")
    or shutil.which("arterial")
    or "/fast/tmp/arterial-c56/arterial"
)
DEFAULT_PG_BIN = os.environ.get("PG_BIN") or (
    os.path.dirname(os.path.realpath(shutil.which("initdb")))
    if shutil.which("initdb")
    else "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin"
)
DEFAULT_PG_LIB = os.environ.get(
    "PG_LIB",
    "/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu",
)


@dataclass(frozen=True)
class Step:
    step_id: str
    sql: str
    session: str = "main"
    multiset: bool = False
    check_tx_status: bool = True
    note: str = ""


@dataclass(frozen=True)
class Scenario:
    scenario_id: str
    title: str
    steps: tuple[Step, ...]


SCENARIOS: tuple[Scenario, ...] = (
    Scenario(
        scenario_id="S1_recursive_cte_windows",
        title="Multi-CTE WITH RECURSIVE + LIMIT + ORDER BY + RANK/LAG/FILTER + SUM RANGE",
        steps=(
            Step(
                "s1_01_create",
                "CREATE TABLE org_nodes (id INT PRIMARY KEY, parent_id INT, dept TEXT, salary NUMERIC(10,2), active BOOLEAN)",
            ),
            Step(
                "s1_02_seed",
                "INSERT INTO org_nodes VALUES "
                "(1, NULL, 'eng', 200.00, true), "
                "(2, 1, 'eng', 150.00, true), "
                "(3, 1, 'eng', 120.00, false), "
                "(4, 2, 'eng', 110.00, true), "
                "(5, 2, 'eng', 110.00, true), "
                "(6, NULL, 'sales', 180.00, true), "
                "(7, 6, 'sales', 140.00, true), "
                "(8, 7, 'sales', 95.00, false)",
            ),
            Step(
                "s1_03_multi_cte_recursive_rank_lag",
                "WITH RECURSIVE tree AS ("
                "  SELECT id, parent_id, dept, salary, active, 0 AS depth, CAST(id AS TEXT) AS path "
                "  FROM org_nodes WHERE parent_id IS NULL "
                "  UNION ALL "
                "  SELECT c.id, c.parent_id, c.dept, c.salary, c.active, p.depth + 1, p.path || '>' || c.id "
                "  FROM org_nodes c JOIN tree p ON c.parent_id = p.id WHERE p.depth < 4"
                "), ranked AS ("
                "  SELECT id, dept, depth, salary, active, "
                "    RANK() OVER (PARTITION BY dept ORDER BY salary DESC) AS rnk, "
                "    LAG(salary) OVER (PARTITION BY dept ORDER BY salary DESC, id) AS prev_sal "
                "  FROM tree WHERE active"
                ") "
                "SELECT id, dept, depth, rnk, prev_sal FROM ranked ORDER BY dept, rnk, id LIMIT 5",
            ),
            Step(
                "s1_04_window_range_and_filter",
                "SELECT id, dept, salary, "
                "SUM(salary) OVER (PARTITION BY dept ORDER BY salary RANGE BETWEEN 30 PRECEDING AND 30 FOLLOWING) AS band_sum, "
                "COUNT(*) FILTER (WHERE active) OVER (PARTITION BY dept) AS active_cnt "
                "FROM org_nodes ORDER BY dept, salary, id",
            ),
            Step(
                "s1_05_lazy_recursive_limit",
                "WITH RECURSIVE nums(n) AS (SELECT 1 UNION ALL SELECT n + 1 FROM nums) "
                "SELECT n FROM nums LIMIT 5",
            ),
            Step(
                "s1_06_agg_filter_plus_window",
                "WITH dept_stats AS ("
                "  SELECT dept, "
                "    COUNT(*) FILTER (WHERE active) AS active_n, "
                "    SUM(salary) FILTER (WHERE NOT active) AS inactive_sal, "
                "    MAX(salary) AS top_sal "
                "  FROM org_nodes GROUP BY dept"
                ") "
                "SELECT dept, active_n, inactive_sal, RANK() OVER (ORDER BY top_sal DESC) AS dept_rank "
                "FROM dept_stats ORDER BY dept",
            ),
        ),
    ),
    Scenario(
        scenario_id="S2_lateral_series_distinct",
        title="LATERAL + generate_series + GROUP BY + HAVING + DISTINCT ON + correlated subquery",
        steps=(
            Step(
                "s2_01_create",
                "CREATE TABLE buckets (id INT PRIMARY KEY, grp TEXT, start_n INT, step_n INT, weight INT)",
            ),
            Step(
                "s2_02_seed",
                "INSERT INTO buckets VALUES "
                "(1, 'A', 1, 2, 10), (2, 'A', 2, 3, 20), (3, 'B', 1, 1, 5), (4, 'B', 5, 2, 15)",
            ),
            Step(
                "s2_03_lateral_gs_having_corr",
                "SELECT b.grp, gs.v, COUNT(*) AS hits, SUM(b.weight) AS total_w, "
                "(SELECT MAX(b2.weight) FROM buckets b2 WHERE b2.grp = b.grp AND b2.start_n <= gs.v) AS max_elig_w "
                "FROM buckets b "
                "CROSS JOIN LATERAL generate_series(b.start_n, b.start_n + b.step_n) AS gs(v) "
                "GROUP BY b.grp, gs.v "
                "HAVING SUM(b.weight) >= 15 "
                "ORDER BY b.grp, gs.v",
            ),
            Step(
                "s2_04_distinct_on_lateral",
                "SELECT DISTINCT ON (b.grp) b.grp, b.id, x.val, "
                "(SELECT COUNT(*) FROM buckets b2 WHERE b2.grp = b.grp) AS grp_size "
                "FROM buckets b "
                "LEFT JOIN LATERAL ("
                "  SELECT gs.v * b.weight AS val FROM generate_series(1, 3) AS gs(v) ORDER BY gs.v DESC LIMIT 1"
                ") x ON true "
                "ORDER BY b.grp, x.val DESC, b.id",
            ),
            Step(
                "s2_05_gs_negative_step_having",
                "SELECT v % 2 AS parity, COUNT(*) AS cnt, SUM(v) AS s "
                "FROM generate_series(10, 1, -3) AS v "
                "GROUP BY v % 2 HAVING COUNT(*) >= 2 ORDER BY parity",
            ),
            Step(
                "s2_06_left_lateral_empty",
                "SELECT b.id, b.grp, s.v "
                "FROM buckets b "
                "LEFT JOIN LATERAL generate_series(b.start_n, b.start_n - 1) AS s(v) ON true "
                "ORDER BY b.id",
            ),
        ),
    ),
    Scenario(
        scenario_id="S3_jsonb_pipeline",
        title="jsonb pipeline (to_jsonb, aggs, nav, containment/jsonpath, populate, set/#-/strip, errors)",
        steps=(
            Step(
                "s3_01_create",
                "CREATE TABLE j_events (id INT PRIMARY KEY, user_id INT, kind TEXT, payload JSONB)",
            ),
            Step(
                "s3_02_create_rec",
                "CREATE TABLE j_profile_rec (name TEXT, tier INT, active BOOLEAN)",
            ),
            Step(
                "s3_03_seed",
                "INSERT INTO j_events VALUES "
                "(1, 10, 'login', '{\"meta\":{\"ip\":\"10.0.0.1\",\"tags\":[\"web\",\"mfa\"]},\"score\":15,\"note\":null}'), "
                "(2, 10, 'buy', '{\"meta\":{\"ip\":\"10.0.0.2\",\"tags\":[\"app\"]},\"score\":40,\"coupon\":\"SAVE10\"}'), "
                "(3, 20, 'login', '{\"meta\":{\"ip\":\"10.0.0.3\",\"tags\":[\"api\"]},\"score\":5,\"note\":\"ok\"}')",
            ),
            Step(
                "s3_04_aggs_strip",
                "SELECT user_id, "
                "jsonb_object_agg(kind, jsonb_strip_nulls(payload) ORDER BY id) AS by_kind, "
                "jsonb_agg(to_jsonb(id) ORDER BY id) AS ids "
                "FROM j_events GROUP BY user_id ORDER BY user_id",
            ),
            Step(
                "s3_05a_nav_contains_exists",
                "SELECT id, "
                "payload->'meta'->>'ip' AS ip, "
                "payload #> '{meta,tags,0}' AS first_tag, "
                "payload @> '{\"meta\":{\"tags\":[\"mfa\"]}}' AS has_mfa, "
                "payload ? 'coupon' AS has_coupon "
                "FROM j_events ORDER BY id",
            ),
            Step(
                "s3_05b_jsonpath_ops",
                "SELECT id, "
                "payload @? '$.score ? (@ > 10)' AS high_path, "
                "payload @@ '$.score > 10' AS high_match "
                "FROM j_events ORDER BY id",
            ),
            Step(
                "s3_06_set_delete_strip",
                "SELECT id, "
                "jsonb_strip_nulls(jsonb_set(payload #- '{meta,tags,0}', '{meta,verified}', 'true'::jsonb, true)) AS updated "
                "FROM j_events WHERE id = 1",
            ),
            Step(
                "s3_07_populate_record",
                "SELECT r.name, r.tier, r.active "
                "FROM jsonb_populate_record(NULL::j_profile_rec, '{\"name\":\"ada\",\"tier\":3,\"active\":true,\"extra\":99}'::jsonb) AS r",
            ),
            Step(
                "s3_08_bad_jsonb_22p02",
                "SELECT '{\"a\":}'::jsonb",
            ),
            Step(
                "s3_09_object_agg_null_key_22004",
                "SELECT jsonb_object_agg(k, v) FROM (VALUES (NULL::text, 1)) AS t(k, v)",
            ),
        ),
    ),
    Scenario(
        scenario_id="S4_array_pipeline",
        title="Array pipeline (multi-D, custom bounds, slice, trim/pos/remove, array_agg/unnest, 22P02/22003)",
        steps=(
            Step(
                "s4_01_create",
                "CREATE TABLE arr_items (id INT PRIMARY KEY, grp TEXT, vals INT[], matrix INT[][])",
            ),
            Step(
                "s4_02_seed_bounds_multid",
                "INSERT INTO arr_items VALUES "
                "(1, 'x', '[2:4]={10,20,30}'::int[], '{{1,2},{3,4}}'::int[][]), "
                "(2, 'x', '{20,40,20,50}', '{{5,6},{7,8}}'), "
                "(3, 'y', ARRAY[7,8,9,10], NULL)",
            ),
            Step(
                "s4_03a_subscript_and_funcs",
                "SELECT id, vals[2] AS idx2, "
                "trim_array(vals, 1) AS trimmed, "
                "array_position(vals, 20) AS pos20, "
                "array_remove(vals, 20) AS no20, "
                "matrix[2][1] AS m21 "
                "FROM arr_items ORDER BY id",
            ),
            Step(
                "s4_03b_array_slice",
                "SELECT id, vals[2:3] AS sliced FROM arr_items ORDER BY id",
            ),
            Step(
                "s4_04a_array_agg_filter",
                "SELECT grp, array_agg(id ORDER BY id DESC) FILTER (WHERE matrix IS NOT NULL) AS ids "
                "FROM arr_items GROUP BY grp ORDER BY grp",
            ),
            Step(
                "s4_04b_array_agg_lateral_unnest",
                "WITH agg AS ("
                "  SELECT grp, array_agg(id ORDER BY id DESC) FILTER (WHERE matrix IS NOT NULL) AS ids "
                "  FROM arr_items GROUP BY grp"
                ") "
                "SELECT a.grp, a.ids, u.val, u.ord "
                "FROM agg a LEFT JOIN LATERAL unnest(a.ids) WITH ORDINALITY AS u(val, ord) ON true "
                "ORDER BY a.grp, u.ord",
            ),
            Step(
                "s4_05_custom_bounds_slice_literal",
                "SELECT ('[2:4]={10,20,30}'::int[])[2:3] AS sl, array_lower('[2:4]={10,20,30}'::int[], 1) AS lb",
            ),
            Step(
                "s4_06_ragged_22p02",
                "SELECT '{{1,2},{3}}'::int[][]",
            ),
            Step(
                "s4_07_vector_casts_ok",
                "SELECT ARRAY[1, 2]::int2vector AS i2v, ARRAY[10, 20]::oidvector AS oidv",
            ),
            Step(
                "s4_08_int2vector_overflow_22003",
                "SELECT ARRAY[70000]::int2vector",
            ),
        ),
    ),
    Scenario(
        scenario_id="S5_dml_cte_views",
        title="Data-modifying CTEs + ON CONFLICT + UPDATE FROM + DELETE USING + subscript UPDATE + TRUNCATE + REPLACE VIEW",
        steps=(
            Step(
                "s5_01_create_inv",
                "CREATE TABLE inv (id INT PRIMARY KEY, sku TEXT UNIQUE, qty INT, meta JSONB)",
            ),
            Step(
                "s5_02_create_audit",
                "CREATE TABLE inv_audit (action TEXT, sku TEXT, delta INT)",
            ),
            Step(
                "s5_03_seed_inv",
                "INSERT INTO inv VALUES (1, 'A', 10, '{\"loc\":\"ny\",\"tags\":[\"x\"]}'), (2, 'B', 5, '{\"loc\":\"sf\",\"tags\":[\"y\"]}'), (4, 'D', 7, '{\"loc\":\"tx\"}')",
            ),
            Step(
                "s5_04_on_conflict_returning",
                "INSERT INTO inv VALUES (1, 'A', 4, '{}'), (3, 'C', 8, '{\"loc\":\"la\"}') "
                "ON CONFLICT (id) DO UPDATE SET qty = inv.qty + EXCLUDED.qty "
                "RETURNING id, sku, qty",
            ),
            Step(
                "s5_05_wcte_update_insert_returning",
                "WITH moved AS ("
                "  UPDATE inv SET qty = qty - 3 WHERE qty >= 8 RETURNING sku, -3 AS delta"
                ") "
                "INSERT INTO inv_audit (action, sku, delta) "
                "SELECT 'ship', sku, delta FROM moved RETURNING action, sku, delta",
            ),
            Step(
                "s5_06_update_from_subscript",
                "UPDATE inv SET qty = inv.qty + a.delta, meta['status'] = '\"adjusted\"'::jsonb "
                "FROM inv_audit a WHERE inv.sku = a.sku "
                "RETURNING inv.id, inv.qty, inv.meta",
            ),
            Step(
                "s5_06b_seed_audit_for_update_from",
                "INSERT INTO inv_audit (action, sku, delta) VALUES ('bonus', 'D', 1)",
            ),
            Step(
                "s5_06c_update_from_plain",
                "UPDATE inv SET qty = inv.qty + a.delta FROM inv_audit a "
                "WHERE inv.sku = a.sku AND a.action = 'bonus' RETURNING inv.id, inv.qty",
            ),
            Step(
                "s5_07a_delete_using_wcte",
                "WITH purged AS ("
                "  DELETE FROM inv USING inv_audit a WHERE inv.sku = a.sku AND inv.qty < 6 RETURNING inv.id, inv.sku"
                ") SELECT * FROM purged ORDER BY id",
            ),
            Step(
                "s5_07b_seed_audit_for_direct_delete",
                "INSERT INTO inv_audit (action, sku, delta) VALUES ('purge', 'B', 0)",
            ),
            Step(
                "s5_07c_delete_using_direct",
                "DELETE FROM inv USING inv_audit a WHERE inv.sku = a.sku AND inv.qty < 6 RETURNING inv.id, inv.sku",
            ),
            Step(
                "s5_08_create_view",
                "CREATE OR REPLACE VIEW v_inv AS SELECT id, sku, qty FROM inv WHERE qty > 0",
            ),
            Step(
                "s5_09_replace_view",
                "CREATE OR REPLACE VIEW v_inv AS SELECT id, sku, qty, qty * 2 AS dbl FROM inv",
            ),
            Step(
                "s5_10_select_view",
                "SELECT id, sku, dbl FROM v_inv ORDER BY id",
            ),
            Step(
                "s5_11_truncate_audit",
                "TRUNCATE TABLE inv_audit",
            ),
            Step(
                "s5_12_verify_truncate",
                "SELECT COUNT(*) AS audit_cnt FROM inv_audit",
            ),
        ),
    ),
    Scenario(
        scenario_id="S6_ddl_constraints_fk",
        title="Schema migrations & constraints (ADD CONSTRAINT, RENAME SERIAL, DROP COL/TABLE, MATCH FULL, FK cascades)",
        steps=(
            Step(
                "s6_01_create_depts",
                "CREATE TABLE depts (dept_id SERIAL, code TEXT, CONSTRAINT uq_dept_code UNIQUE (code))",
            ),
            Step(
                "s6_02_create_emps",
                "CREATE TABLE employees (emp_id INT, dept_id INT, email TEXT, legacy_col TEXT)",
            ),
            Step(
                "s6_03_add_pk_depts",
                "ALTER TABLE depts ADD CONSTRAINT pk_depts PRIMARY KEY (dept_id)",
            ),
            Step(
                "s6_04_add_pk_emps",
                "ALTER TABLE employees ADD CONSTRAINT pk_emp PRIMARY KEY (emp_id)",
            ),
            Step(
                "s6_05_add_uq_emps",
                "ALTER TABLE employees ADD CONSTRAINT uq_emp_email UNIQUE (email)",
            ),
            Step(
                "s6_06_add_chk_emps",
                "ALTER TABLE employees ADD CONSTRAINT chk_emp_id CHECK (emp_id > 0)",
            ),
            Step(
                "s6_07_add_fk_cascade",
                "ALTER TABLE employees ADD CONSTRAINT fk_emp_dept FOREIGN KEY (dept_id) "
                "REFERENCES depts(dept_id) ON UPDATE CASCADE ON DELETE SET NULL",
            ),
            Step(
                "s6_08_rename_serial_col",
                "ALTER TABLE depts RENAME COLUMN dept_id TO id",
            ),
            Step(
                "s6_09_drop_legacy_col",
                "ALTER TABLE employees DROP COLUMN legacy_col",
            ),
            Step(
                "s6_10_insert_valid_and_check_fk",
                "INSERT INTO depts (code) VALUES ('ENG'), ('OPS')",
            ),
            Step(
                "s6_11_insert_emp",
                "INSERT INTO employees (emp_id, dept_id, email) VALUES (1, 1, 'a@x'), (2, 2, 'b@x')",
            ),
            Step(
                "s6_12_cascade_update_parent",
                "UPDATE depts SET id = 10 WHERE code = 'ENG'",
            ),
            Step(
                "s6_13_delete_parent_set_null",
                "DELETE FROM depts WHERE code = 'OPS'",
            ),
            Step(
                "s6_14_verify_cascades",
                "SELECT emp_id, dept_id, email FROM employees ORDER BY emp_id",
            ),
            Step(
                "s6_14b_inline_fk_parent",
                "CREATE TABLE fk_parent (id INT PRIMARY KEY, code TEXT)",
            ),
            Step(
                "s6_14c_inline_fk_child",
                "CREATE TABLE fk_child (cid INT PRIMARY KEY, pid INT REFERENCES fk_parent(id) ON UPDATE CASCADE ON DELETE SET NULL)",
            ),
            Step(
                "s6_14d_inline_fk_seed_parent",
                "INSERT INTO fk_parent VALUES (1, 'p1'), (2, 'p2')",
            ),
            Step(
                "s6_14e_inline_fk_seed_child",
                "INSERT INTO fk_child VALUES (10, 1), (20, 2)",
            ),
            Step(
                "s6_14f_inline_fk_update_cascade",
                "UPDATE fk_parent SET id = 100 WHERE id = 1",
            ),
            Step(
                "s6_14g_inline_fk_delete_set_null",
                "DELETE FROM fk_parent WHERE id = 2",
            ),
            Step(
                "s6_14h_inline_fk_verify",
                "SELECT cid, pid FROM fk_child ORDER BY cid",
            ),
            Step(
                "s6_15_create_match_full_parent",
                "CREATE TABLE comp_parent (k1 INT NOT NULL, k2 INT NOT NULL, label TEXT, PRIMARY KEY (k1, k2))",
            ),
            Step(
                "s6_16_create_match_full_child",
                "CREATE TABLE comp_child (cid INT PRIMARY KEY, k1 INT, k2 INT, "
                "FOREIGN KEY (k1, k2) REFERENCES comp_parent(k1, k2) MATCH FULL)",
            ),
            Step(
                "s6_17_match_full_partial_null_23503",
                "INSERT INTO comp_child VALUES (1, 10, NULL)",
            ),
            Step(
                "s6_18_match_full_all_null_ok",
                "INSERT INTO comp_child VALUES (2, NULL, NULL)",
            ),
            Step(
                "s6_19_multi_drop_table",
                "DROP TABLE comp_child, comp_parent",
            ),
        ),
    ),
    Scenario(
        scenario_id="S7_tx_savepoint_chaos",
        title="Transaction/savepoint chaos (25P02 abort, nested savepoints, TEMP shadow, SERIAL non-tx, concurrent sessions)",
        steps=(
            Step(
                "s7_01_create_ledger",
                "CREATE TABLE ledger (id SERIAL PRIMARY KEY, tag TEXT, amt INT)",
            ),
            Step(
                "s7_02_begin",
                "BEGIN",
            ),
            Step(
                "s7_03_insert_t1",
                "INSERT INTO ledger (tag, amt) VALUES ('t1', 100)",
            ),
            Step(
                "s7_04_sp1",
                "SAVEPOINT sp1",
            ),
            Step(
                "s7_05_err_div0",
                "INSERT INTO ledger (tag, amt) VALUES ('bad', 1 / 0)",
            ),
            Step(
                "s7_06_aborted_25p02",
                "SELECT * FROM ledger",
            ),
            Step(
                "s7_07_rollback_sp1",
                "ROLLBACK TO SAVEPOINT sp1",
            ),
            Step(
                "s7_08_sp2",
                "SAVEPOINT sp2",
            ),
            Step(
                "s7_09_insert_t2",
                "INSERT INTO ledger (tag, amt) VALUES ('t2', 200)",
            ),
            Step(
                "s7_10_rollback_sp2",
                "ROLLBACK TO SAVEPOINT sp2",
            ),
            Step(
                "s7_11_insert_t3",
                "INSERT INTO ledger (tag, amt) VALUES ('t3', 300)",
            ),
            Step(
                "s7_12_commit",
                "COMMIT",
            ),
            Step(
                "s7_13_serial_nontx_check",
                "SELECT id, tag, amt FROM ledger ORDER BY id",
            ),
            Step(
                "s7_14_temp_shadow_create",
                "CREATE TEMP TABLE ledger (id INT, tag TEXT)",
            ),
            Step(
                "s7_15_temp_shadow_insert",
                "INSERT INTO ledger VALUES (999, 'shadow')",
            ),
            Step(
                "s7_16_temp_shadow_read",
                "SELECT id, tag FROM ledger",
            ),
            Step(
                "s7_17_perm_read_via_schema",
                "SELECT id, tag, amt FROM public.ledger ORDER BY id",
            ),
            Step(
                "s7_18_temp_drop",
                "DROP TABLE ledger",
            ),
            Step(
                "s7_19_concurrent_begin_main",
                "BEGIN",
                session="main",
            ),
            Step(
                "s7_20_concurrent_insert_main",
                "INSERT INTO ledger (tag, amt) VALUES ('uncommitted', 400)",
                session="main",
            ),
            Step(
                "s7_21_concurrent_peer_isolated",
                "SELECT COUNT(*) AS cnt FROM ledger WHERE tag = 'uncommitted'",
                session="peer",
            ),
            Step(
                "s7_22_concurrent_commit_main",
                "COMMIT",
                session="main",
            ),
            Step(
                "s7_23_concurrent_peer_sees_commit",
                "SELECT COUNT(*) AS cnt FROM ledger WHERE tag = 'uncommitted'",
                session="peer",
            ),
        ),
    ),
    Scenario(
        scenario_id="S8_temporal_numeric_regex",
        title="Temporal/numeric/regex stress (INTERVAL, TIME(3) TZ, pg_input_is_valid, regexp 255 cap, numeric, float8 math/Ryu)",
        steps=(
            Step(
                "s8_01_interval_timetz_cast",
                "SELECT CAST('1 day 02:03:04.567' AS INTERVAL) AS iv, "
                "CAST('12:34:56.7895+02:00' AS TIME(3) WITH TIME ZONE) AS ttz",
            ),
            Step(
                "s8_02_pg_input_is_valid",
                "SELECT "
                "pg_input_is_valid('12.345', 'numeric(5,2)') AS num_ok, "
                "pg_input_is_valid('1234.5', 'numeric(5,2)') AS num_bad, "
                "pg_input_is_valid('abc', 'varchar(2)') AS vc_bad, "
                "pg_input_is_valid('2025-02-30', 'date') AS dt_bad, "
                "pg_input_is_valid('12:34:56.789+02', 'time(3) with time zone') AS ttz_ok",
            ),
            Step(
                "s8_03_regex_ops",
                "SELECT regexp_like('Hello-123', '^[a-z]+-\\d+$', 'i') AS m1, "
                "regexp_replace('a1b22c333', '\\d+', '#', 'g') AS r1",
            ),
            Step(
                "s8_04_regex_255_cap_2201b",
                "SELECT regexp_like('abc', repeat('(', 256) || 'a' || repeat(')', 256))",
            ),
            Step(
                "s8_05_numeric_precision_rounding",
                "SELECT CAST(123.455 AS NUMERIC(5,2)) AS r_up, "
                "CAST(-123.455 AS NUMERIC(5,2)) AS r_neg, "
                "ROUND(2.5::NUMERIC, 0) AS r_half, "
                "CAST('999999999999999999999999999999.123456' AS NUMERIC) AS big_num",
            ),
            Step(
                "s8_06_float8_special_math_ryu",
                "SELECT ('NaN'::float8 = 'NaN'::float8) AS nan_eq, "
                "('Infinity'::float8 + 1) AS inf_add, "
                "sind(30.0) AS sin30, cosd(60.0) AS cos60, atan2d(1.0, 1.0) AS a45, "
                "(0.1::float8 + 0.2::float8)::text AS ryu_sum, "
                "(-0.0::float8)::text AS neg_zero",
            ),
            Step(
                "s8_07_temporal_table_create",
                "CREATE TABLE t_metrics (id INT PRIMARY KEY, iv INTERVAL, ttz TIME(3) WITH TIME ZONE, num NUMERIC(8,3), flt FLOAT8)",
            ),
            Step(
                "s8_08_temporal_table_insert_agg",
                "INSERT INTO t_metrics VALUES "
                "(1, '1 hour 30 mins', '08:00:00.125+00', 10.125, 1.5), "
                "(2, '45 mins', '09:15:00.375+02', 20.375, 2.5)",
            ),
            Step(
                "s8_09_temporal_table_query",
                "SELECT SUM(iv) AS total_iv, MAX(ttz) AS max_ttz, AVG(num)::NUMERIC(8,3) AS avg_num, SUM(flt) AS sum_flt FROM t_metrics",
            ),
        ),
    ),
    Scenario(
        scenario_id="S9_joins_using_setops",
        title="Multi-way outer/CROSS joins, USING SELECT * order, coerced USING+GROUP BY, setops ALL/parens, 3VL EXISTS/NOT IN",
        steps=(
            Step(
                "s9_01_create_a",
                "CREATE TABLE s9_a (id INT, grp SMALLINT, tag TEXT, amt INT)",
            ),
            Step(
                "s9_02_create_b",
                "CREATE TABLE s9_b (id INT, grp BIGINT, tag TEXT, score INT)",
            ),
            Step(
                "s9_03_create_c",
                "CREATE TABLE s9_c (id INT, kind TEXT, flag BOOLEAN)",
            ),
            Step(
                "s9_04_seed_a",
                "INSERT INTO s9_a VALUES (1, 10, 'alpha', 100), (2, 20, 'beta', 200), (3, NULL, 'gamma', 300), (5, 10, 'eps', NULL)",
            ),
            Step(
                "s9_05_seed_b",
                "INSERT INTO s9_b VALUES (1, 10, 'b1', 50), (2, 30, 'b2', 60), (4, 20, 'b4', 70), (6, NULL, 'b6', 80)",
            ),
            Step(
                "s9_06_seed_c",
                "INSERT INTO s9_c VALUES (1, 'k1', true), (4, 'k4', false), (7, NULL, NULL)",
            ),
            Step(
                "s9_07_multi_outer_cross_join",
                "SELECT a.id AS a_id, b.id AS b_id, c.id AS c_id, d.mul, t.lbl, "
                "COALESCE(a.amt, 0) + COALESCE(b.score, 0) AS tot "
                "FROM s9_a a "
                "FULL OUTER JOIN s9_b b ON a.id = b.id "
                "LEFT JOIN s9_c c ON COALESCE(a.id, b.id) = c.id AND c.flag IS NOT FALSE "
                "RIGHT JOIN (VALUES (1), (2)) AS d(mul) ON COALESCE(a.id, b.id) <= 2 AND d.mul = 1 "
                "CROSS JOIN (VALUES ('x')) AS t(lbl) "
                "ORDER BY d.mul, a.id NULLS LAST, b.id NULLS LAST, c.id NULLS LAST",
            ),
            Step(
                "s9_08_using_select_star_order",
                "SELECT * FROM s9_a FULL OUTER JOIN s9_b USING (id) ORDER BY id NULLS LAST",
            ),
            Step(
                "s9_09_coerced_using_groupby",
                "SELECT grp, COUNT(*) AS rows_n, COUNT(a.id) AS a_n, COUNT(b.id) AS b_n, "
                "SUM(COALESCE(a.amt, 0)) AS sum_amt, SUM(COALESCE(b.score, 0)) AS sum_score "
                "FROM s9_a a FULL JOIN s9_b b USING (grp) "
                "GROUP BY grp ORDER BY grp NULLS LAST",
            ),
            Step(
                "s9_10_setops_union_intersect_except",
                "((SELECT id FROM s9_a WHERE id IS NOT NULL UNION ALL SELECT id FROM s9_b WHERE id <= 4) "
                "INTERSECT ALL "
                "(SELECT id FROM s9_b UNION SELECT 1)) "
                "EXCEPT "
                "(SELECT id FROM s9_c WHERE flag IS FALSE) "
                "ORDER BY id",
            ),
            Step(
                "s9_11_setops_except_all_nulls",
                "(SELECT grp::int AS g FROM s9_a UNION ALL SELECT grp::int FROM s9_b) "
                "EXCEPT ALL "
                "(SELECT 10 UNION ALL SELECT 20) "
                "ORDER BY g NULLS LAST",
            ),
            Step(
                "s9_12_exists_not_in_3vl",
                "SELECT a.id, "
                "EXISTS (SELECT 1 FROM s9_c c WHERE c.id = a.id AND c.flag) AS has_true_c, "
                "NOT EXISTS (SELECT 1 FROM s9_c c WHERE c.id = a.id) AS no_c, "
                "(a.id NOT IN (SELECT c.id FROM s9_c c)) AS not_in_ids, "
                "(a.id NOT IN (SELECT CASE WHEN c.id = 7 THEN NULL ELSE c.id END FROM s9_c c)) AS not_in_with_null "
                "FROM s9_a a ORDER BY a.id",
            ),
            Step(
                "s9_13_is_unknown_3vl",
                "SELECT a.id, "
                "((a.id NOT IN (SELECT CASE WHEN c.id = 7 THEN NULL ELSE c.id END FROM s9_c c)) IS UNKNOWN) AS not_in_unknown "
                "FROM s9_a a ORDER BY a.id",
            ),
        ),
    ),
    Scenario(
        scenario_id="S10_json_tz_text_matrix",
        title="SET LOCAL TIME ZONE + timestamptz/to_json/row_to_json + json(b)_each/array_elements + jsonb_object_agg + array_to_json 22P02 + json_extract_path 42883",
        steps=(
            Step(
                "s10_01_create",
                "CREATE TABLE tz_events (id INT PRIMARY KEY, label TEXT, ts TIMESTAMPTZ, arr INT[], meta JSONB)",
            ),
            Step(
                "s10_02_seed",
                "INSERT INTO tz_events VALUES "
                "(1, 'boot', '2026-06-15 12:30:00+00', '[2:3]={10,20}'::int[], '{\"k1\":1,\"k2\":\"v2\",\"arr\":[100,200]}'), "
                "(2, 'sync', '2026-12-20 23:45:00+00', '{{1,2},{3,4}}'::int[][], '{\"k1\":2,\"k3\":null,\"arr\":[\"x\"]}')",
            ),
            Step(
                "s10_03_begin_tz",
                "BEGIN",
            ),
            Step(
                "s10_04_set_local_tz",
                "SET LOCAL TIME ZONE 'America/New_York'",
            ),
            Step(
                "s10_05_tz_to_json_in_tx",
                "SELECT id, ts::text AS ts_ny, to_json(ts) AS tj_ts, to_jsonb(ts) AS tjb_ts, "
                "to_json('{1,2}'::text) AS tj_arr_text "
                "FROM tz_events ORDER BY id",
            ),
            Step(
                "s10_06_commit_tz",
                "COMMIT",
            ),
            Step(
                "s10_07_tz_reverted_and_to_json_text",
                "SELECT id, ts::text AS ts_sess, to_json('{1,2}'::text) AS tj_text, to_jsonb('{1,2}'::text) AS tjb_text "
                "FROM tz_events ORDER BY id",
            ),
            Step(
                "s10_08_row_to_json_subquery",
                "SELECT t.id, row_to_json(t) AS rj FROM (SELECT id, label, ts FROM tz_events ORDER BY id) t",
            ),
            Step(
                "s10_09_json_jsonb_each",
                "SELECT e.id, jb.key, jb.value, j.key AS jkey, j.value AS jval "
                "FROM tz_events e, "
                "jsonb_each(e.meta) AS jb(key, value), "
                "json_each(e.meta::json) AS j(key, value) "
                "WHERE jb.key = j.key ORDER BY e.id, jb.key",
            ),
            Step(
                "s10_10_json_jsonb_array_elements",
                "SELECT e.id, ae.elem AS j_elem, aeb.elem AS jb_elem, ae.ord "
                "FROM tz_events e, "
                "json_array_elements((e.meta->'arr')::json) WITH ORDINALITY AS ae(elem, ord), "
                "jsonb_array_elements(e.meta->'arr') WITH ORDINALITY AS aeb(elem, ord2) "
                "WHERE ae.ord = aeb.ord2 ORDER BY e.id, ae.ord",
            ),
            Step(
                "s10_11_array_to_json_bounds_2d",
                "SELECT id, array_to_json(arr) AS aj, "
                "array_to_json('[2:3]={10,20}'::int[]) AS bounded_j, "
                "array_to_json('{{1,2},{3,4}}'::int[][]) AS mat_j "
                "FROM tz_events ORDER BY id",
            ),
            Step(
                "s10_12_jsonb_object_agg_with_array_to_json",
                "SELECT jsonb_object_agg(label, array_to_json(arr) ORDER BY id) AS agg_arrs FROM tz_events",
            ),
            Step(
                "s10_13_array_dim_mismatch_22p02",
                "SELECT array_to_json('[1:3]={10,20}'::int[])",
            ),
            Step(
                "s10_14_json_extract_path_1arg_42883",
                "SELECT json_extract_path('{\"a\":1}'::json)",
            ),
        ),
    ),
    Scenario(
        scenario_id="S11_window_temporal_frames",
        title="Temporal window RANGE (time/timetz/interval +-inf/date/ts/tstz) + GROUPS + EXCLUDE + FILTER + floor/ceil VAR_SAMP/STDDEV_POP",
        steps=(
            Step(
                "s11_01_create",
                "CREATE TABLE win_ts (id INT PRIMARY KEY, grp TEXT, d DATE, tm TIME, ttz TIMETZ, ts TIMESTAMP, tstz TIMESTAMPTZ, iv INTERVAL, val NUMERIC(10,2), active BOOLEAN)",
            ),
            Step(
                "s11_02_seed",
                "INSERT INTO win_ts VALUES "
                "(1, 'A', '2026-01-01', '08:00:00', '08:00:00+00', '2026-01-01 08:00:00', '2026-01-01 08:00:00+00', '1 hour', 10.25, true), "
                "(2, 'A', '2026-01-01', '08:00:00', '09:00:00+01', '2026-01-01 08:00:00', '2026-01-01 08:00:00+00', '2 hours', 10.25, true), "
                "(3, 'A', '2026-01-02', '09:30:00', '10:30:00+02', '2026-01-02 09:30:00', '2026-01-02 07:30:00+00', 'infinity', 20.75, false), "
                "(4, 'A', '2026-01-04', '12:00:00', '12:00:00-04', '2026-01-04 16:00:00', '2026-01-04 16:00:00+00', '-infinity', 35.50, true), "
                "(5, 'B', '2026-01-01', '10:00:00', '10:00:00+00', '2026-01-01 10:00:00', '2026-01-01 10:00:00+00', '30 mins', 5.40, true), "
                "(6, 'B', '2026-01-03', '11:00:00', '11:00:00+00', '2026-01-03 11:00:00', '2026-01-03 11:00:00+00', '1 day', 15.60, true)",
            ),
            Step(
                "s11_03_range_date_time_timetz",
                "SELECT id, "
                "SUM(val) OVER (PARTITION BY grp ORDER BY d RANGE BETWEEN '1 day'::interval PRECEDING AND '1 day'::interval FOLLOWING) AS d_win, "
                "SUM(val) OVER (PARTITION BY grp ORDER BY tm RANGE BETWEEN '1 hour'::interval PRECEDING AND '2 hours'::interval FOLLOWING) AS tm_win, "
                "COUNT(*) OVER (PARTITION BY grp ORDER BY ttz RANGE BETWEEN '1 hour'::interval PRECEDING AND '1 hour'::interval FOLLOWING) AS ttz_win "
                "FROM win_ts ORDER BY id",
            ),
            Step(
                "s11_04_range_ts_tstz_finite_iv",
                "SELECT id, "
                "SUM(val) FILTER (WHERE active) OVER (PARTITION BY grp ORDER BY ts RANGE BETWEEN '2 hours'::interval PRECEDING AND '1 day'::interval FOLLOWING) AS ts_win, "
                "SUM(val) OVER (PARTITION BY grp ORDER BY tstz RANGE BETWEEN '1 hour'::interval PRECEDING AND '2 days'::interval FOLLOWING) AS tstz_win, "
                "COUNT(*) OVER (ORDER BY iv RANGE BETWEEN '1 hour'::interval PRECEDING AND '1 day'::interval FOLLOWING) AS iv_win "
                "FROM win_ts WHERE id IN (1, 2, 5, 6) ORDER BY id",
            ),
            Step(
                "s11_05_interval_infinity_range_order",
                "SELECT id, iv::text AS iv_txt, "
                "COUNT(*) OVER (ORDER BY iv RANGE BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW) AS cum_iv "
                "FROM win_ts ORDER BY iv, id",
            ),
            Step(
                "s11_06_interval_infinity_range_offset",
                "SELECT id, "
                "COUNT(*) OVER (ORDER BY iv RANGE BETWEEN '1 hour'::interval PRECEDING AND '1 hour'::interval FOLLOWING) AS iv_inf_win "
                "FROM win_ts ORDER BY id",
            ),
            Step(
                "s11_07_groups_exclude_ties_group_curr",
                "SELECT id, grp, d, val, "
                "SUM(val) OVER (PARTITION BY grp ORDER BY d GROUPS BETWEEN 1 PRECEDING AND 1 FOLLOWING EXCLUDE TIES) AS g_excl_ties, "
                "COUNT(*) FILTER (WHERE active) OVER (PARTITION BY grp ORDER BY d GROUPS BETWEEN 1 PRECEDING AND 1 FOLLOWING EXCLUDE GROUP) AS g_excl_group, "
                "SUM(val) OVER (PARTITION BY grp ORDER BY d GROUPS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW EXCLUDE CURRENT ROW) AS g_excl_curr "
                "FROM win_ts ORDER BY id",
            ),
            Step(
                "s11_08_range_rows_exclude_filter",
                "SELECT id, grp, val, "
                "COUNT(*) OVER (PARTITION BY grp ORDER BY val RANGE BETWEEN 10 PRECEDING AND 10 FOLLOWING EXCLUDE TIES) AS r_excl_ties, "
                "SUM(val) FILTER (WHERE active) OVER (PARTITION BY grp ORDER BY val ROWS BETWEEN 1 PRECEDING AND 1 FOLLOWING EXCLUDE CURRENT ROW) AS rows_excl_curr "
                "FROM win_ts ORDER BY id",
            ),
            Step(
                "s11_09_floor_ceil_varsamp_stddevpop",
                "SELECT id, grp, val, "
                "floor(VAR_SAMP(val) OVER (PARTITION BY grp ORDER BY id ROWS BETWEEN UNBOUNDED PRECEDING AND CURRENT ROW)) AS fl_varsamp, "
                "ceil(STDDEV_POP(val) OVER (PARTITION BY grp)) AS cl_stddevpop, "
                "floor(VAR_SAMP(val) FILTER (WHERE active) OVER (PARTITION BY grp)) AS fl_varsamp_filt, "
                "ceil(STDDEV_POP(val) FILTER (WHERE val > 10) OVER (ORDER BY id GROUPS BETWEEN 1 PRECEDING AND 1 FOLLOWING)) AS cl_stddev_filt "
                "FROM win_ts ORDER BY id",
            ),
            Step(
                "s11_10_range_neg_offset_22023",
                "SELECT id, SUM(val) OVER (ORDER BY ts RANGE BETWEEN '-1 hour'::interval PRECEDING AND '1 hour'::interval FOLLOWING) AS bad FROM win_ts",
            ),
        ),
    ),
    Scenario(
        scenario_id="S12_ddl_trigger_serial_chaos",
        title="CREATE OR REPLACE [TEMP] VIEW, RENAME unused/used SERIAL + TRUNCATE RESTART + ROLLBACK, TEMP/perm view isolated TX 0A000, DROP CASCADE/RESTRICT, 2-session DROP+ADD+SERIAL, pg_temp.t",
        steps=(
            Step(
                "s12_01_create_unused_serial",
                "CREATE TABLE s12_unused (s SERIAL PRIMARY KEY, name TEXT)",
            ),
            Step(
                "s12_02_create_used_serial",
                "CREATE TABLE s12_used (s SERIAL, name TEXT)",
            ),
            Step(
                "s12_03_seed_used",
                "INSERT INTO s12_used (name) VALUES ('u1'), ('u2')",
            ),
            Step(
                "s12_04_rename_unused_serial",
                "ALTER TABLE s12_unused RENAME COLUMN s TO id",
            ),
            Step(
                "s12_05_rename_used_serial",
                "ALTER TABLE s12_used RENAME COLUMN s TO id",
            ),
            Step(
                "s12_06_begin_trunc_restart",
                "BEGIN",
            ),
            Step(
                "s12_07_trunc_restart_used",
                "TRUNCATE TABLE s12_used RESTART IDENTITY",
            ),
            Step(
                "s12_08_insert_in_trunc_tx",
                "INSERT INTO s12_used (name) VALUES ('in_tx') RETURNING id, name",
            ),
            Step(
                "s12_09_rollback_trunc",
                "ROLLBACK",
            ),
            Step(
                "s12_10_verify_used_after_rb",
                "INSERT INTO s12_used (name) VALUES ('u3') RETURNING id, name",
            ),
            Step(
                "s12_11_create_temp_tbl",
                "CREATE TEMP TABLE t_src (id INT, note TEXT)",
            ),
            Step(
                "s12_12_insert_temp_unqualified",
                "INSERT INTO t_src VALUES (1, 'tmp1'), (2, 'tmp2')",
            ),
            Step(
                "s12_13_pg_temp_qualified_read",
                "SELECT id, note FROM pg_temp.t_src ORDER BY id",
            ),
            Step(
                "s12_14_create_replace_temp_view",
                "CREATE OR REPLACE TEMP VIEW v_tmp AS SELECT id, note FROM t_src",
            ),
            Step(
                "s12_15_replace_temp_view",
                "CREATE OR REPLACE TEMP VIEW v_tmp AS SELECT id, note, UPPER(note) AS unote FROM t_src",
            ),
            Step(
                "s12_16_perm_view_over_unused",
                "CREATE OR REPLACE VIEW v_perm_unused AS SELECT id, name FROM s12_unused",
            ),
            Step(
                "s12_17_drop_unused_cascade",
                "DROP TABLE s12_unused CASCADE",
            ),
            Step(
                "s12_18_create_perm_log",
                "CREATE TABLE s12_perm_log (id INT, note TEXT)",
            ),
            Step(
                "s12_19_create_perm_view_log",
                "CREATE VIEW v_perm_log AS SELECT id, note FROM s12_perm_log",
            ),
            Step(
                "s12_20_create_restrict_tbl",
                "CREATE TABLE s12_restr (id INT)",
            ),
            Step(
                "s12_21_create_restrict_view",
                "CREATE VIEW v_restr AS SELECT id FROM s12_restr",
            ),
            Step(
                "s12_22_drop_restrict_2bp01",
                "DROP TABLE s12_restr RESTRICT",
            ),
            Step(
                "s12_23_begin_isolated_temp_view",
                "BEGIN",
            ),
            Step(
                "s12_24_select_temp_view_in_tx",
                "SELECT id, note, unote FROM v_tmp ORDER BY id",
            ),
            Step(
                "s12_25_insert_perm_view_from_temp_in_tx",
                "INSERT INTO v_perm_log SELECT id, unote FROM v_tmp",
            ),
            Step(
                "s12_26_rollback_isolated_temp_tx",
                "ROLLBACK",
            ),
            Step(
                "s12_27_main_conc_serial_begin",
                "BEGIN",
                session="main",
            ),
            Step(
                "s12_28_main_conc_serial_insert",
                "INSERT INTO s12_used (name) VALUES ('main_rb') RETURNING id, name",
                session="main",
            ),
            Step(
                "s12_29_peer_conc_serial_insert",
                "INSERT INTO s12_used (name) VALUES ('peer_conc') RETURNING id, name",
                session="peer",
            ),
            Step(
                "s12_30_main_conc_serial_rollback",
                "ROLLBACK",
                session="main",
            ),
            Step(
                "s12_31_main_drop_add_begin",
                "BEGIN",
                session="main",
            ),
            Step(
                "s12_32_main_drop_col_id",
                "ALTER TABLE s12_used DROP COLUMN id",
                session="main",
            ),
            Step(
                "s12_33_main_add_col_serial",
                "ALTER TABLE s12_used ADD COLUMN id SERIAL",
                session="main",
            ),
            Step(
                "s12_34_main_commit_drop_add",
                "COMMIT",
                session="main",
            ),
            Step(
                "s12_35_peer_verify_after_drop_add",
                "SELECT id, name FROM s12_used ORDER BY name",
                session="peer",
            ),
        ),
    ),
)

# Populated after verifying the baseline gap profile against live PG 17.12 and arterial-sql.
# Maps step_id -> short expected gap reason.
EXPECTED_GAPS: dict[str, str] = {
    # S2: LATERAL in FROM
    "s2_03_lateral_gs_having_corr": "0A000: LATERAL in FROM not supported",
    "s2_04_distinct_on_lateral": "0A000: LATERAL in FROM not supported",
    "s2_06_left_lateral_empty": "0A000: LATERAL in FROM not supported",
    # S3: jsonb aggs, jsonpath ops, populate_record
    "s3_04_aggs_strip": "42883: jsonb_object_agg not implemented",
    "s3_05b_jsonpath_ops": "0A000: operator @? not supported",
    "s3_07_populate_record": "0A000: jsonb_populate_record TVF in FROM not supported",
    "s3_09_object_agg_null_key_22004": "42883 vs 22023: jsonb_object_agg not implemented",
    # S4: array slices, array_agg, LATERAL unnest
    "s4_03b_array_slice": "0A000: array slices not supported",
    "s4_04a_array_agg_filter": "42883: array_agg not implemented",
    "s4_04b_array_agg_lateral_unnest": "0A000: LATERAL in FROM not supported",
    "s4_05_custom_bounds_slice_literal": "0A000: array slices not supported",
    # S5: data-modifying CTEs, subscripted UPDATE, cascading view row count
    "s5_05_wcte_update_insert_returning": "0A000: data-modifying statements in WITH not supported",
    "s5_06_update_from_subscript": "0A000: subscripted column assignment in UPDATE not supported",
    "s5_07a_delete_using_wcte": "0A000: data-modifying statements in WITH not supported",
    "s5_10_select_view": "SILENT_DIV: cascade from unexecuted s5_05 wCTE update",
    # S6: ALTER TABLE ADD CONSTRAINT, multi-table DROP TABLE
    "s6_03_add_pk_depts": "0A000: ALTER TABLE ADD CONSTRAINT not supported",
    "s6_04_add_pk_emps": "0A000: ALTER TABLE ADD CONSTRAINT not supported",
    "s6_05_add_uq_emps": "0A000: ALTER TABLE ADD CONSTRAINT not supported",
    "s6_06_add_chk_emps": "0A000: ALTER TABLE ADD CONSTRAINT not supported",
    "s6_07_add_fk_cascade": "0A000: ALTER TABLE ADD CONSTRAINT not supported",
    "s6_14_verify_cascades": "SILENT_DIV: cascade from unsupported s6_07 ALTER ADD FK",
    "s6_19_multi_drop_table": "0A000: DROP TABLE with multiple tables not supported",
    # S7: ROLLBACK TO SAVEPOINT leaves tx_status='E' instead of 'T' (cascades to s7_08..s7_17)
    "s7_07_rollback_sp1": "TX_STATUS_DIFF: ROLLBACK TO SAVEPOINT leaves tx_status=E instead of T",
    "s7_08_sp2": "25P02: cascade from s7_07 aborted state",
    "s7_09_insert_t2": "25P02: cascade from s7_07 aborted state",
    "s7_10_rollback_sp2": "3B001: cascade from s7_07 aborted state",
    "s7_11_insert_t3": "25P02: cascade from s7_07 aborted state",
    "s7_13_serial_nontx_check": "SILENT_DIV: missing t3 due to s7_07 aborted state",
    "s7_17_perm_read_via_schema": "SILENT_DIV: missing t3 due to s7_07 aborted state",
    # S8: INTERVAL cast/agg, TIME TZ MAX, pg_input_is_valid typmods, NUMERIC rounding/precision
    "s8_01_interval_timetz_cast": "0A000: CAST to INTERVAL not supported",
    "s8_02_pg_input_is_valid": "SILENT_DIV: pg_input_is_valid ignores typmod/date validation",
    "s8_05_numeric_precision_rounding": "SILENT_DIV: NUMERIC(5,2)/ROUND half-away-from-zero/high-precision",
    "s8_09_temporal_table_query": "SILENT_DIV: SUM(interval)/MAX(timetz)/AVG(numeric)::NUMERIC(8,3)",
    # S9: INTERSECT ALL, EXCEPT ALL, IS UNKNOWN
    "s9_10_setops_union_intersect_except": "0A000: INTERSECT ALL not supported",
    "s9_11_setops_except_all_nulls": "0A000: EXCEPT ALL not supported",
    "s9_13_is_unknown_3vl": "42703: IS UNKNOWN parsed as column reference",
    # S10: SET LOCAL TIME ZONE + to_json(timestamptz), row_to_json(alias), json(b)_each, json(b)_array_elements, jsonb_object_agg
    "s10_05_tz_to_json_in_tx": "SILENT_DIV: SET LOCAL TIME ZONE ignored and to_json(timestamptz) lacks ISO T",
    "s10_08_row_to_json_subquery": "42703: row_to_json(table_alias) fails with no such column",
    "s10_09_json_jsonb_each": "0A000: table-valued function jsonb_each() in FROM not supported",
    "s10_10_json_jsonb_array_elements": "0A000: table-valued function json_array_elements() in FROM not supported",
    "s10_12_jsonb_object_agg_with_array_to_json": "42883: jsonb_object_agg not implemented",
    # S11: temporal RANGE interval offsets, INTERVAL ORDER BY / formatting
    "s11_03_range_date_time_timetz": "22013: window RANGE with interval offset on date/time/timetz rejected",
    "s11_04_range_ts_tstz_finite_iv": "22013: window RANGE with interval offset on timestamp/timestamptz/interval rejected",
    "s11_05_interval_infinity_range_order": "SILENT_DIV: INTERVAL ORDER BY sorts text lexicographically and unnormalized iv::text",
    "s11_06_interval_infinity_range_offset": "22013: window RANGE with interval offset on +-infinity interval rejected",
    # S12: pg_temp.t lookup, DROP RESTRICT, isolated TX perm-view TEMP insert, ADD COLUMN SERIAL, aborted-TX DROP leak
    "s12_13_pg_temp_qualified_read": "42P01: pg_temp.<table> schema qualification not resolved",
    "s12_22_drop_restrict_2bp01": "PG_ERR_ART_OK: DROP TABLE ... RESTRICT ignores dependent view (expected 2BP01)",
    "s12_25_insert_perm_view_from_temp_in_tx": "0A000: INSERT through view involving TEMP object blocked in isolated TX",
    "s12_33_main_add_col_serial": "23502: ALTER TABLE ADD COLUMN SERIAL fails on non-empty table",
    "s12_35_peer_verify_after_drop_add": "42703: DROP COLUMN inside TX aborted by s12_33 leaked past COMMIT rollback",
}


def _normalize_error_signature(msg: str | None) -> str:
    if not msg:
        return "<no-error-msg>"
    s = " ".join(msg.split())
    s = re.sub(r"'[^']*'", "'<STR>'", s)
    s = re.sub(r'"[^"]*"', '"<IDENT>"', s)
    s = re.sub(r"\b\d+\b", "<N>", s)
    return s[:120]


def _root_cause_key(step_res: dict[str, Any]) -> tuple[str, str, str, str]:
    bucket = step_res["bucket"]
    sub = step_res.get("sub_bucket") or ""
    pg = step_res.get("pg") or {}
    art = step_res.get("art") or {}
    pg_state = pg.get("sqlstate") or "OK"
    art_state = art.get("sqlstate") or "OK"
    if bucket == CRASH:
        sig = _normalize_error_signature(step_res.get("error"))
        return (CRASH, sub or "CRASH", f"{pg_state}->{art_state}", sig)
    if bucket == TX_STATUS_DIFF:
        sig = f"pg_tx={pg.get('tx_status')} vs art_tx={art.get('tx_status')}"
        return (TX_STATUS_DIFF, "", f"{pg_state}->{art_state}", sig)
    if bucket == SILENT_DIVERGENCE:
        pg_cols = pg.get("columns")
        art_cols = art.get("columns")
        pg_n = pg.get("row_count")
        art_n = art.get("row_count")
        if len(pg_cols or []) != len(art_cols or []):
            sig = f"col_count pg={len(pg_cols or [])} art={len(art_cols or [])}"
        elif pg_n != art_n:
            sig = f"row_count pg={pg_n} art={art_n}"
        else:
            sig = f"value_mismatch (rows={pg_n})"
        return (SILENT_DIVERGENCE, "", "OK->OK", sig)
    if bucket == PG_ERROR_ART_OK:
        sig = _normalize_error_signature(pg.get("error_message"))
        return (PG_ERROR_ART_OK, "", f"{pg_state}->OK", sig)
    sig = _normalize_error_signature(art.get("error_message"))
    return (bucket, sub, f"{pg_state}->{art_state}", sig)


def run_scenario(
    scenario: Scenario,
    seq: int,
    pg_server: EphemeralPostgres,
    repo: str,
    arterial_bin: str,
    workdir: str,
    *,
    query_timeout: float = 5.0,
) -> dict[str, Any]:
    db_name = f"complex_{seq}_{scenario.scenario_id.lower()[:32]}"
    art_db_path = os.path.join(workdir, f"{db_name}.db")
    art_proc: subprocess.Popen[bytes] | None = None
    art_stderr: Any = None
    pg_clients: dict[str, PgWireClient] = {}
    art_clients: dict[str, PgWireClient] = {}
    step_results: list[dict[str, Any]] = []
    counts: Counter[str] = Counter()
    sub_counts: Counter[str] = Counter()
    crashed = False
    t0 = time.monotonic()

    try:
        pg_server.create_db(db_name)
        art_proc, art_port = _start_arterial_server(repo, arterial_bin, art_db_path)
        art_stderr = _start_stderr_drainer(art_proc)

        def _get_clients(sess: str) -> tuple[PgWireClient, PgWireClient]:
            if sess not in pg_clients:
                pg_clients[sess] = pg_server.connect(db_name, timeout=query_timeout)
            if sess not in art_clients:
                art_clients[sess] = PgWireClient(
                    PG_DEFAULT_HOST,
                    art_port,
                    user=PG_DEFAULT_USER,
                    database=PG_DEFAULT_DB,
                    timeout=query_timeout,
                )
            return pg_clients[sess], art_clients[sess]

        for step in scenario.steps:
            if crashed:
                step_results.append(
                    {
                        "step_id": step.step_id,
                        "scenario_id": scenario.scenario_id,
                        "sql": step.sql,
                        "session": step.session,
                        "bucket": CRASH,
                        "sub_bucket": "SKIPPED_AFTER_CRASH",
                        "tx_status_mismatch": False,
                        "passed": False,
                        "error": "skipped after prior server crash",
                    }
                )
                counts[CRASH] += 1
                continue

            pg_cli, art_cli = _get_clients(step.session)
            try:
                pg_res = run_query_safe(pg_cli, step.sql, timeout_s=query_timeout)
            except (OSError, ConnectionError, RuntimeError, socket.timeout) as exc:
                crashed = True
                counts[CRASH] += 1
                step_results.append(
                    {
                        "step_id": step.step_id,
                        "scenario_id": scenario.scenario_id,
                        "sql": step.sql,
                        "session": step.session,
                        "bucket": CRASH,
                        "sub_bucket": "PG_ORACLE_ERR",
                        "tx_status_mismatch": False,
                        "passed": False,
                        "error": str(exc),
                    }
                )
                continue

            try:
                art_res = run_query_safe(art_cli, step.sql, timeout_s=query_timeout)
            except (OSError, ConnectionError, RuntimeError, socket.timeout) as exc:
                crashed = True
                rc = art_proc.poll()
                tail = _stderr_tail(art_stderr)
                kind = "QUERY_TIMEOUT" if isinstance(exc, (socket.timeout, TimeoutError)) else "ARTERIAL_CRASH"
                counts[CRASH] += 1
                step_results.append(
                    {
                        "step_id": step.step_id,
                        "scenario_id": scenario.scenario_id,
                        "sql": step.sql,
                        "session": step.session,
                        "bucket": CRASH,
                        "sub_bucket": kind,
                        "tx_status_mismatch": False,
                        "passed": False,
                        "error": f"{kind}: {exc} (rc={rc})",
                        "stderr_tail": tail,
                        "pg": _compact_res(pg_res),
                    }
                )
                continue

            bucket, sub_bucket, meta = classify_result(pg_res, art_res, multiset=step.multiset)
            tx_mismatch = bool(meta["tx_status_mismatch"])
            effective_bucket = bucket
            if bucket == MATCH and step.check_tx_status and tx_mismatch:
                effective_bucket = TX_STATUS_DIFF

            counts[effective_bucket] += 1
            if sub_bucket is not None:
                sub_counts[sub_bucket] += 1

            passed = effective_bucket == MATCH
            step_results.append(
                {
                    "step_id": step.step_id,
                    "scenario_id": scenario.scenario_id,
                    "sql": step.sql,
                    "session": step.session,
                    "bucket": effective_bucket,
                    "raw_bucket": bucket,
                    "sub_bucket": sub_bucket,
                    "match_kind": meta["match_kind"],
                    "col_name_mismatch": meta["col_name_mismatch"],
                    "tx_status_mismatch": tx_mismatch,
                    "passed": passed,
                    "pg": _compact_res(pg_res),
                    "art": _compact_res(art_res),
                }
            )
    finally:
        for c in pg_clients.values():
            c.close()
        for c in art_clients.values():
            c.close()
        _stop_proc(art_proc)
        if art_proc is not None:
            for stream in (art_proc.stdout, art_proc.stderr):
                if stream is not None:
                    try:
                        stream.close()
                    except OSError:
                        pass
        for suffix in ("", "-wal", "-shm"):
            p = art_db_path + suffix
            if os.path.exists(p):
                try:
                    os.remove(p)
                except OSError:
                    pass
        pg_server.drop_db(db_name)

    elapsed = round(time.monotonic() - t0, 3)
    total = len(scenario.steps)
    passed_n = sum(1 for r in step_results if r["passed"])
    xfail_n = sum(1 for r in step_results if not r["passed"] and r["step_id"] in EXPECTED_GAPS)
    unexpected_fail_n = sum(1 for r in step_results if not r["passed"] and r["step_id"] not in EXPECTED_GAPS)
    xpass_n = sum(1 for r in step_results if r["passed"] and r["step_id"] in EXPECTED_GAPS)
    return {
        "scenario_id": scenario.scenario_id,
        "title": scenario.title,
        "total_steps": total,
        "passed": passed_n,
        "xfail": xfail_n,
        "xpass": xpass_n,
        "unexpected_fail": unexpected_fail_n,
        "crashed": crashed,
        "elapsed_s": elapsed,
        "counts": {
            MATCH: counts[MATCH],
            SILENT_DIVERGENCE: counts[SILENT_DIVERGENCE],
            PG_ERROR_ART_OK: counts[PG_ERROR_ART_OK],
            ART_ERROR_PG_OK: counts[ART_ERROR_PG_OK],
            SYNTAX_42601: sub_counts[SYNTAX_42601],
            UNSUPPORTED_0A000: sub_counts[UNSUPPORTED_0A000],
            ART_RUNTIME_ERR: sub_counts[ART_RUNTIME_ERR],
            SQLSTATE_DIFF: counts[SQLSTATE_DIFF],
            TX_STATUS_DIFF: counts[TX_STATUS_DIFF],
            CRASH: counts[CRASH],
        },
        "steps": step_results,
    }


def run_all_scenarios(
    pg_bin: str = DEFAULT_PG_BIN,
    pg_lib: str | None = DEFAULT_PG_LIB,
    arterial_bin: str = DEFAULT_ARTERIAL,
    repo: str = _REPO_ROOT,
    query_timeout: float = 5.0,
) -> dict[str, Any]:
    base_tmp = "/fast/tmp" if os.path.isdir("/fast/tmp") else (os.environ.get("TMPDIR") or tempfile.gettempdir())
    art_workdir = tempfile.mkdtemp(prefix="w26_complex_art_", dir=base_tmp)
    scenario_reports: list[dict[str, Any]] = []
    try:
        with EphemeralPostgres(pg_bin, pg_lib=pg_lib, base_tmp=base_tmp) as pg_server:
            for seq, sc in enumerate(SCENARIOS, start=1):
                rep = run_scenario(
                    sc,
                    seq,
                    pg_server,
                    repo,
                    arterial_bin,
                    art_workdir,
                    query_timeout=query_timeout,
                )
                scenario_reports.append(rep)
            pg_version = pg_server.pg_version
    finally:
        shutil.rmtree(art_workdir, ignore_errors=True)

    clusters_map: dict[tuple[str, str, str, str], list[dict[str, Any]]] = defaultdict(list)
    total_steps = 0
    total_passed = 0
    total_xfail = 0
    total_xpass = 0
    total_unexpected_fail = 0
    total_crash = 0
    bucket_totals: Counter[str] = Counter()

    for s in scenario_reports:
        total_steps += s["total_steps"]
        total_passed += s["passed"]
        total_xfail += s["xfail"]
        total_xpass += s["xpass"]
        total_unexpected_fail += s["unexpected_fail"]
        total_crash += s["counts"][CRASH]
        for k, v in s["counts"].items():
            bucket_totals[k] += v
        for st in s["steps"]:
            if not st["passed"]:
                key = _root_cause_key(st)
                clusters_map[key].append(st)

    clusters = []
    for (bucket, sub, state_pair, sig), members in sorted(
        clusters_map.items(),
        key=lambda kv: (-len(kv[1]), kv[0]),
    ):
        clusters.append(
            {
                "count": len(members),
                "bucket": bucket,
                "sub_bucket": sub or None,
                "sqlstate_diff": state_pair,
                "signature": sig,
                "scenarios": sorted({m["scenario_id"] for m in members}),
                "step_ids": [m["step_id"] for m in members],
                "sample_sql": members[0]["sql"][:180],
                "sample_pg": members[0].get("pg"),
                "sample_art": members[0].get("art"),
            }
        )

    return {
        "schema_version": 1,
        "pg_version": pg_version,
        "arterial_bin": arterial_bin,
        "totals": {
            "scenarios": len(scenario_reports),
            "steps": total_steps,
            "pass": total_passed,
            "xfail": total_xfail,
            "xpass": total_xpass,
            "unexpected_fail": total_unexpected_fail,
            "crash": total_crash,
            "buckets": dict(bucket_totals),
        },
        "scenarios": scenario_reports,
        "clusters": clusters,
    }


def render_report(report: dict[str, Any]) -> str:
    t = report["totals"]
    b = t["buckets"]
    lines: list[str] = [
        f"Complex Workloads Differential Report | Oracle: {report['pg_version']}",
        f"Binary: {report['arterial_bin']}",
        (
            f"Summary: {t['pass']}/{t['steps']} PASS | XFAIL={t['xfail']} | "
            f"XPASS={t['xpass']} | UNEXPECTED_FAIL={t['unexpected_fail']} | CRASH={t['crash']}"
        ),
        (
            f"Buckets: MATCH={b.get(MATCH, 0)} SILENT_DIV={b.get(SILENT_DIVERGENCE, 0)} "
            f"PG_ERR_ART_OK={b.get(PG_ERROR_ART_OK, 0)} 42601={b.get(SYNTAX_42601, 0)} "
            f"0A000={b.get(UNSUPPORTED_0A000, 0)} ART_RT={b.get(ART_RUNTIME_ERR, 0)} "
            f"STATE_DIFF={b.get(SQLSTATE_DIFF, 0)} TX_DIFF={b.get(TX_STATUS_DIFF, 0)} CRASH={b.get(CRASH, 0)}"
        ),
        "",
        "| Scenario | Steps | PASS | XFAIL | FAIL | 42601 | 0A000 | ART_RT | SILENT_DIV | STATE_DIFF | TX_DIFF | CRASH | Time(s) |",
        "|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|",
    ]
    for s in report["scenarios"]:
        c = s["counts"]
        lines.append(
            f"| {s['scenario_id']} | {s['total_steps']} | {s['passed']} | {s['xfail']} | "
            f"{s['unexpected_fail']} | {c[SYNTAX_42601]} | {c[UNSUPPORTED_0A000]} | "
            f"{c[ART_RUNTIME_ERR]} | {c[SILENT_DIVERGENCE]} | {c[SQLSTATE_DIFF]} | "
            f"{c[TX_STATUS_DIFF]} | {c[CRASH]} | {s['elapsed_s']:.2f} |"
        )
    lines.append("")
    lines.append(f"## Root-Cause Failure Clusters ({len(report['clusters'])} clusters)")
    for idx, cl in enumerate(report["clusters"], start=1):
        sub = f"/{cl['sub_bucket']}" if cl["sub_bucket"] else ""
        lines.append(
            f"{idx:2d}. [{cl['count']}x] {cl['bucket']}{sub} ({cl['sqlstate_diff']}): "
            f"{cl['signature']} | steps={','.join(cl['step_ids'])}"
        )
        lines.append(f"    sample SQL: {cl['sample_sql']}")
    return "\n".join(lines)


@unittest.skipUnless(
    bool(DEFAULT_ARTERIAL)
    and pathlib.Path(DEFAULT_ARTERIAL).is_file()
    and os.path.isdir(DEFAULT_PG_BIN),
    "arterial binary or PostgreSQL 17 binaries unavailable",
)
class TestPgComplexWorkloads(unittest.TestCase):
    report: dict[str, Any] = {}
    by_id: dict[str, dict[str, Any]] = {}

    @classmethod
    def setUpClass(cls) -> None:
        cls.report = run_all_scenarios()
        cls.by_id = {s["scenario_id"]: s for s in cls.report["scenarios"]}

    def _assert_scenario(self, scenario_id: str) -> None:
        s = self.by_id[scenario_id]
        self.assertEqual(
            s["counts"][CRASH],
            0,
            f"{scenario_id} had CRASH steps: {[st for st in s['steps'] if st['bucket'] == CRASH]}",
        )
        bad = [st for st in s["steps"] if not st["passed"] and st["step_id"] not in EXPECTED_GAPS]
        if bad:
            details = "\n".join(
                f"  - {st['step_id']} [{st['bucket']}/{st.get('sub_bucket')}] sql={st['sql']!r} "
                f"pg={st.get('pg')} art={st.get('art')}"
                for st in bad
            )
            self.fail(f"{scenario_id} had {len(bad)} unexpected failure(s):\n{details}")

    def test_s1_recursive_cte_windows(self) -> None:
        self._assert_scenario("S1_recursive_cte_windows")

    def test_s2_lateral_series_distinct(self) -> None:
        self._assert_scenario("S2_lateral_series_distinct")

    def test_s3_jsonb_pipeline(self) -> None:
        self._assert_scenario("S3_jsonb_pipeline")

    def test_s4_array_pipeline(self) -> None:
        self._assert_scenario("S4_array_pipeline")

    def test_s5_dml_cte_views(self) -> None:
        self._assert_scenario("S5_dml_cte_views")

    def test_s6_ddl_constraints_fk(self) -> None:
        self._assert_scenario("S6_ddl_constraints_fk")

    def test_s7_tx_savepoint_chaos(self) -> None:
        self._assert_scenario("S7_tx_savepoint_chaos")

    def test_s8_temporal_numeric_regex(self) -> None:
        self._assert_scenario("S8_temporal_numeric_regex")

    def test_s9_joins_using_setops(self) -> None:
        self._assert_scenario("S9_joins_using_setops")

    def test_s10_json_tz_text_matrix(self) -> None:
        self._assert_scenario("S10_json_tz_text_matrix")

    def test_s11_window_temporal_frames(self) -> None:
        self._assert_scenario("S11_window_temporal_frames")

    def test_s12_ddl_trigger_serial_chaos(self) -> None:
        self._assert_scenario("S12_ddl_trigger_serial_chaos")


def _build_parser() -> argparse.ArgumentParser:
    p = argparse.ArgumentParser(description="Complex multi-feature PG17 differential workloads.")
    p.add_argument("--report", action="store_true", help="Run all scenarios, print root-cause cluster report, exit 0.")
    p.add_argument("--json-out", help="Write full JSON report to this path.")
    p.add_argument("--pg-bin", default=DEFAULT_PG_BIN, help="PostgreSQL bin directory.")
    p.add_argument("--pg-lib", default=DEFAULT_PG_LIB, help="PostgreSQL lib directory.")
    p.add_argument("--arterial", default=DEFAULT_ARTERIAL, help="Path to arterial executable.")
    p.add_argument("--query-timeout", type=float, default=5.0, help="Per-query socket timeout in seconds.")
    return p


def main(argv: list[str] | None = None) -> int:
    args = _build_parser().parse_args(argv)
    if args.report:
        rep = run_all_scenarios(
            pg_bin=args.pg_bin,
            pg_lib=args.pg_lib,
            arterial_bin=args.arterial,
            query_timeout=args.query_timeout,
        )
        if args.json_out:
            os.makedirs(os.path.dirname(os.path.abspath(args.json_out)), exist_ok=True)
            with open(args.json_out, "w", encoding="utf-8") as fh:
                json.dump(rep, fh, indent=2, ensure_ascii=False)
                fh.write("\n")
        print(render_report(rep))
        return 0
    return unittest.main(argv=[sys.argv[0]])  # type: ignore[return-value]


if __name__ == "__main__":
    raise SystemExit(main())
