# arterial-sql Benchmarks & Parity Ledger

Authoritative ledger tracking PostgreSQL 17.12 differential parity (Tier 1), composite stress parity, durability checks, and live TCP loopback pgwire throughput benchmarks (Tier 2) on `ASQL_DIALECT=pg`.

## Environment & Harness

- **Tier 1 Oracle:** Official upstream PostgreSQL `REL_17_12` `src/test/regress/sql/` (24 suites, 8,284 statements, multiset comparison) at `/workspace/.agent-state/arterial-sql/pg17-regress/sql/`.
  - Command: `PATH="/fast/tmp/arterial-c56:$PATH" ARTERIAL_BIN=/fast/tmp/arterial-c56/arterial PG_BIN=/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/postgresql/17/bin PG_LIB=/workspace/.agent-state/heretic/system-1212/dbbin/usr/lib/x86_64-linux-gnu timeout 180 python3 tests/pg_regress_diff.py --corpus-dir /workspace/.agent-state/arterial-sql/pg17-regress/sql --multiset --json-out /fast/tmp/waveXX.json`
- **Composite Stress:** `tests/test_pg_complex_workloads.py --report` (12 scenarios, 178 steps; 1 tracked XFAIL `s12_25_insert_perm_view_from_temp_in_tx`).
- **Tier 2 Benchmark:** `tests/bench_ecommerce.py --scale 10` (~11k rows) against live PostgreSQL 17.12 over TCP loopback pgwire v3 (`fsync=on, synchronous_commit=on`).
- **Build / Artifact Storage:** `/fast/tmp/arterial-c56/arterial` (raw JSON outputs in `/fast/tmp/wave*.json`, `/fast/tmp/wave*-s10.json`, `/fast/tmp/w*-complex.json`).

## Tier 1 — 24-Suite PG 17.12 Regress Progression (8,284 statements)

| Wave | PR | Commit | MATCH | % | Delta | 42601 | 0A000 | ART_RT | STATE_DIFF | SILENT_DIV | PG_ERR_OK | TX_DIFF | CRASH | Composite |
| --- | --- | --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | --- |
| W36 | #41 | `55c5937` | 5,476 | 66.1% | — | 11 | 1,006 | 872 | 680 | — | — | 261 | 0 | 177/178 |
| W44 | #49 | `3b5f692` | 6,506 | 78.5% | — | 0 | 378 | 582 | 308 | 384 | — | 233 | 0 | 177/178 |
| W45 | #50 | `6f8c817` | 6,610 | 79.8% | +104 | 0 | 351 | 524 | 285 | 388 | — | 233 | 0 | 177/178 |
| W46 | #51 | `6417bfa` | 6,702 | 80.9% | +92 | 0 | 314 | 472 | 275 | 388 | — | 223 | 0 | 177/178 |
| W47 | #52 | `fab5490` | 6,742 | 81.4% | +40 | 0 | 291 | 467 | 259 | 388 | — | 223 | 0 | 177/178 |
| W48 | #53 | `666d756` | 6,767 | 81.7% | +25 | 0 | 258 | 495 | 248 | 384 | — | 223 | 0 | 177/178 |
| W49 | #54 | `ab3d664` | 6,790 | 82.0% | +23 | 0 | 241 | 485 | 243 | 394 | — | 220 | 0 | 177/178 |
| W50 | #55 | `c54b77b` | 6,847 | 82.7% | +57 | 0 | 229 | 461 | 236 | 382 | 129 | 220 | 0 | 177/178 |
| W51 | #56 | `92a2df3` | 6,859 | 82.8% | +12 | 0 | 221 | 459 | 236 | 381 | 128 | 220 | 0 | 177/178 |
| W52 | #57 | `d352203` | 6,919 | 83.5% | +60 | 0 | 186 | 435 | 234 | 382 | 128 | 220 | 0 | 177/178 |
| W53 | #58 | `6a9dc42` | 6,941 | 83.8% | +22 | 0 | 168 | 427 | 234 | 386 | 128 | 220 | 0 | 177/178 |
| W54 | #59 | `0194317` | 6,980 | 84.3% | +39 | 0 | 123 | 434 | 231 | 386 | 130 | 212 | 0 | 177/178 |
| W55 | #60 | `c410048` | 7,019 | 84.7% | +39 | 0 | 100 | 416 | 216 | 389 | 144 | 212 | 0 | 177/178 |

- **Known W50->W55 regressions flagged by `/back-on-track`:** `PG_ERR_OK` rose `129 -> 144 (+15)` (`constraints:608-627` & `foreign_key:54` `COMMENT ON CONSTRAINT`, `join:660` `FOR UPDATE` on join, `returning:101`/`with:1067` rule checks) and `SILENT_DIV` rose `382 -> 389 (+7)` (incl. `with:1367,1368,1370` identity columns stripped to `generated-expr nil`). Scheduled for immediate repair in Wave 56/57.
- **Note:** All PRs #32–#60 landed on `main` at `596edcd` (2027-01-02).

## Tier 2 — E-commerce Scaled Benchmark (`bench_ecommerce.py --scale 10`, parity PASS)

Values are `art/pg` throughput ratio (`ops/s`, higher is faster vs live PG 17.12). Note: single-run measurements subject to host contention; compare trends across waves.

| Workload | W50 (`c54b77b`) | W51 (`92a2df3`) | W52 (`d352203`) | W53 (`6a9dc42`) | W54 (`0194317` pre) | W55 (`c410048`) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| revenue_rollup | 1.284x | 1.086x | 1.379x | 1.446x | 1.446x | **1.902x** |
| cohort_funnel | 1.045x | 0.820x | 0.991x | 0.935x | 0.947x | **1.285x** |
| top_products_per_tenant | 1.091x | 1.114x | 1.189x | 1.095x | 0.971x | **1.127x** |
| unpaid_invoice_reconcile | 0.903x | 0.760x | 0.910x | 0.881x | 0.907x | 0.902x |
| double_entry_ledger_check | 0.506x | 0.584x | 0.663x | 0.534x | 0.493x | 0.681x |
| customer_ltv_ranking | 0.575x | 0.495x | 0.560x | 0.591x | 0.546x | 0.591x |
| point_lookup_tenant_status | 0.389x | 0.576x | 0.434x | 0.382x | 0.265x | 0.523x |
| order_fulfillment_tx | 0.356x | 0.392x | 0.439x | 0.415x | 0.382x | 0.441x |

- Raw JSON paths: `/fast/tmp/wave50-s10.json`, `/fast/tmp/wave51-s10.json`, `/fast/tmp/wave52-s10.json`, `/fast/tmp/wave53-s10.json`, `/fast/tmp/wave54-s10.json`, `/fast/tmp/wave55-s10.json`.
- **Stale / Not recently run:** `scale=50`, `oracles/gate_build.sh`, SQLite `sqllogictest` (`ASQL_DIALECT=sqlite`), `tests/test_shell.py`, `tests/test_pgwire_m4.py` (last SQLite/M4 runs Dec 30–31). Queued for Wave 56 verification.
