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
| W56 | #61 | `f79f805` | 7,028 | 84.8% | +9 | 3 | 90 | 427 | 213 | 386 | 137 | 211 | 0 | 177/178 |

- **W56 quality repairs (`back-on-track`):** `PG_ERR_OK` dropped `144 -> 137 (-7)` (`constraints` -10, `foreign_key` -1, `join` -1), `SILENT_DIV` dropped `389 -> 386 (-3)`, `0A000` dropped `100 -> 90 (-10, double digits!)`, `SQLSTATE_DIFF` `216 -> 213 (-3)`, `TX_DIFF` `212 -> 211 (-1)`. The 3 new `42601`s are `MOVE` (`subselect:922`) and `FETCH` (`transactions:385,400`) newly exposed after `DECLARE CURSOR` parsed.
- **Note:** All PRs #32–#60 landed on `main` at `596edcd` (2027-01-02); `SPEC.md` and `docs/BENCHMARKS.md` added at `d9acf22`.

## Tier 2 — E-commerce Scaled Benchmark (`bench_ecommerce.py --scale 10`, parity PASS)

Values are `art/pg` throughput ratio (`ops/s`, higher is faster vs live PG 17.12). Note: single-run measurements subject to host contention; compare trends across waves.

| Workload | W50 (`c54b77b`) | W51 (`92a2df3`) | W52 (`d352203`) | W53 (`6a9dc42`) | W54 (`0194317` pre) | W55 (`c410048`) | W56 (`d3ac7c4`) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| revenue_rollup | 1.284x | 1.086x | 1.379x | 1.446x | 1.446x | **1.902x** | 1.185x |
| cohort_funnel | 1.045x | 0.820x | 0.991x | 0.935x | 0.947x | **1.285x** | 0.867x |
| top_products_per_tenant | 1.091x | 1.114x | 1.189x | 1.095x | 0.971x | **1.127x** | 0.801x |
| unpaid_invoice_reconcile | 0.903x | 0.760x | 0.910x | 0.881x | 0.907x | 0.902x | 0.857x |
| double_entry_ledger_check | 0.506x | 0.584x | 0.663x | 0.534x | 0.493x | 0.681x | 0.514x |
| customer_ltv_ranking | 0.575x | 0.495x | 0.560x | 0.591x | 0.546x | 0.591x | 0.526x |
| point_lookup_tenant_status | 0.389x | 0.576x | 0.434x | 0.382x | 0.265x | 0.523x | 0.400x |
| order_fulfillment_tx | 0.356x | 0.392x | 0.439x | 0.415x | 0.382x | 0.441x | 0.355x |

- Raw JSON paths: `/fast/tmp/wave50-s10.json` through `/fast/tmp/wave56-s10.json`.
- **W56 `SPEC.md:153` non-regression gates (ALL PASS):** `oracles/gate_build.sh` PASS (0 warnings after `f79f805`), `tests/test_shell.py` 9/9 PASS, `tests/test_pgwire_m4.py` ALL CORE PASSED (FD leak 12->12, optional skips: psql/psycopg), `ASQL_DIALECT=sqlite oracles/gate_m1.sh` 90/90 PASS, `test_storage_m2.py` 3/3 PASS, `test_wal_crash_m3.py` 6/6 PASS.
- **Still pending / periodic:** `scale=50` ecommerce benchmark and full upstream SQLite `sqllogictest` sweep (last full sweep Dec 31).
