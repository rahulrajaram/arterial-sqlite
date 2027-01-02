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
| W57 | #62 | `0c70877` | 7,071 | 85.4% | +43 | 0 | 88 | 424 | 182 | 386 | 133 | 198 | 0 | 177/178 |
| W58 | #63 | `963532b` | 7,121 | 86.0% | +50 | 0 | 87 | 382 | 158 | 399 | 137 | 163 | 0 | 177/178 |
| W59 | #64 | `2ba1453` | 7,181 | 86.7% | +60 | 0 | 83 | 337 | 154 | 395 | 134 | 103 | 0 | 177/178 |
| W60 | #65 | `9f611aa` | 7,220 | 87.2% | +39 | 0 | 81 | 327 | 135 | 387 | 134 | 93 | 0 | 177/178 |
| W61 | #66 | `477b0db+` | 7,251 | 87.5% | +31 | 0 | 81 | 315 | 117 | 388 | 132 | 79 | 0 | 177/178 |
| W62 | #67 | `d739323+` | 7,271 | 87.8% | +20 | 0 | 81 | 298 | 114 | 388 | 132 | 79 | 0 | 177/178 |

- **W62 highlights (`feat/pg-wave62-batch`, 87.8%, zero regressions on ANY metric!):** S290 PG no-op `COMMIT`/`END`/`ROLLBACK` outside TX + deferrable `UNIQUE` replay under `:all-mode :deferred` (Astra r1 fix preventing false `23505` on `INITIALLY DEFERRED -> resolve -> SET CONSTRAINTS IMMEDIATE`); S291 `COMMIT/ROLLBACK AND CHAIN` `25P01` & `was-tx-active` hook guards, `*db-unique-deferrable*` list-buckets with `:kind`-scoped DROP and exported `pg-unique-constraint-deferrable-entries`, `inet->cidr` FK compat, fail-closed array element matching (`oid[]` vs `integer[]` `42804`), omitted parent PK `42704` (Astra r1 fixes); S292 parser fixes for `window:560,564`, `with:723`, `window:1113` (`42P20`), `transactions:54` (exact `0A000`), and honest `0A000` on `arrays:747`, `join:3477`, `subselect:471`, `window:550`. Suite wins: `transactions` **445 -> 461 (+16, 94.1%!)**, `window` **311 -> 315 (+4, 78.4%)**; `ART_RT` down `315 -> 298 (-17)`, `SQLSTATE_DIFF` down `117 -> 114 (-3)`.

- **W61 highlights (`feat/pg-wave61-batch`, 87.5%!):** S287 crisp `:order-by-using` `0A000` + `*db-unique-deferrable*` catalog (`engine-ddl-core.lisp`); S288 deferrable `UNIQUE`/`PK` runtime + `NULLS NOT DISTINCT` check (`constraints` **236 -> 250 (+14 MATCH, RT 44 -> 32, PG_ERR_OK 11 -> 9)**); S289 right-nested unparenthesized `JOIN` chains + inheritance `person*` star syntax (`join` **705 -> 719 (+14 MATCH, STATE_DIFF 27 -> 13)**, `select` **76 -> 78 (+2)**, `select_distinct` **73 -> 74 = 97.4%, STATE_DIFF 0**). `TX_DIFF` down to **79** (-132 since W56), `SQLSTATE_DIFF` down to **117** (-96 since W56).

- **W60 highlights (`feat/pg-wave60-batch`, zero regressions on ANY metric for 2nd wave straight!):** S284 `pg-identity.lisp` `INSERT`/`OVERRIDING` runtime wiring + S281 `40001` tests (`with` **231 -> 232, SILENT_DIV 36 -> 35**); S285 `ORDER BY ... USING <op>`, `(tbl.*).field`, and paren-join column alias lists (`select` **69 -> 76 (+7, STATE_DIFF 10 -> 3)**, `select_distinct_on` **5 -> 8 = 100%**, `select_distinct` **72 -> 73**, `join` **701 -> 705 (+4, 0A000 7 -> 5)**); S286 FK `42804`/`42830`/`42703` + explicit `*fk-validation-child-temp-p*` (`foreign_key` **963 -> 975 (+12, STATE_DIFF 35 -> 29, ART_RT 100 -> 94)**); `pgwire` `COMMIT AND CHAIN` on aborted TX (`transactions` **434 -> 445 (+11, 90.8%, SILENT_DIV 9 -> 2)**). `TX_DIFF` broke into double digits (**93**), `delete` (10/10) and `select_distinct_on` (8/8) are both **100%**.

- **W59 highlights (`feat/pg-wave59-batch`, EVERY metric improved!):** S281 PG failed-`COMMIT` auto-rollback on class-23/`40001` errors + `ParameterStatus` ordering + `BEGIN DEFERRABLE` (`foreign_key` **916 -> 963 (+47 MATCH, ART_RT 140 -> 100, TX_DIFF 88 -> 28, STATE_DIFF 39 -> 35, PG_ERR_OK 77 -> 74)**; `transactions` **427 -> 434 (+7 MATCH, SILENT_DIV 16 -> 9)**); S282 `INSERT ... OVERRIDING {SYSTEM|USER} VALUE` + `SET SESSION CHARACTERISTICS` `DEFERRABLE` fix; S283 `pg-identity.lisp` DDL/TX wiring (`with` **225 -> 231 (+6 MATCH, 0A000 12 -> 8, ART_RT 20 -> 15)**). `TX_DIFF` dropped **-60** (163 -> 103)!

- **W58 highlights (`feat/pg-wave58-batch`, crossed 86.0%!):** S277 combined `SET TRANSACTION` modes + `COMMIT/ROLLBACK AND CHAIN` + user-agg in-call `ORDER BY` (`transactions` **391 -> 427 (+36 MATCH, ART_RT 71 -> 36, STATE_DIFF 19 -> 5, 0A000 2 -> 1)**; `aggregates` **434 -> 441 (+7 MATCH, STATE_DIFF 28 -> 18)**); S278 new focused module `src/exec/pg-identity.lisp` (`GENERATED AS IDENTITY`, ready for DDL/INSERT wiring); S280 `tx-replay-into-shared` deferred FK fix (`foreign_key` **909 -> 916 (+7 MATCH, ART_RT 147 -> 140, TX_DIFF 95 -> 88)**). Honesty note: unblocking `transactions:63` exposed +13 `SILENT_DIV` (`SHOW transaction_read_only` / savepoint tx-mode scoping) and `aggregates:716,724,731` added +3 `PG_ERR_OK` (`CREATE VIEW` missing function check).

- **W57 highlights (`feat/pg-wave57-batch`):** New focused module `src/exec/pg-cursors.lisp` (`DECLARE`/`FETCH`/`MOVE`/`CLOSE` with DECLARE-time snapshot, position-aware `NO SCROLL`, monotonic `id` + `WITH HOLD` across `COMMIT -> BEGIN`, optimistic generation CAS, savepoint/rollback hooks, F4 surviving-def rebind; `DECLARE` excluded from `tx-replayable-p` fixing `subselect:925` `25P01`); `ON CONFLICT ON CONSTRAINT` + `UNIQUE NULLS NOT DISTINCT` `DO UPDATE` (Astra r2 CLEAN); parenthesized non-USING join aliases (`join` +24 MATCH / -25 STATE_DIFF, `transactions` +15 MATCH, `subselect` +4 MATCH). `42601` back to **0**, `TX_DIFF` broke below 200 (**198**), `STATE_DIFF` dropped **213 -> 182 (-31)**.

- **W56 quality repairs (`back-on-track`):** `PG_ERR_OK` dropped `144 -> 137 (-7)` (`constraints` -10, `foreign_key` -1, `join` -1), `SILENT_DIV` dropped `389 -> 386 (-3)`, `0A000` dropped `100 -> 90 (-10, double digits!)`, `SQLSTATE_DIFF` `216 -> 213 (-3)`, `TX_DIFF` `212 -> 211 (-1)`. The 3 new `42601`s are `MOVE` (`subselect:922`) and `FETCH` (`transactions:385,400`) newly exposed after `DECLARE CURSOR` parsed.
- **Note:** All PRs #32–#60 landed on `main` at `596edcd` (2027-01-02); `SPEC.md` and `docs/BENCHMARKS.md` added at `d9acf22`.

## Tier 2 — E-commerce Scaled Benchmark (`bench_ecommerce.py --scale 10`, parity PASS)

Values are `art/pg` throughput ratio (`ops/s`, higher is faster vs live PG 17.12). Note: single-run measurements subject to host contention; compare trends across waves.

| Workload | W50 (`c54b77b`) | W51 (`92a2df3`) | W52 (`d352203`) | W53 (`6a9dc42`) | W54 (`0194317` pre) | W55 (`c410048`) | W56 (`d3ac7c4`) | W57 (`5b3e8a7`) | W58 (`22733ba`) | W59 (`dfd3c4d+`) | W60 (`d41f18c+`) | W61 (`477b0db+`) | W62 (`d739323+`) |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| revenue_rollup | 1.284x | 1.086x | 1.379x | 1.446x | 1.446x | **1.902x** | 1.185x | 1.200x | 1.597x | 1.329x | 1.180x | 1.332x | 1.387x |
| cohort_funnel | 1.045x | 0.820x | 0.991x | 0.935x | 0.947x | 1.285x | 0.867x | 0.504x | **1.524x** | 1.005x | 0.831x | 1.108x | 0.912x |
| top_products_per_tenant | 1.091x | 1.114x | 1.189x | 1.095x | 0.971x | **1.127x** | 0.801x | 0.903x | 0.956x | 1.055x | 0.894x | 0.830x | 0.959x |
| unpaid_invoice_reconcile | 0.903x | 0.760x | 0.910x | 0.881x | 0.907x | 0.902x | 0.857x | 0.977x | **1.044x** | 0.878x | 0.691x | 0.864x | 0.870x |
| double_entry_ledger_check | 0.506x | 0.584x | 0.663x | 0.534x | 0.493x | 0.681x | 0.514x | 0.670x | 0.546x | **0.691x** | 0.492x | 0.508x | 0.580x |
| customer_ltv_ranking | 0.575x | 0.495x | 0.560x | 0.591x | 0.546x | 0.591x | 0.526x | 0.460x | **0.719x** | 0.647x | 0.669x | 0.479x | 0.636x |
| point_lookup_tenant_status | 0.389x | **0.576x** | 0.434x | 0.382x | 0.265x | 0.523x | 0.400x | 0.509x | 0.374x | 0.435x | 0.429x | 0.325x | 0.474x |
| order_fulfillment_tx | 0.356x | 0.392x | 0.439x | 0.415x | 0.382x | 0.441x | 0.355x | **0.465x** | 0.324x | 0.385x | 0.316x | 0.362x | 0.451x |

- Raw JSON paths: `/fast/tmp/wave50-s10.json` through `/fast/tmp/wave62-s10.json`.
- **W62 `SPEC.md:153` non-regression gates (ALL PASS):** `oracles/gate_build.sh` PASS (0 warnings, 14 non-FFI dup defuns), W62 unit 14/14 PASS, `tests/test_shell.py` 9/9 PASS, `tests/test_pgwire_m4.py` ALL CORE PASSED (FD leak 12->12, optional skips: psql/psycopg), `ASQL_DIALECT=sqlite oracles/gate_m1.sh` 90/90 PASS, `test_storage_m2.py` 3/3 PASS, `test_wal_crash_m3.py` 6/6 PASS, `test_pg_complex_workloads.py` 177/178 PASS (XFAIL=1 `s12_25`, XPASS=0, CRASH=0).

### Scale=50 Baseline (`bench_ecommerce.py --scale 50`, ~57k rows, parity PASS)

| Workload | W56 (`734790c`, `/fast/tmp/wave56-s50.json`) | art p50 ms | pg p50 ms |
| --- | ---: | ---: | ---: |
| revenue_rollup | **1.033x** | 28.727 | 30.100 |
| cohort_funnel | **1.003x** | 5.010 | 4.697 |
| customer_ltv_ranking | 0.523x | 14.151 | 7.031 |
| unpaid_invoice_reconcile | 0.494x | 7.352 | 4.491 |
| top_products_per_tenant | 0.408x | 25.279 | 11.708 |
| double_entry_ledger_check | 0.297x | 24.900 | 6.755 |
| point_lookup_tenant_status | 0.246x | 0.989 | 0.252 |
| order_fulfillment_tx | 0.099x | 6.144 | 0.783 |

- **Optimization targets at scale=50:** `order_fulfillment_tx` (0.099x), `point_lookup_tenant_status` (0.246x), `double_entry_ledger_check` (0.297x), `top_products_per_tenant` (0.408x).
- **Still pending / periodic:** Full upstream SQLite `sqllogictest` sweep (last full sweep Dec 31).
