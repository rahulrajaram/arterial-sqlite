# arterial-sql Specification (Authoritative)

## 0. North Star & Completion Bar

`arterial-sql` has two ordered, mandatory phases. **Neither phase is complete until measured against its external authoritative oracle.**

1. **Phase 1 — 100% SQLite 3.53.1 Feature & Semantic Parity**
   - Full SQLite 3.53.1 SQL language, type affinity/coercion, collation, DDL, DML, views, triggers, CTEs, window functions, built-in functions (core, string, blob, math, date/time, JSON1), constraints, foreign keys, `STRICT`/`WITHOUT ROWID`/generated columns, `PRAGMA`/`EXPLAIN`/`VACUUM`/`REINDEX`/`ATTACH`/`DETACH`, virtual tables (`FTS5`, `R-Tree`), transactions, and multi-process WAL locking/durability.
   - **Authoritative Oracle:** The upstream SQLite `sqllogictest` corpus (`select1..5.test`, `evidence/`, `index/`, `random/` from mirror `gregrahn/sqllogictest`) differentially verified against live Python `sqlite3` 3.53.1, plus targeted tests for SQLite features outside `sqllogictest` (triggers, FTS5, R-Tree, multi-process locking, crash recovery, pgwire v3).
   - **Parity Exit Criteria:** Zero silent divergences (`SILENT_DIVERGENCE=0`), zero crashes (`CRASH=0`), zero unexpected runtime or syntax errors, and full coverage of SQLite 3.53.1 semantics (no remaining `0A000` refusals for SQLite features).
   - **Explicit Non-Equivalence:** Curated local suites (`tests/*.slt`, 94-probe deficit matrix) are **smoke and regression gates only**. Passing them never constitutes SQLite parity completion.

2. **Phase 2 — Performance Outcompetition vs SQLite 3.53.1 (SQLite Dialect Mode)**
   - Secondary compatibility/floor target for `ASQL_DIALECT=sqlite`: compare against embedded SQLite 3.53.1 across bulk inserts, point lookups, range scans, and hash joins on matched durability modes (`journal_mode=WAL` / `DELETE` with `synchronous=FULL`) and `:memory:`.
   - For the default `ASQL_DIALECT=pg` mode, **PostgreSQL 17.12 (over TCP loopback pgwire with matched `fsync=on, synchronous_commit=on`) is the primary performance benchmark** (see §6.5). SQLite is an optional embedded reference (`--with-sqlite`), never the primary yardstick for a networked pgwire server.
   - Track baselines and deltas in `results.json` (recording exact commit, compiler binary, reference engine version, and durability settings; never compare unlike durability modes silently).
   - Performance work that unblocks development or testing speed (e.g., fixing `O(N²)` regressions) is permitted during Phase 1; dedicated outcompetition tuning follows Phase 1 parity.

---

## 1. SQL Language & Semantics (SQLite 3.53.1 Parity Target)

- **Types & Affinity:** `NULL`, `INTEGER` (signed 64-bit), `REAL` (IEEE-754 double), `TEXT` (UTF-8 string), `BLOB` (byte vector); SQLite dynamic typing and column type affinity (`INTEGER`, `TEXT`, `BLOB`, `REAL`, `NUMERIC`), plus `STRICT` table enforcement.
- **DDL:**
  - `CREATE [TEMP|TEMPORARY] TABLE [IF NOT EXISTS]` with column/table constraints (`PRIMARY KEY [AUTOINCREMENT]`, `NOT NULL`, `UNIQUE`, `CHECK`, `DEFAULT`, `COLLATE`, `REFERENCES ... ON DELETE/UPDATE ... [DEFERRABLE INITIALLY DEFERRED/IMMEDIATE]`, `GENERATED ALWAYS AS ... [STORED|VIRTUAL]`, composite PK/UNIQUE), `WITHOUT ROWID`, `STRICT`, `CREATE TABLE ... AS SELECT`.
  - `DROP TABLE [IF EXISTS]`, `ALTER TABLE` (`RENAME TO`, `RENAME COLUMN`, `ADD COLUMN`, `DROP COLUMN` with SQLite constraint/FK/index/view/trigger checks).
  - `CREATE [UNIQUE] INDEX [IF NOT EXISTS]` (single, composite, partial `WHERE`, expression indexes, `COLLATE`), `DROP INDEX [IF EXISTS]`.
  - `CREATE [TEMP|TEMPORARY] VIEW`, `DROP VIEW`, `CREATE [TEMP|TEMPORARY] TRIGGER` (`BEFORE`/`AFTER`/`INSTEAD OF`, `INSERT`/`UPDATE [OF cols]`/`DELETE`, `FOR EACH ROW`, `WHEN`, `NEW`/`OLD`, `RAISE(...)`, recursion limit), `DROP TRIGGER`.
  - Virtual tables: `FTS5` and `R-Tree` (matching SQLite syntax and query semantics).
- **DML:**
  - `INSERT [OR ABORT|FAIL|IGNORE|REPLACE|ROLLBACK] INTO ... VALUES / SELECT / DEFAULT VALUES`, `REPLACE INTO`, `ON CONFLICT (...) DO NOTHING | DO UPDATE SET ... [WHERE ...]` (`excluded.<col>`), `RETURNING`.
  - `UPDATE [OR ...] ... SET ... [FROM ...] [WHERE ...] [RETURNING ...]`, `DELETE FROM ... [WHERE ...] [RETURNING ...]`.
  - `SELECT [DISTINCT|ALL] ... [FROM ...] [WHERE ...] [GROUP BY ...] [HAVING ...] [WINDOW ...] [UNION [ALL] | INTERSECT | EXCEPT ...] [ORDER BY ...] [LIMIT n [OFFSET m]]`.
  - Standalone `VALUES (...), (...)`, CTEs (`WITH [RECURSIVE]`), correlated and uncorrelated subqueries (`IN`, `EXISTS`, scalar, row-value comparisons).
- **Joins:** Comma join, `CROSS JOIN`, `[INNER] JOIN`, `LEFT [OUTER] JOIN`, `RIGHT [OUTER] JOIN`, `FULL [OUTER] JOIN`, `NATURAL [LEFT|RIGHT|FULL] JOIN`, `ON`, `USING`.
- **Expressions & 3VL:**
  - Arithmetic (`+`, `-`, `*`, `/`, `%`, unary `-`/`+`), bitwise (`&`, `|`, `~`, `<<`, `>>`), concat (`||`), JSON extract (`->`, `->>`).
  - Comparisons (`=`, `==`, `!=`, `<>`, `<`, `<=`, `>`, `>=`) yielding `NULL` if either operand is `NULL`.
  - `IS [NOT] NULL`, `IS [NOT]`, `IS [NOT] DISTINCT FROM`, `BETWEEN`, `[NOT] IN (list | subquery | table)`, `[NOT] LIKE` (optional `ESCAPE`), `[NOT] GLOB`, `[NOT] REGEXP`/`MATCH`, `[NOT] EXISTS`, `COLLATE`.
  - Boolean logic (`AND`, `OR`, `NOT`) under strict SQL three-valued logic (`TRUE`, `FALSE`, `NULL`).
  - `CASE WHEN ... THEN ... [ELSE ...] END`, `CASE expr WHEN ... END`, `CAST(expr AS type)`.
- **Built-in Functions:**
  - Core/scalar: `COALESCE`, `IFNULL`, `NULLIF`, `IIF`, `ABS`, `LENGTH`, `OCTET_LENGTH`, `CHAR_LENGTH`, `LOWER`, `UPPER`, `TRIM`/`LTRIM`/`RTRIM`, `SUBSTR`/`SUBSTRING`, `REPLACE`, `INSTR`, `HEX`, `UNHEX`, `UNICODE`, `CHAR`, `PRINTF`/`FORMAT`, `TYPEOF`, `ZEROBLOB`, `QUOTE`, `RANDOM`, `RANDOMBLOB`, `TOTAL_CHANGES`, `CHANGES`, `LAST_INSERT_ROWID`, `SQLITE_VERSION`, `LIKE`, `GLOB`.
  - Math: `ROUND`, `SQRT`, `FLOOR`, `CEIL`/`CEILING`, `SIGN`, `MOD`, `POW`/`POWER`, `EXP`, `LN`, `LOG`/`LOG10`/`LOG2`, `SIN`/`COS`/`TAN`/`ASIN`/`ACOS`/`ATAN`/`ATAN2`, `PI`, `RADIANS`/`DEGREES`, `TRUNC`.
  - Aggregates: `COUNT(*)`, `COUNT(expr)`, `COUNT(DISTINCT expr)`, `SUM`, `TOTAL`, `AVG`, `MIN`, `MAX`, `GROUP_CONCAT`/`STRING_AGG` (with `FILTER (WHERE ...)` and `DISTINCT`).
  - Window functions: `OVER ([PARTITION BY ...] [ORDER BY ...] [ROWS|RANGE|GROUPS BETWEEN ...])`, `ROW_NUMBER`, `RANK`, `DENSE_RANK`, `NTILE`, `PERCENT_RANK`, `CUME_DIST`, `LAG`, `LEAD`, `FIRST_VALUE`, `LAST_VALUE`, `NTH_VALUE`, and aggregate window frames.
  - Date/Time: `DATE`, `TIME`, `DATETIME`, `JULIANDAY`, `UNIXEPOCH`, `STRFTIME`, `TIMEDIFF`, with full SQLite modifiers.
  - JSON1: `JSON`, `JSON_ARRAY`, `JSON_OBJECT`, `JSON_EXTRACT`, `JSON_TYPE`, `JSON_VALID`, `JSON_ARRAY_LENGTH`, `JSON_SET`, `JSON_INSERT`, `JSON_REPLACE`, `JSON_REMOVE`, `JSON_PATCH`, `JSON_EACH`, `JSON_TREE`, `JSON_GROUP_ARRAY`, `JSON_GROUP_OBJECT`.
- **Admin & Introspection:** `PRAGMA` (`table_info`, `table_xinfo`, `index_list`, `index_info`, `foreign_keys`, `foreign_key_check`, `integrity_check`, `user_version`, `journal_mode`, `synchronous`, `cache_size`, `busy_timeout`, `encoding`, `database_list`, etc.), `EXPLAIN`, `EXPLAIN QUERY PLAN`, `VACUUM`, `REINDEX`, `ANALYZE`, `ATTACH DATABASE`, `DETACH DATABASE`.
- **Transactions:** `BEGIN [DEFERRED|IMMEDIATE|EXCLUSIVE] [TRANSACTION]`, `COMMIT`/`END [TRANSACTION]`, `ROLLBACK [TRANSACTION]`, `SAVEPOINT name`, `RELEASE [SAVEPOINT] name`, `ROLLBACK [TRANSACTION] TO [SAVEPOINT] name`.
- **Ordering:** `NULL` sorts smallest (`NULLS FIRST` default for `ASC`, `NULLS LAST` default for `DESC`, matching SQLite). Type sort rank: `NULL < numeric (INTEGER/REAL compared numerically) < TEXT (UTF-8 / collation) < BLOB (byte lexicographic)`.
- **Loud Refusal:** Unimplemented syntax/features MUST signal `sql-unsupported-error` (exit 3 in CLI, `ErrorResponse` SQLSTATE `0A000` in pgwire) — never silently return wrong results. Runtime errors signal `sql-runtime-error` (exit 1, SQLSTATE `XX000`/`22000`/`23505`/`42P01`). Syntax errors signal `sql-syntax-error` (SQLSTATE `42601`).

## 2. Storage & Indexing

- Fixed **4096-byte** pages in `(unsigned-byte 8)` octet vectors.
- Header/meta page 0 with magic bytes, format version, page count, catalog root page, free-list head, and CRC32.
- Buffer pool with configurable capacity (`ASQL_BUFFER_PAGES`, default 256), pin counts, dirty tracking, and clock/LRU eviction.
- Slotted-page heap for row storage; persistent B+tree primary/secondary indexes supporting point lookup, range scan, insert, delete, and page splits.
- Exact typed binary tuple encoding (`NULL`, i64 little-endian, f64 IEEE-754 bits, UTF-8 byte length + bytes, BLOB byte length + bytes).
- **Modularity & Hygiene:** New SQL/storage/exec subsystems live in focused modules rather than expanding `src/exec/engine.lisp` or `src/exec/operators.lisp`. Duplicate shadowed `defun`s are forbidden.

## 3. WAL, Transactions, and Crash Recovery

- Separate `<db>.wal` file with framed records: magic (`"AWAL"`), version (`u8` = 1), LSN (`u64`), tx_id (`u64`), record_type (`u8`: `BEGIN`=1, `PAGE_BEFORE`=2, `PAGE_AFTER`=3, `COMMIT`=4, `ABORT`=5, `CHECKPOINT`=6, `ROW_PATCH`=7), page_id (`u32`), payload_len (`u32`), payload, **CRC32 (u32)** over header + payload.
- Compact `ROW_PATCH` records (type 7) carry `[u16le off, u16le len, bytes]` (up to 512 bytes) for single-page updates instead of full 4096-byte page images.
- WAL pre-allocation (Arterial): extends `<db>.wal` in **256 KiB** zero-written chunks so appends overwrite already-allocated blocks instead of extending EOF on every commit. Trailing zeros are ignored as a retired tail during crash recovery and trimmed on clean close.
- Write-ahead rule: WAL record(s) flushed and `fsync`ed before modified data pages are evicted or checkpointed.
- Commit durability: `COMMIT` record appended and `fsync`ed before commit acknowledgment is returned to caller.
- Recovery on open: scan WAL sequentially verifying CRC32 on every record.
  - Truncated trailing partial frame or trailing zero-written pre-allocation tail at EOF is ignored safely; **bit-flip/checksum mismatch** inside a complete record signals `wal-corrupt-error` loudly (exit 2).
  - Redo all `PAGE_AFTER` and `ROW_PATCH` records from committed transactions (since last completed checkpoint) in LSN order; undo `PAGE_BEFORE` records from uncommitted transactions in reverse LSN order.
- Savepoints track undo marks within an active transaction and restore modified pages/catalog cleanly on `ROLLBACK TO`.
- Multi-process locking parity (`busy_timeout`, reader/writer coordination across OS processes on the same DB file) for Phase 1.
- Top-level CL conditions and restarts (`abort-transaction`, `rollback-to-savepoint`, `continue`).

## 4. PostgreSQL v3 Wire Protocol (pgwire) & Server

- Multi-worker TCP server using `SO_REUSEPORT` (`arterial:tcp-listen :reuseport t`) and `io_uring` (`uring-open`, `uring-enable-fixed-files`, `uring-exec-batch`, `uring-buf-count4`, coalesced response buffers, start/end buffer cursors).
- Launch with `ulimit -n 65536` when fixed-file ring slots exceed 1024.
- Supports SSLRequest (`80877103`) returning `'N'`, StartupMessage (`196608`) with `AuthenticationOk` (`trust` auth), `ParameterStatus` (`server_version`, `client_encoding=UTF8`, `standard_conforming_strings=on`), `BackendKeyData`, `ReadyForQuery` (`'I'`/`'T'`/`'E'`).
- Simple query protocol (`'Q'`): handles single or multi-statement SQL strings, emits `RowDescription`, `DataRow` (text format), `CommandComplete`, `EmptyQueryResponse`, `ErrorResponse`, `ReadyForQuery`.
- Extended query protocol (`'P'`, `'B'`, `'D'`, `'E'`, `'S'`, `'C'`, `'H'`): named/unnamed prepared statements and portals, `$1..$n` parameter substitution, `ParseComplete`, `BindComplete`, `ParameterDescription`, `RowDescription`, `NoData`, `DataRow`, `CommandComplete`, `CloseComplete`, `ErrorResponse`, `ReadyForQuery`, pipelining across multiple messages in a single TCP read.
- Partial reads/writes handled via per-connection read/write buffers and cursor offsets.
- Malformed frames, oversize length headers (>16 MiB), unknown message types, or SQL errors emit `ErrorResponse` (and recover cleanly on `Sync` or close on fatal framing error) — **never** crash the worker.
- Graceful shutdown on `SIGTERM`/`SIGINT` and clean socket/ring FD teardown with zero FD leaks.

## 5. Exit Codes & CLI Output Contract

- `ASQL_MODE=shell`: interactive SQL REPL (`arterial-sql> ` prompt, `          ...> ` continuation prompt for multi-line statements terminated by `;` outside single-quoted string literals), dot commands (`.help`, `.tables`, `.schema [TABLE]`, `.mode [list|tabs|csv]`, `.quit`, `.exit`), unknown-command and SQL error reporting on stderr keeping the session open until EOF or `.quit`/`.exit`. Standalone launcher `bin/arterial-sql [OPTIONS] [DB_PATH]` wraps `shell`, `-c/--command` (`eval`), `--memory`, `--version`, and `--help`.
- `ASQL_MODE=eval`: executes `ASQL_SQL` (or stdin) and prints rows tab-separated (`\N` for `NULL`, `0x...` hex for `BLOB`), or `ERROR: ...` on stderr with exit `1`/`2`/`3`.
- `ASQL_MODE=slt`: persistent interactive protocol reading framed requests on stdin and responding on stdout for fast `sqllogictest` execution (or one-shot mode).
- `ASQL_MODE=server`: binds `ASQL_HOST:ASQL_PORT`, prints `READY <port>\n` (flushed) to stdout once listeners are bound, serves pgwire v3 until signal.
- `ASQL_MODE=recover`: opens `ASQL_DB`, runs WAL recovery, prints `RECOVERED ok=<n_tx>\n` (or fails with exit `2` on WAL corruption).

---

## 6. Phase 3 — PostgreSQL v3 Parity Contract & Acceptance Criteria (Ratified)

Phase 3 extends `arterial-sql` from SQLite 3.53.1 SQL parity + minimal `pgwire` v3 to full PostgreSQL v3 wire, catalog, SQL dialect, and WAL-style snapshot MVCC parity.

### 6.1 Dialect Separation & Default Flip

- A runtime dialect selector (`*sql-dialect*` / `ASQL_DIALECT`, values `sqlite` and `pg`) separates PostgreSQL semantics from SQLite 3.53.1 semantics so Phase 1 never regresses.
- `ASQL_DIALECT=pg` is now the **default** dialect, with `ASQL_DIALECT=sqlite` permanently retained for 100% SQLite 3.53.1 parity. All four Phase 1 non-regression gates (`oracles/gate_build.sh`, SQLite `sqllogictest`, `tests/test_shell.py`, `tests/test_pgwire_m4.py`) remain required checkpoints alongside PostgreSQL 17.12 verification.

### 6.2 Wave 1 — Wire, Catalog, SQL & Strict Semantics (Required Exit Bar)

1. **Wire Protocol (pgwire v3):**
   - Reply `'N'` to `GSSENCRequest` (`#x04d21630`) and `SSLRequest` (`#x04d2162f`).
   - Parse and retain startup parameters (`user`, `database`, `application_name`, `options`) on the connection session.
   - Emit full standard `ParameterStatus` set (`server_version`, `server_encoding`, `client_encoding`, `DateStyle`, `TimeZone`, `integer_datetimes`, `standard_conforming_strings`, `is_superuser`, `session_authorization`, `intervalstyle`, `default_transaction_read_only`, `application_name`) and send updates after `SET`/`RESET`.
   - Honor `Execute` `max_rows` and emit `PortalSuspended` (`'s'`) on partial fetches.
   - Parse parameter type OIDs in `Parse` (`'P'`) and preserve explicit text parameters (for example `"00123"` stays text, never coerced to integer).
   - Emit accurate `RowDescription` type OIDs (`bool=16`, `bytea=17`, `int8=20`, `int2=21`, `int4=23`, `text=25`, `float8=701`/`float4=700`, `numeric=1700`, `date=1082`, `timestamp=1114`, `timestamptz=1184`) and avoid false `NoData` on `Describe 'S'` for `SELECT *` and compound expressions.
   - Track transaction error state (`ReadyForQuery` `'I'` -> `'T'` -> `'E'` on error inside `BEGIN ... COMMIT` -> `'I'` on `ROLLBACK`).
2. **Catalog & Introspection:**
   - Expand `pg_catalog.pg_type` and `pg_catalog.pg_class` with standard columns and **stable OIDs** per table/index (independent of alphabetical sort order).
   - Add `pg_attribute`, `pg_database`, `pg_settings`, `pg_index`, `pg_constraint`, `pg_attrdef`, `pg_proc`, `pg_roles`/`pg_user`, `pg_tables`, `pg_views`, `pg_indexes`, and `pg_description`.
   - Add `information_schema`: `schemata`, `tables`, `columns`, `views`, `table_constraints`, `key_column_usage`.
   - Add introspection functions: `current_database()`, `current_user`, `session_user`, `current_schemas(bool)`, `pg_backend_pid()`, `pg_is_in_recovery()`, `pg_table_is_visible(oid)`, `format_type(oid, typmod)`, `pg_get_userbyid(oid)`, `obj_description(...)`, `col_description(...)`.
3. **PostgreSQL SQL Dialect (`ASQL_DIALECT=pg`):**
   - Syntax: `::` cast operator, `ILIKE`/`NOT ILIKE`, `E'...'` escape strings, `$$...$$` dollar-quoted strings, multi-word type names (`double precision`, `character varying`, `timestamp [with|without time zone]`), `DISTINCT ON (...)`, `LATERAL`, `SERIAL`/`BIGSERIAL`/`SMALLSERIAL`.
   - Semantics: case-sensitive `LIKE` (case-insensitive `ILIKE`), divide-by-zero raises SQLSTATE `22012`, invalid cast input raises SQLSTATE `22P02`, quoted identifiers preserve case, and strict column typing bypasses SQLite manifest affinity.

### 6.3 Wave 2 — Extended Protocol & Concurrency

- Binary format encode/decode for core OIDs (`bool`, `int2`, `int4`, `int8`, `float4`, `float8`, `text`, `bytea`).
- `CancelRequest` (`#x04d2162e`) with cooperative query cancellation keyed by `(pid, secret)`.
- `COPY ... FROM/TO STDIN/STDOUT` wire state machine (`'G'`, `'H'`, `'d'`, `'c'`, `'f'`).
- `LISTEN`/`NOTIFY`/`UNLISTEN` server-wide channel hub emitting `NotificationResponse` (`'A'`).
- Optional SCRAM-SHA-256 authentication (default remains `trust` for local/dev parity).
- **MVCC (WAL-style snapshot isolation first):** Concurrent snapshot readers + single writer serialized on `.wlock`, keeping flat tuple encoding, `ROW_PATCH` (type 7), 256 KiB WAL pre-allocation, and crash recovery intact. Multi-writer Snapshot Isolation with row-level conflict detection follows in a later phase after Wave 1/2 parity.
- **Optional single-node Serializable isolation (future Phase 3+/4):** CockroachDB-style serializable semantics (`40001` retryable aborts via read/write-set conflict checks or SSI rw-antidependency tracking) can layer cleanly onto snapshot MVCC once Wave 2 lands. Distributed consensus (Raft, HLC, multi-node range sharding) is explicitly out of scope for Phase 3.

### 6.4 Authoritative Oracle & Tiered Evaluation Ladder

- **Reference Engine:** PostgreSQL 17.12 (live server over TCP loopback pgwire).
- **Explicit Non-Equivalence:** Curated local golden suites (`core_golden.json`, `wave2_golden.json`, `wave3_golden.json`, `wave4_golden.json`, `ecommerce_golden.json` — 165 queries total) are **Tier 0 smoke and CI regression gates only**. Passing 165/165 **never** constitutes full PostgreSQL 17 parity.
- **Three-tier verification:**
  1. **Tier 0 — Hermetic CI smoke gates:** Pinned golden transcripts generated from real PostgreSQL 17.12 (with input SHA-256 and PG version metadata) replayed via `tests/pg_oracle.py` and `oracles/gate_pg_oracle.sh`, asserting exact column counts, names, mapped type OIDs, values/NULLs, 5-char SQLSTATE codes, and `ReadyForQuery` transitions.
  2. **Tier 1 — Upstream PostgreSQL 17.12 regression corpus (`src/test/regress/sql/`):** Differential replay via `tests/pg_regress_diff.py` across the official upstream suites (24 core SQL suites, 21,909 lines: `boolean`, `int8`, `float8`, `strings`, `select`, `select_distinct`, `select_distinct_on`, `join`, `aggregates`, `window`, `with`, `subselect`, `union`, `case`, `insert_conflict`, `update`, `delete`, `returning`, `constraints`, `foreign_key`, `transactions`, `json`, `jsonb`, `arrays`), stored externally with a SHA-256 manifest. Every statement is executed side-by-side against live PostgreSQL 17.12 and `arterial-sql` and classified strictly into:
     - `MATCH` (exact columns, rows/NULLs, or matching SQLSTATE on error)
     - `SILENT_DIVERGENCE` (both succeed, rows/columns differ — **highest severity**, must drive to 0!)
     - `ART_ERROR_PG_OK` / `PG_ERROR_ART_OK` (error asymmetry; `PG_ERROR_ART_OK` is a constraint/validation bug!)
     - `SQLSTATE_DIFF` (both error, different 5-char SQLSTATE)
     - `UNSUPPORTED_0A000` (loudly refused unimplemented feature)
     - `SYNTAX_42601` (parser gap)
     - `CRASH` (server crash/disconnect — must be 0!)
  3. **Tier 2 — Live client & concurrency verification:** Real `psql` / `psycopg3` checks where available (explicitly reported when skipped — never counted as pass) plus multi-session SSI/MVCC conflict drills (`40001` retryable aborts) and WAL crash recovery (`tests/test_wal_crash_m3.py`).
- **Parity Exit Criteria (Phase 3 complete):** Zero crashes (`CRASH=0`), zero silent divergences (`SILENT_DIVERGENCE=0`), zero `PG_ERROR_ART_OK` validation gaps on supported DDL/types, and tracked coverage across all 24 upstream `src/test/regress/sql/` suites (with any intentional exclusions documented explicitly, e.g., `CREATE RULE`, custom C operators, `pg_stat_*` internals).
- **Anti-echo & negative controls:** Golden transcripts must originate from PostgreSQL 17, never frozen `arterial-sql` output. Every oracle change must verify failure on a planted defect (wrong value, wrong SQLSTATE, broken `'E'` tx transition).
- **Non-regression:** Every batch must keep `oracles/gate_build.sh`, SQLite `sqllogictest` (`ASQL_DIALECT=sqlite`), `tests/test_shell.py`, `tests/test_wal_crash_m3.py`, and `tests/test_pgwire_m4.py` 100% green.
- **Review cadence:** Consolidated wave-batch PRs (targeting ~2,000–3,500 lines per batch, kept strictly file-disjoint and stacked cleanly on `main` when possible) merged bottom-up without blocking on async GitHub reviews; high-risk storage/WAL/MVCC/DDL/trigger/security slices undergo blocking independent Astra (`gpt-6.3-astra`, `medium`) static diff audits before merge. New PostgreSQL subsystems should live in focused modules under `src/exec/` rather than further expanding `src/exec/engine-ddl-core.lisp`.

### 6.5 Phase 3 Performance Target vs PostgreSQL 17.12

- **Primary Benchmark:** Live PostgreSQL 17.12 over TCP loopback pgwire (`fsync=on`, `synchronous_commit=on`) vs `arterial-sql` (`ASQL_DIALECT=pg`, default durable `sync-mode=2`), using identical schema, PRNG-seeded data, and queries (`tests/bench_ecommerce.py` at `scale=10` [~11k rows] and `scale=50` [~57k rows]).
- **Secondary Reference (Optional):** Tuned embedded SQLite 3.53.1 (`--with-sqlite`) for raw single-node engine floor and Phase 2 compatibility tracking only.
- **Reporting Hygiene:** Always report median (`p50`), tail (`p95`), and wall-clock mean throughput (`ops/s`) separately, check row-count parity on every workload, and record exact host/disk contention context (never extrapolate a single noisy run without a paired same-minute A/B).
