# arterial-sql Specification (Authoritative)

## 0. North Star & Completion Bar

`arterial-sql` has two ordered, mandatory phases. **Neither phase is complete until measured against its external authoritative oracle.**

1. **Phase 1 — 100% SQLite 3.53.1 Feature & Semantic Parity**
   - Full SQLite 3.53.1 SQL language, type affinity/coercion, collation, DDL, DML, views, triggers, CTEs, window functions, built-in functions (core, string, blob, math, date/time, JSON1), constraints, foreign keys, `STRICT`/`WITHOUT ROWID`/generated columns, `PRAGMA`/`EXPLAIN`/`VACUUM`/`REINDEX`/`ATTACH`/`DETACH`, virtual tables (`FTS5`, `R-Tree`), transactions, and multi-process WAL locking/durability.
   - **Authoritative Oracle:** The upstream SQLite `sqllogictest` corpus (`select1..5.test`, `evidence/`, `index/`, `random/` from mirror `gregrahn/sqllogictest`) differentially verified against live Python `sqlite3` 3.53.1, plus targeted tests for SQLite features outside `sqllogictest` (triggers, FTS5, R-Tree, multi-process locking, crash recovery, pgwire v3).
   - **Parity Exit Criteria:** Zero silent divergences (`SILENT_DIVERGENCE=0`), zero crashes (`CRASH=0`), zero unexpected runtime or syntax errors, and full coverage of SQLite 3.53.1 semantics (no remaining `0A000` refusals for SQLite features).
   - **Explicit Non-Equivalence:** Curated local suites (`tests/*.slt`, 94-probe deficit matrix) are **smoke and regression gates only**. Passing them never constitutes SQLite parity completion.

2. **Phase 2 — Performance Outcompetition vs SQLite 3.53.1**
   - Beat embedded SQLite 3.53.1 across bulk inserts, point lookups, range scans, and hash joins on **both** durability-matched disk modes (`journal_mode=WAL` and `journal_mode=DELETE` with `synchronous=FULL`) and `:memory:`.
   - Maintain or improve concurrent pgwire v3 throughput (QPS), tail latency (p50/p95/p99), and RSS/VmHWM memory footprint.
   - Track baselines and deltas in `results.json` (recording exact commit, compiler binary, SQLite version, and durability settings; never compare unlike durability modes silently).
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
