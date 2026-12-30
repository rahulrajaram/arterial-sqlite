# arterial-sql Specification (Authoritative)

## 1. SQL Language & Semantics (SQLite-compatible core)

- **Types:** `NULL`, `INTEGER` (signed 64-bit), `REAL` (IEEE-754 double), `TEXT` (UTF-8 string), `BLOB` (byte vector).
- **DDL:** `CREATE TABLE [IF NOT EXISTS] name (col type [PRIMARY KEY] [NOT NULL] [UNIQUE] [DEFAULT expr], ...)`, `DROP TABLE [IF EXISTS] name`, `CREATE [UNIQUE] INDEX [IF NOT EXISTS] idx ON tbl (col [, col...])`, `DROP INDEX [IF EXISTS] idx`.
- **DML:** `INSERT INTO tbl [(cols)] VALUES (...), (...)`, `INSERT INTO tbl [(cols)] SELECT ...`, `UPDATE tbl SET col = expr [, ...] [WHERE expr]`, `DELETE FROM tbl [WHERE expr]`, `SELECT [DISTINCT|ALL] select-list [FROM table-ref ...] [WHERE expr] [GROUP BY exprs] [HAVING expr] [ORDER BY expr [ASC|DESC] [NULLS FIRST|LAST], ...] [LIMIT n [OFFSET m]]`.
- **Joins:** Comma cross join, `CROSS JOIN`, `[INNER] JOIN ... ON expr`, `LEFT [OUTER] JOIN ... ON expr`, table/column aliases (`AS`).
- **Expressions & 3VL:**
  - Arithmetic (`+`, `-`, `*`, `/`, `%`, unary `-`/`+`), string concat (`||`).
  - Comparisons (`=`, `!=`, `<>`, `<`, `<=`, `>`, `>=`) — yield `NULL` if either operand is `NULL`.
  - `IS NULL`, `IS NOT NULL`, `IS [NOT] DISTINCT FROM`, `BETWEEN`, `[NOT] IN (list | subquery)`, `[NOT] LIKE` (with optional `ESCAPE`), `[NOT] EXISTS (subquery)`, scalar subqueries.
  - Boolean logic (`AND`, `OR`, `NOT`) with strict SQL three-valued logic (`TRUE`, `FALSE`, `NULL`).
  - `CASE WHEN ... THEN ... [ELSE ...] END`, `CASE expr WHEN ... END`, `CAST(expr AS type)`, `COALESCE(...)`, `NULLIF(...)`, `ABS(...)`, `LENGTH(...)`, `LOWER(...)`, `UPPER(...)`.
- **Aggregates:** `COUNT(*)`, `COUNT(expr)`, `COUNT(DISTINCT expr)`, `SUM`, `AVG`, `MIN`, `MAX` (ignoring `NULL`; `COUNT(*)`/`COUNT(x)` return `0` on empty set; others return `NULL`).
- **Transactions:** `BEGIN [TRANSACTION]`, `COMMIT [TRANSACTION]`, `ROLLBACK [TRANSACTION]`, `SAVEPOINT name`, `RELEASE [SAVEPOINT] name`, `ROLLBACK [TRANSACTION] TO [SAVEPOINT] name`.
- **Ordering:** `NULL` sorts smallest (`NULLS FIRST` default for `ASC`, `NULLS LAST` default for `DESC`, matching SQLite). Type sort rank: `NULL < numeric (INTEGER/REAL compared numerically) < TEXT (UTF-8 lexicographic) < BLOB (byte lexicographic)`.
- **Loud refusal:** Unsupported SQL syntax/features signal `sql-unsupported-error` (exit 3 in CLI, `ErrorResponse` SQLSTATE `0A000` in pgwire). Runtime errors signal `sql-runtime-error` (exit 1, SQLSTATE `XX000`/`22000`/`23505`/`42P01`). Syntax errors signal `sql-syntax-error` (SQLSTATE `42601`).

## 2. Storage & Indexing

- Fixed **4096-byte** pages in `(unsigned-byte 8)` octet vectors.
- Header/meta page 0 with magic bytes, format version, page count, catalog root page, free-list head, and CRC32.
- Buffer pool with configurable capacity (`ASQL_BUFFER_PAGES`, default 256), pin counts, dirty tracking, and clock/LRU eviction.
- Slotted-page heap for row storage; persistent B+tree primary/secondary indexes supporting point lookup, range scan, insert, delete, and page splits.
- Exact typed binary tuple encoding (`NULL`, i64 little-endian, f64 IEEE-754 bits, UTF-8 byte length + bytes, BLOB byte length + bytes).

## 3. WAL, Transactions, and Crash Recovery

- Separate `<db>.wal` file with framed records: magic, version, LSN (u64), tx_id (u64), record_type (u8: `BEGIN`, `PAGE_BEFORE`, `PAGE_AFTER`, `COMMIT`, `ABORT`, `CHECKPOINT`), page_id (u32), payload_len (u32), payload, **CRC32 (u32)** over header + payload.
- Write-ahead rule: WAL record(s) flushed and `fsync`ed before modified data pages are evicted or checkpointed.
- Commit durability: `COMMIT` record appended and `fsync`ed before commit acknowledgment is returned to caller.
- Recovery on open: scan WAL sequentially verifying CRC32 on every record.
  - Truncated trailing partial frame from crash mid-write is ignored safely only at EOF tail; **bit-flip/checksum mismatch** inside a complete record signals `wal-corrupt-error` loudly (exit 2).
  - Redo all `PAGE_AFTER` records from committed transactions (since last completed checkpoint); undo `PAGE_BEFORE` records from uncommitted transactions in reverse LSN order.
- Savepoints track undo marks within an active transaction and restore modified pages/catalog cleanly on `ROLLBACK TO`.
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

- `ASQL_MODE=eval`: executes `ASQL_SQL` (or stdin) and prints rows tab-separated (`\N` for `NULL`, `0x...` hex for `BLOB`), or `ERROR: ...` on stderr with exit `1`/`2`/`3`.
- `ASQL_MODE=slt`: persistent interactive protocol reading framed requests on stdin and responding on stdout for fast `sqllogictest` execution (or one-shot mode).
- `ASQL_MODE=server`: binds `ASQL_HOST:ASQL_PORT`, prints `READY <port>\n` (flushed) to stdout once listeners are bound, serves pgwire v3 until signal.
- `ASQL_MODE=recover`: opens `ASQL_DB`, runs WAL recovery, prints `RECOVERED ok=<n_tx>\n` (or fails with exit `2` on WAL corruption).
