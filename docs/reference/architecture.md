# Architecture & source map

arterial-sql is organized as a layered Common Lisp system with clean package boundaries and minimal dependencies.

## Package layout

| Path | Package | Responsibility |
| --- | --- | --- |
| `src/package.lisp` | — | Package definitions and exports. |
| `src/util.lisp` | `asql.util` | Conditions, IEEE-754 float bit conversion, CRC32, little-endian integer helpers, UTF-8 conversion. |
| `src/sql/` | `asql.sql` | Lexer, AST nodes, recursive-descent and Pratt expression parser. |
| `src/plan/` | `asql.plan` | Logical plan nodes, rule-based optimizer (constant folding, predicate pushdown, index selection, hash joins, bounded Top-K pushdown). |
| `src/storage/` | `asql.storage` | POSIX file I/O wrapper, 4 KiB page file and buffer pool, typed tuple codec, slotted-page heap, persistent B+trees. |
| `src/wal/` | `asql.wal` | CRC32-protected `AWAL` log, compact `ROW_PATCH` framing, pre-allocated chunks, checkpointing, savepoints, and redo/undo recovery. |
| `src/exec/` | `asql.exec` | Runtime values and 3VL, Volcano operators, PRAGMAs, DDL, window functions, JSON/JSONB, FTS3/4/5, R-tree, Geopoly, locking, and persistence. |
| `src/server/` | `asql.pgwire`, `asql.server` | PostgreSQL v3 wire codec/state machine and concurrent `SO_REUSEPORT` `io_uring` server. |
| `src/main.lisp` | `asql` | Environment-driven CLI entry point. |

## Write and commit path

1. Mutations update in-memory row structures and mark dirty rows (up to 64 tracked rows before falling back to a table scan).
2. Same-size in-place updates up to 512 bytes emit compact `ROW_PATCH` WAL records (single-row or multi-row batched) and patch the committed staging page in place.
3. Larger or variable-size updates fall back to full 4 KiB `PAGE_AFTER` images.
4. Under `PRAGMA synchronous=FULL`, the WAL is synced with `fdatasync` before committing; under `NORMAL`, the WAL is flushed before checkpointing pages into the data file (see [durability vs. page cache](../guides/wal-and-recovery.md#durability-vs-page-cache-and-memory)).
5. Lock-generation bumps write directly to a read-write `MAP_SHARED` lock page, avoiding per-commit `pwrite` syscalls.

## Runtime C boundary

Direct C calls are limited to standard Linux libc syscalls, `memcmp` for 4 KiB page diffs, and an optional zlib `crc32` probe for large WAL frames (small row-patch frames use pure-Lisp CRC32). arterial-sql makes zero calls to OpenSSL/TLS or `libsqlite3`; see [performance attribution](../guides/benchmarks.md#runtime-c-boundary-and-performance-attribution) for details.
