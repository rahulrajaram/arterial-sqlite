# Known differences

This document lists deliberate and known differences between arterial-sql and SQLite 3.53.1.

## Wire protocol and embedding

- arterial-sql exposes a PostgreSQL v3 wire protocol (`pgwire`) TCP server (simple `Q` and extended `P`/`B`/`D`/`E`/`S` flows) and an embedded Common Lisp API rather than SQLite's C ABI.
- On-disk format uses `ASQLDB01` pages and an `AWAL` CRC32-protected write-ahead log with optional compact row-patch frames.

## Query execution and SQLite compatibility

- All 621/621 upstream `sqllogictest` files, 169/169 DDL/semantics matrix checks, 66/66 PRAGMAs, 10/10 virtual-table/extension modules, and 3/3 collations pass differential comparison against SQLite 3.53.1.
- Bounded Top-K `ROW_NUMBER()` queries use a dedicated pushdown plan rather than sorting entire partitions.
- `PRAGMA synchronous=NORMAL` skips per-commit `fdatasync` and syncs the WAL before checkpointing, matching SQLite's documented WAL durability tradeoff.

## Runtime differences

For compiler and Common Lisp differences inherited from the underlying runtime, see [Arterial's KNOWN-DIFFERENCES.md](https://github.com/rahulrajaram/arterial/blob/main/KNOWN-DIFFERENCES.md).
