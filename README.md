# arterial-sql

A standalone relational SQL database engine written in **Arterial Common Lisp** speaking the **PostgreSQL v3 wire protocol (pgwire)**. It runs both as an embedded Common Lisp library and as a concurrent multi-worker `SO_REUSEPORT` `io_uring` TCP server.

## Architecture

- `src/package.lisp` — package definitions (`asql.util`, `asql.sql`, `asql.plan`, `asql.storage`, `asql.wal`, `asql.exec`, `asql.pgwire`, `asql.server`, `asql`).
- `src/util.lisp` — conditions, IEEE-754 float bit conversion (Arterial + SBCL), CRC32, binary endian helpers, byte/UTF-8 helpers.
- `src/sql/` — SQL lexer, AST nodes, recursive-descent + Pratt expression parser.
- `src/plan/` — logical plan nodes, CLOS/generic lowering, rule-based optimizer (constant folding, predicate pushdown, index scan selection, hash join choice).
- `src/storage/` — POSIX file I/O wrapper (`open`/`pread`/`pwrite`/`fsync`/`fdatasync`/`ftruncate`/`close`), 4 KiB page file + buffer pool, typed tuple codec, slotted-page heap, persistent B+tree primary/secondary indexes.
- `src/wal/` — CRC32-protected Write-Ahead Log, LSNs, checkpointing, transactions (`BEGIN`/`COMMIT`/`ROLLBACK`/`SAVEPOINT`), CL condition/restart rollback handling, redo/undo crash recovery.
- `src/exec/` — runtime SQL values & 3VL (`NULL`), Volcano iterator operators, embedded DB engine API.
- `src/server/` — PostgreSQL v3 wire codec/state machine (simple `Q` + extended `P`/`B`/`D`/`E`/`S`, `trust` auth, `ErrorResponse`, `ReadyForQuery`) and multi-worker `SO_REUSEPORT` `io_uring` server.
- `src/main.lisp` — entry point driven by environment variables (`ASQL_MODE`, `ASQL_DB`, `ASQL_SQL`, `ASQL_SQL_FILE`, `ASQL_HOST`, `ASQL_PORT`, `ASQL_WORKERS`, `ASQL_FORMAT`, `ASQL_CRASH_POINT`, `ASQL_BUFFER_PAGES`).

## Toolchain

- **Arterial:** `/tmp/arterial-c51/arterial` (built from `arterial` main `fa3715f`, Blood 0.0.24, `--lto full`).
- **Reference CL (differential/benchmarks):** `sbcl`.

## Known Arterial Caveats

- An unhandled `(error ...)` inside deep `let*/flet/tagbody` frames can crash with `SIGSEGV addr=0xb` (pre-existing on c49/c50/c51). Wrap top-level worker/connection loops and SQL entrypoints in `handler-case` so errors return clean PostgreSQL `ErrorResponse` frames or non-zero exit codes.
- For `io_uring` fixed-file rings with >1024 slots, launch with `ulimit -n 65536`.
- Secondary threads cannot lazily compile standard functions or mutate package tables; warm required helpers on the main thread before spawning workers.

## Environment Protocol (`src/main.lisp`)

- `ASQL_MODE`: `eval` (single SQL string or batch), `batch` (newline/semicolon SQL script on stdin or `ASQL_SQL_FILE`), `slt` (sqllogictest protocol mode over stdin/stdout), `server` (concurrent pgwire TCP server), `recover` (open DB, run recovery, optionally dump diagnostics).
- `ASQL_DB`: `:memory:` or path to database file (WAL stored at `<ASQL_DB>.wal`).
- `ASQL_HOST` / `ASQL_PORT` / `ASQL_WORKERS`: pgwire server listen address, port (`0` prints `READY <port>` on stdout), and worker count.
- `ASQL_CRASH_POINT`: optional deterministic fault-injection hook for `SIGKILL` crash tests (`mid-tx`, `mid-flush`, `mid-checkpoint`).
- Exit codes: `0` success, `1` SQL/runtime error, `2` usage/I/O/corruption error, `3` unsupported feature.

## Sealed Oracles

- M1: `oracles/gate_m1.sh` -> `tests/sqllogictest.py` (differential vs Python `sqlite3`).
- M2: `oracles/gate_m2.sh` -> `tests/test_storage_m2.py` (persistence, index-vs-seqscan parity, randomized fuzz vs oracle & `sqlite3`).
- M3: `oracles/gate_m3.sh` -> `tests/test_wal_crash_m3.py` (`SIGKILL` mid-tx/mid-flush/mid-checkpoint + WAL CRC32 corruption).
- M4: `oracles/gate_m4.sh` -> `tests/test_pgwire_m4.py` (pgwire v3 protocol, pipelining, partial I/O, malformed frames, concurrent clients, fd leaks, optional `psql`/`psycopg`).
- M5: `oracles/gate_m5.sh` -> `tests/bench_m5.py` (point lookup, range scan, bulk insert, hash join, concurrent pgwire vs `sqlite3` and SBCL 2.7.0).
