# arterial-sql

> [!WARNING] arterial-sql is early pre-alpha software and will change significantly, with no backward compatibility guarantees before 1.0. It is built in [Arterial Common Lisp](https://rahulrajaram.github.io/arterial/) on Linux x86-64. Review [LIMITS.md](LIMITS.md) and [SECURITY.md](SECURITY.md) before deploying.

A standalone relational SQL database engine written in **Arterial Common Lisp** speaking the **PostgreSQL v3 wire protocol (`pgwire`)**. It runs both as an embedded Common Lisp library and as a concurrent multi-worker `SO_REUSEPORT` `io_uring` TCP server.

- **Documentation:** [https://rahulrajaram.github.io/arterial-sqlite/](https://rahulrajaram.github.io/arterial-sqlite/)
- **Compatibility:** Full SQLite 3.53.1 parity across 621/621 upstream `sqllogictest` files, 169/169 DDL and semantics checks, 66/66 PRAGMAs, 10/10 modules, and 3/3 collations.
- **Durability:** CRC32-protected write-ahead log (`AWAL`) with compact row-patch frames, checkpointing, savepoints, and SIGKILL redo/undo crash recovery.
- **License:** [MIT](LICENSE) (see [THIRD-PARTY-NOTICES.md](THIRD-PARTY-NOTICES.md) for bundled documentation fonts and runtime dependencies).

## Architecture

- `src/package.lisp` — package definitions (`asql.util`, `asql.sql`, `asql.plan`, `asql.storage`, `asql.wal`, `asql.exec`, `asql.pgwire`, `asql.server`, `asql`).
- `src/util.lisp` — conditions, IEEE-754 float bit conversion, CRC32, binary endian helpers, byte/UTF-8 helpers.
- `src/sql/` — SQL lexer, AST nodes, recursive-descent and Pratt expression parser.
- `src/plan/` — logical plan nodes, CLOS/generic lowering, rule-based optimizer (constant folding, predicate pushdown, index scan selection, hash join choice, bounded Top-K pushdown).
- `src/storage/` — POSIX file I/O wrapper, 4 KiB page file and buffer pool, typed tuple codec, slotted-page heap, persistent B+tree primary and secondary indexes.
- `src/wal/` — CRC32-protected write-ahead log, compact row-patch frames, LSNs, checkpointing, transactions, savepoints, and crash recovery.
- `src/exec/` — runtime SQL values and 3VL (`NULL`), Volcano iterator operators, PRAGMAs, DDL, window functions, JSON/JSONB, FTS3/4/5, R-tree, Geopoly, locking, and persistence.
- `src/server/` — PostgreSQL v3 wire codec/state machine (simple `Q` and extended `P`/`B`/`D`/`E`/`S` flows) and multi-worker `SO_REUSEPORT` `io_uring` server.
- `src/main.lisp` — environment-driven CLI entry point (`ASQL_MODE`, `ASQL_DB`, `ASQL_SQL`, `ASQL_SQL_FILE`, `ASQL_HOST`, `ASQL_PORT`, `ASQL_WORKERS`, `ASQL_FORMAT`, `ASQL_CRASH_POINT`, `ASQL_BUFFER_PAGES`).

## Prerequisites

- [Arterial](https://rahulrajaram.github.io/arterial/) (Linux x86-64) or SBCL 2.7.0
- Python 3.12+ (for running tests and building documentation)

## Quick start

```sh
export ARTERIAL_BIN=arterial
arterial-sql --help
python3 tests/sqllogictest.py --suite tests/suites/m1_core.slt --cl arterial --repo . --db ":memory:"
```

For full build instructions, pgwire server setup, benchmarks vs SQLite 3.53.1 and SBCL 2.7.0, and CLI reference, see the [documentation site](docs/index.md).

## Environment protocol (`src/main.lisp`)

- `ASQL_MODE`: `eval`, `batch`, `slt`, `server`, or `recover`.
- `ASQL_DB`: `:memory:` or path to a database file (WAL stored at `<ASQL_DB>.wal`).
- `ASQL_HOST` / `ASQL_PORT` / `ASQL_WORKERS`: TCP listen address, port (`0` prints `READY <port>`), and worker count.
- `ASQL_CRASH_POINT`: optional deterministic fault-injection hook for SIGKILL crash tests (`mid-tx`, `mid-flush`, `mid-checkpoint`).
- Exit codes: `0` success, `1` SQL/runtime error, `2` usage/I/O/corruption error, `3` unsupported feature.

## Verification

- SQL logic and parity: `python3 tests/sqllogictest.py --suite tests/suites/m1_core.slt --cl arterial --repo . --db ":memory:"`
- Storage engine: `python3 tests/test_storage_m2.py --cl arterial --repo .`
- WAL and SIGKILL crash recovery: `python3 tests/test_wal_crash_m3.py --cl arterial --repo .`
- PostgreSQL v3 wire server: `python3 tests/test_pgwire_m4.py --cl arterial --repo .`
- Documentation site: `python3 scripts/build_docs.py --base-url "/arterial-sqlite" --out _site`

For underlying runtime limits and compiler notes, see [Arterial's documentation](https://rahulrajaram.github.io/arterial/reference/compatibility/).
