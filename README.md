# arterial-sql

> [!WARNING] arterial-sql is early pre-alpha software and will change significantly, with no backward compatibility guarantees before 1.0. It is built in [Arterial](https://rahulrajaram.github.io/arterial/) on Linux x86-64. Review [LIMITS.md](LIMITS.md) and [SECURITY.md](SECURITY.md) before deploying.

<p><img src="docs/_assets/arterial-sql-logo.svg" alt="Arterial SQL — SQL wordmark" width="220"></p>

A standalone relational SQL database engine written in **Arterial Common Lisp** speaking the **PostgreSQL v3 wire protocol (`pgwire`)**. It runs both as an embedded Common Lisp library and as a concurrent multi-worker `SO_REUSEPORT` `io_uring` TCP server.

- **Documentation:** [https://rahulrajaram.github.io/arterial-sqlite/](https://rahulrajaram.github.io/arterial-sqlite/)
- **Durability:** CRC32-protected write-ahead log (`AWAL`) with compact row-patch frames, checkpointing, savepoints, and SIGKILL redo/undo crash recovery.
- **License:** [MIT](LICENSE) (see [THIRD-PARTY-NOTICES.md](THIRD-PARTY-NOTICES.md) for bundled documentation fonts and runtime dependencies).

## Intent and current status

- **Long-term intent:** Build a standalone native-Lisp relational database engine accessible over the PostgreSQL v3 wire protocol.
- **Current verified SQL compliance:** **SQLite 3.53.1 parity** — 621/621 upstream `sqllogictest` files, 169/169 DDL and semantics checks, 66/66 PRAGMAs, 10/10 modules, and 3/3 collations.
- **Wire protocol vs. SQL dialect:** The **network protocol** is PostgreSQL v3 (`pgwire`: simple `Q` and extended `P`/`B`/`D`/`E`/`S` flows), so standard clients like `psql` and `psycopg` can connect. Full PostgreSQL SQL dialect compliance (PG type/operator system, PL/pgSQL, roles/grants, and PG regression suite parity) is **not** implemented yet.
- **Path to PostgreSQL compliance:** Because the wire protocol and layered engine (parser, planner, executor, storage, WAL) are decoupled from SQLite's file format, a future dialect mode can preserve SQLite 3.53.1 parity while adding strict SQL typing by default, PostgreSQL types/operators and fuller `pg_catalog` views, MVCC snapshot isolation, roles/grants, and PostgreSQL's regression suite as an oracle.

*(Internal Common Lisp packages and system files keep the `asql.*` / `arterial-sql` identifiers.)*

## Benchmarks (summary)

Median milliseconds (lower is faster). Aggregate checksums match across every engine. See [Benchmarks & methodology](https://rahulrajaram.github.io/arterial-sqlite/guides/benchmarks/) for full context, **ext4 WAL preallocation** and **KVM CPU scaling** caveats, and the runtime C boundary breakdown.

| Workload | Arterial | SBCL 2.7.0 | Stock SQLite 3.46.1 | Tuned SQLite 3.53.1 | Arterial vs C |
| --- | ---: | ---: | ---: | ---: | ---: |
| Top 3 per team, 100k rows (`:memory:`) | 5.714 | 4.000 | 155.792 | 150.296 | 26.3x faster (vs Tuned) |
| 32 updates, 32 commits (WAL `FULL`) | 285.847 | 600.000 | 600.682 | 577.410 | 2.02x faster (vs Tuned) |
| 32 updates, 1 commit (WAL `FULL`) | 9.083 | 20.000 | 16.642 | 18.671 | 2.06x faster (vs Tuned) |
| 32 updates, 32 commits (WAL `NORMAL`) | 1.937 (min 0.982) | 16.000 | 1.035 | 0.937 | 2.07x slower med (vs Tuned) |
| 32 updates, 1 commit (WAL `NORMAL`) | 0.607 (min 0.401) | 4.000 | 0.121 | 0.099 | 6.13x slower (vs Tuned) |
| Bulk insert, 1,000 rows (WAL `FULL`, prepared) | 14.677 | 22.251 | 20.999 | — | 1.43x faster (vs Stock) |
| Bulk insert, 1,000 rows (`:memory:`, prepared) | 0.668 | 0.372 | 0.892 | — | 1.34x faster (vs Stock) |
| Point lookup, 200 queries (file, `NORMAL`) | 1.065 | 0.898 | 2.210 | — | 2.08x faster (vs Stock) |
| Point lookup, 200 queries (file, `EXCLUSIVE`) | 0.318 | 0.247 | 0.635 | — | 2.00x faster (vs Stock) |
| Point lookup, 200 queries (`:memory:`) | 0.226 | 0.116 | 0.608 | — | 2.69x faster (vs Stock) |
| Range scan, 20 queries (file) | 0.375 | 0.522 | 2.146 | — | 5.72x faster (vs Stock) |
| Range scan, 20 queries (`:memory:`) | 0.205 | 0.172 | 0.925 | — | 4.51x faster (vs Stock) |
| Hash join (`:memory:`) | 0.102 | 0.072 | 0.975 | — | 9.56x faster (vs Stock) |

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
# Start an interactive SQL shell (defaults to :memory: if omitted)
./bin/arterial-sql app.db

# Or run a single query and exit
./bin/arterial-sql --memory -c "SELECT 1 + 2 AS answer;"
```

Inside the shell:

```sql
CREATE TABLE items (id INTEGER PRIMARY KEY, name TEXT);
INSERT INTO items VALUES (1, 'widget');
.mode csv
SELECT id, name FROM items;
.tables
.schema items
.quit
```

For full build instructions, pgwire server setup, durability tradeoffs, and CLI reference, see the [documentation site](docs/index.md).

## Environment protocol (`src/main.lisp`)

- `ASQL_MODE`: `shell`, `eval`, `batch`, `slt`, `server`, or `recover`.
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
