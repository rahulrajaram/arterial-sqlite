# Compatibility & limits

arterial-sqlite targets the PostgreSQL v3 wire protocol (`pgwire`) so standard PostgreSQL clients can connect, while its **current verified SQL compliance is SQLite 3.53.1** (full PostgreSQL SQL dialect compliance is not implemented yet).

## SQLite 3.53.1 parity results

| Suite | Result |
| --- | --- |
| Upstream `sqllogictest` corpus | 621 / 621 files matching |
| DDL and semantics matrix | 169 / 169 passing |
| PRAGMA coverage | 66 / 66 passing |
| Modules and extensions (FTS3/4/5, R-tree, Geopoly, JSON/JSONB, etc.) | 10 / 10 passing |
| Collations | 3 / 3 passing |
| SIGKILL WAL crash recovery | 6 / 6 passing |

## Storage and concurrency notes

- On-disk format is `ASQLDB01` (4 KiB pages) with `<db>.wal`, `<db>.lock`, and `<db>.wlock` sidecar files.
- `PRAGMA locking_mode=NORMAL` coordinates multiple processes with `flock` and a read-write `MAP_SHARED` lock-generation page.
- `PRAGMA locking_mode=EXCLUSIVE` keeps locks held across commits for lower single-client latency.
- See [LIMITS.md](../../LIMITS.md) and [KNOWN-DIFFERENCES.md](../../KNOWN-DIFFERENCES.md) for the full list.

## Underlying runtime

For Common Lisp conformance, GC, FFI, and platform limits of Arterial itself, see [Arterial's compatibility guide](https://rahulrajaram.github.io/arterial/reference/compatibility/).
