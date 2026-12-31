# Limits

arterial-sql targets SQLite 3.53.1 compatibility on Linux x86-64 using [Arterial](https://rahulrajaram.github.io/arterial/). The limits below apply specifically to arterial-sql.

## Platform and storage

- Linux x86-64 is the primary supported platform (POSIX `pread`/`pwrite`/`fdatasync`/`flock`/`mmap`, plus Linux `io_uring` for the concurrent TCP server).
- The on-disk database format is `ASQLDB01` (4 KiB pages) with a separate `<db>.wal` write-ahead log and `<db>.lock` / `<db>.wlock` coordination files. It does not read or write SQLite `.sqlite3` binary files directly.
- Single-frame WAL payloads are capped at 65,536 bytes (`+wal-max-payload+`). Compact row-patch WAL records are used for same-size in-place updates up to 512 bytes; larger or variable-size updates automatically emit full 4 KiB page-after images.
- In-memory databases (`:memory:`) do not persist across process exit.

## Concurrency and networking

- `PRAGMA locking_mode=NORMAL` coordinates writers and readers across processes using `flock` and a `MAP_SHARED` lock-generation page.
- `PRAGMA locking_mode=EXCLUSIVE` keeps locks held across transactions for lower single-client overhead, preventing concurrent access from other processes until released.
- The PostgreSQL v3 wire server uses `trust` authentication and is designed for local or trusted-network deployments (see [SECURITY.md](SECURITY.md)).
- When configuring `io_uring` fixed-file rings with more than 1,024 slots, raise the file-descriptor limit (`ulimit -n 65536`).

## Runtime limits

For compiler, garbage collector, FFI, and Common Lisp conformance limits of the underlying runtime, see [Arterial's LIMITS.md](https://github.com/rahulrajaram/arterial/blob/main/LIMITS.md) and [compatibility guide](https://rahulrajaram.github.io/arterial/reference/compatibility/).
