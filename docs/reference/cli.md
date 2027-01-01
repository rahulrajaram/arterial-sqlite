# CLI & environment reference

arterial-sql can be invoked via the standalone launcher `bin/arterial-sql` or directly through environment variables read by `src/main.lisp`.

## Standalone launcher (`bin/arterial-sql`)

| Command | Description |
| --- | --- |
| `./bin/arterial-sql [DB_PATH]` | Start the interactive SQL shell (defaults to `:memory:`). |
| `./bin/arterial-sql --memory` | Start the interactive SQL shell on `:memory:`. |
| `./bin/arterial-sql [DB_PATH] -c SQL` | Execute `SQL` in `eval` mode and exit with its status code. |
| `./bin/arterial-sql --version` | Print the engine version and exit. |
| `./bin/arterial-sql --help` | Print usage and exit. |

Shell dot commands: `.help`, `.tables`, `.schema [TABLE]`, `.mode [list|tabs|csv]`, `.quit`, `.exit`.

## Environment variables

| Variable | Description |
| --- | --- |
| `ASQL_MODE` | `shell`, `eval`, `batch`, `slt`, `server`, or `recover`. |
| `ASQL_DB` | `:memory:` or path to a database file (`<db>.wal` is created beside it). |
| `ASQL_SQL` | SQL string executed in `eval` mode. |
| `ASQL_SQL_FILE` | Path to a SQL script executed in `batch` mode. |
| `ASQL_HOST` | Bind address for `server` mode (default `127.0.0.1`). |
| `ASQL_PORT` | Listen port for `server` mode (`0` chooses an ephemeral port and prints `READY <port>`). |
| `ASQL_WORKERS` | Number of `SO_REUSEPORT` `io_uring` worker processes/threads in `server` mode. |
| `ASQL_FORMAT` | Output format for `eval` / `batch` modes. |
| `ASQL_BUFFER_PAGES` | Buffer pool capacity in 4 KiB pages. |
| `ASQL_CRASH_POINT` | Fault-injection hook for SIGKILL tests (`mid-tx`, `mid-flush`, `mid-checkpoint`). |

## Exit codes

| Code | Meaning |
| --- | --- |
| `0` | Success |
| `1` | SQL or runtime error |
| `2` | Usage, I/O, or WAL corruption error |
| `3` | Unsupported SQL feature or syntax |

## Test runners

- `python3 tests/sqllogictest.py --suite tests/suites/m1_core.slt --cl arterial --repo . --db ":memory:"`
- `python3 tests/test_storage_m2.py --cl arterial --repo .`
- `python3 tests/test_wal_crash_m3.py --cl arterial --repo .`
- `python3 tests/test_pgwire_m4.py --cl arterial --repo .`
