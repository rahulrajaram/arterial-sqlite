# Automation and diagnostics

arterial-sql exposes deterministic exit codes, environment-driven execution modes, and fault-injection hooks for scripts, CI pipelines, and automated verification.

## Exit codes

| Code | Meaning |
| --- | --- |
| `0` | Success |
| `1` | SQL or runtime error |
| `2` | Usage, I/O, or WAL corruption error |
| `3` | Unsupported SQL feature or syntax |

## Execution modes

Set `ASQL_MODE` to select the entry point behavior:

- `shell`: open an interactive SQL REPL with dot commands (`.help`, `.tables`, `.schema`, `.quit`).
- `eval`: execute `ASQL_SQL` once and print formatted results.
- `batch`: execute newline- or semicolon-separated statements from stdin or `ASQL_SQL_FILE`.
- `slt`: run the line-oriented `sqllogictest` protocol over stdin/stdout.
- `server`: start the concurrent PostgreSQL v3 wire server.
- `recover`: open `ASQL_DB`, execute WAL recovery, and report status.

## Deterministic crash testing

Set `ASQL_CRASH_POINT` to `mid-tx`, `mid-flush`, or `mid-checkpoint` to park the process right after printing `CRASH_READY <point>` so a test harness can deliver `SIGKILL` and verify recovery on reopen.

For underlying runtime diagnostics and JSONL output options, see [Arterial's automation guide](https://rahulrajaram.github.io/arterial/guides/agents/).
