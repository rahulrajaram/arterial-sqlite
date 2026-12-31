# Contributing

Thank you for your interest in arterial-sql.

## Prerequisites

- [Arterial](https://rahulrajaram.github.io/arterial/) (Linux x86-64) or SBCL 2.7.0
- Python 3.12+ (for test suites and building the documentation site)

## Local verification

Run the smallest test set that exercises your change:

- SQL logic and parity: `python3 tests/sqllogictest.py --suite tests/suites/m1_core.slt --cl arterial --repo . --db ":memory:"`
- Storage engine: `python3 tests/test_storage_m2.py --cl arterial --repo .`
- WAL and SIGKILL crash recovery: `python3 tests/test_wal_crash_m3.py --cl arterial --repo .`
- PostgreSQL v3 wire server: `python3 tests/test_pgwire_m4.py --cl arterial --repo .`
- Documentation site: `python3 scripts/build_docs.py --base-url "/arterial-sqlite" --out _site`

## Style and expectations

- Keep SQL behavior aligned with SQLite 3.53.1 unless a deliberate difference is documented in `LIMITS.md` or `KNOWN-DIFFERENCES.md`.
- Prefer a clear error (exit code 3 for unsupported SQL) over silently returning a wrong result.
- Include targeted tests covering both the success path and error or recovery behavior.
