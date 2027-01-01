# Getting started

This guide walks through setting up arterial-sql locally, running SQL statements, and verifying storage and crash recovery.

## Prerequisites

- Linux x86-64
- [Arterial](https://rahulrajaram.github.io/arterial/) (recommended) or SBCL 2.7.0
- Python 3.12 or later (for the test suite and docs builder)

## Start the interactive shell

```sh
export ARTERIAL_BIN=arterial
./bin/arterial-sql app.db        # file-backed database (or omit for :memory:)
```

Or execute a single query from the command line:

```sh
./bin/arterial-sql --memory -c "SELECT 1 + 2 AS answer;"
```

## Run via environment variables

You can also drive `src/main.lisp` directly with environment variables:

```sh
export ARTERIAL_BIN=arterial
export ASQL_MODE=eval
export ASQL_DB=":memory:"
export ASQL_SQL="SELECT 1 + 2 AS answer;"
arterial load.lisp
```

To persist data to disk, point `ASQL_DB` at a database file path. arterial-sql stores 4 KiB pages in that file and creates `<db>.wal`, `<db>.lock`, and `<db>.wlock` alongside it.

## Load from Common Lisp

```lisp
(load "load.lisp")
(let ((db (asql.exec:open-db "app.db")))
  (unwind-protect
       (progn
         (asql.exec:execute-sql db "CREATE TABLE items (id INTEGER PRIMARY KEY, name TEXT)")
         (asql.exec:execute-sql db "INSERT INTO items VALUES (1, 'widget')")
         (asql.exec:result-rows (asql.exec:execute-sql db "SELECT * FROM items")))
    (asql.exec:close-db db)))
```

## Verify your setup

Run the core SQL logic, storage, and crash-recovery checks:

```sh
python3 tests/sqllogictest.py --suite tests/suites/m1_core.slt --cl arterial --repo . --db ":memory:"
python3 tests/test_storage_m2.py --cl arterial --repo .
python3 tests/test_wal_crash_m3.py --cl arterial --repo .
```

## Next steps

- Start the [PostgreSQL wire server](guides/pgwire.md)
- Inspect [Benchmarks vs SQLite 3.53.1 and SBCL 2.7.0](guides/benchmarks.md)
- Review [CLI & environment reference](reference/cli.md)
