# PostgreSQL wire server

arterial-sql includes a concurrent TCP server speaking the PostgreSQL v3 wire protocol (`pgwire`). It supports both simple queries (`Q`) and extended query flows (`P`/`B`/`D`/`E`/`S`), `trust` authentication, structured `ErrorResponse` frames, and per-session transaction isolation.

## Start the server

```sh
export ASQL_MODE=server
export ASQL_DB="app.db"
export ASQL_HOST="127.0.0.1"
export ASQL_PORT="5432"
export ASQL_WORKERS="4"
arterial load.lisp
```

Setting `ASQL_PORT=0` binds an ephemeral port and prints `READY <port>` to stdout when ready to accept connections.

## Connect with standard clients

Any PostgreSQL v3 client (such as `psql` or `psycopg`) can connect directly:

```sql
CREATE TABLE metrics (id INTEGER PRIMARY KEY, value INTEGER);
INSERT INTO metrics VALUES (1, 42);
SELECT id, value FROM metrics WHERE id = 1;
```

## Multi-worker scaling and file descriptors

- Each worker binds with `SO_REUSEPORT` and drives sockets through Linux `io_uring`.
- When running with more than 1,024 fixed-file ring slots, raise your open-file limit before launching:

```sh
ulimit -n 65536
```

## Security boundary

The server uses `trust` authentication and executes SQL submitted by connected clients. Bind to `127.0.0.1` or place it behind an authenticating proxy or private network. See [SECURITY.md](../../SECURITY.md) for details.
