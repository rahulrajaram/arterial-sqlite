# Security policy

## Pre-alpha status

arterial-sql is early pre-alpha software and is not hardened for untrusted multi-tenant exposure on the public internet.

## Execution and network boundaries

- The PostgreSQL wire server defaults to `trust` authentication and executes arbitrary SQL submitted by connected clients. Bind to `127.0.0.1` or protect the listener with an external proxy, firewall, or private network.
- File-backed databases use OS file permissions on `<db>`, `<db>.wal`, `<db>.lock`, and `<db>.wlock`.
- For underlying compiler and runtime execution boundaries, see [Arterial's SECURITY.md](https://github.com/rahulrajaram/arterial/blob/main/SECURITY.md).

## Reporting a vulnerability

Please report security issues privately through GitHub Security Advisories on this repository rather than opening a public issue.
