# arterial-sqlite

> [!WARNING] arterial-sqlite is early pre-alpha software and will change significantly, with no backward compatibility guarantees before 1.0. It is built in [Arterial](https://rahulrajaram.github.io/arterial/) on Linux x86-64. Review [LIMITS.md](../LIMITS.md) and [SECURITY.md](../SECURITY.md) before deploying.

arterial-sqlite is a standalone relational SQL database engine written in Arterial Common Lisp speaking the PostgreSQL v3 wire protocol. Its current verified SQL compliance is **SQLite 3.53.1** (full PostgreSQL SQL dialect compliance is not implemented yet).

If you are evaluating performance, see [Benchmarks vs SQLite 3.53.1 and SBCL 2.7.0](guides/benchmarks.md).

## Start here

<ul class="ar-cards is-three">
  <li><a href="getting-started/"><strong>Getting started</strong><span>Check prerequisites, run queries, and verify your local checkout.</span></a></li>
  <li><a href="guides/pgwire/"><strong>PostgreSQL wire server</strong><span>Launch the multi-worker SO_REUSEPORT io_uring TCP server.</span></a></li>
  <li><a href="guides/wal-and-recovery/"><strong>WAL and crash recovery</strong><span>Understand AWAL frames, compact row-patch logging, and SIGKILL recovery.</span></a></li>
  <li><a href="guides/benchmarks/"><strong>Benchmarks</strong><span>Compare latency against SQLite 3.53.1, stock SQLite 3.46.1, and SBCL 2.7.0.</span></a></li>
  <li><a href="reference/compatibility/"><strong>Compatibility &amp; limits</strong><span>Review SQLite 3.53.1 parity results and known differences.</span></a></li>
  <li><a href="reference/architecture/"><strong>Architecture</strong><span>Explore the parser, optimizer, slotted-page storage, B+trees, and WAL.</span></a></li>
</ul>
