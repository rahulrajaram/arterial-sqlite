# WAL and crash recovery

Every file-backed database uses a CRC32-protected write-ahead log (`AWAL`) stored at `<db>.wal`. Transactions are acknowledged only after the configured durability barrier completes.

## Frame layout

Each WAL frame uses little-endian integers:

- Bytes 0–3: magic `AWAL`
- Byte 4: version (`1`)
- Bytes 5–12: LSN (`u64`)
- Bytes 13–20: transaction ID (`u64`)
- Byte 21: record type (`BEGIN`, `PAGE_BEFORE`, `PAGE_AFTER`, `COMMIT`, `ABORT`, `CHECKPOINT`, or `ROW_PATCH`)
- Bytes 22–25: page ID (`u32`)
- Bytes 26–29: payload length (`u32`)
- Payload bytes (up to 65,536 bytes)
- Trailing CRC32 (`u32`) over header and payload

## Compact row-patch logging

For same-size in-place updates up to 512 bytes, arterial-sql emits compact `ROW_PATCH` frames (`patch_off u16`, `patch_len u16`, patched bytes) instead of full 4 KiB page-after images. Across 32 single-row autocommit updates, this cuts WAL traffic from 4,198 bytes per update down to 136 bytes per update (30.9x smaller). For 32 updates across 9 pages in a single transaction, the entire batch fits in 2,340 bytes.

Variable-size or larger updates automatically emit full 4 KiB `PAGE_AFTER` images.

## Durability modes

- `PRAGMA synchronous=FULL` (default): calls `fdatasync` on the WAL before acknowledging every `COMMIT`.
- `PRAGMA synchronous=NORMAL`: skips per-commit `fdatasync` and flushes the WAL before checkpointing pages into the data file, matching SQLite's documented WAL tradeoff.

## Pre-allocated WAL chunks

On Linux, arterial-sql extends the WAL in zero-written 256 KiB chunks so subsequent commits overwrite allocated blocks inside `i_size`. On ext4, this avoids per-commit metadata journal commits and roughly halves `fdatasync` latency. Trailing zero regions are treated as a retired tail during recovery and trimmed on clean close.

## Durability vs. page cache and memory

Neither arterial-sql nor SQLite uses `O_DIRECT` by default; both write through the OS page cache and rely on `fdatasync` / `fsync` for durability.

| Aspect | `synchronous=FULL` (default) | `synchronous=NORMAL` (opt-in) |
| --- | --- | --- |
| Per-commit sync | Calls `fdatasync` on the WAL before acknowledging `COMMIT` | Writes via `pwrite` to OS page cache; syncs WAL before checkpointing |
| Process crash (`SIGKILL`) | No committed data lost | No committed data lost |
| OS crash / power loss | No acknowledged commit lost | Recent un-synced commits can be lost |
| Matches SQLite WAL? | Yes (`FULL`) | Yes (`NORMAL`) |

- Pre-allocated 256 KiB WAL chunks do **not** weaken `FULL` durability: every commit still issues a real `fdatasync` barrier before returning.
- Only read caches, uncommitted transactions, and staging copies of already-logged pages live solely in memory—never the only copy of a committed transaction.
- For zero-loss workloads, keep `synchronous=FULL`. Use `NORMAL` only when losing the most recent un-synced window on power failure is acceptable.

## Crash recovery verification

During startup recovery (`ASQL_MODE=recover` or normal `open-db`), arterial-sql replays committed `PAGE_AFTER` and `ROW_PATCH` records in LSN order, undoes any uncommitted `PAGE_BEFORE` frames in reverse LSN order, writes data pages before page 0 (metadata), and fails loudly on checksum corruption.

Deterministic fault-injection tests (`ASQL_CRASH_POINT=mid-tx`, `mid-flush`, `mid-checkpoint`) verify SIGKILL recovery, truncated tails, corrupted checksums, and savepoints via `python3 tests/test_wal_crash_m3.py --cl arterial --repo .`.
