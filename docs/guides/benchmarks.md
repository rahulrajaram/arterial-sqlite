# Benchmarks vs SQLite 3.53.1 and SBCL 2.7.0

All measurements below compare arterial-sql (running under [Arterial](https://rahulrajaram.github.io/arterial/)) against SBCL 2.7.0, stock system `libsqlite3.so.0` (SQLite 3.46.1), and a max-tuned LTO build of the SQLite 3.53.1 amalgamation (`-O3 -march=native -flto -DSQLITE_THREADSAFE=0 -DSQLITE_DEFAULT_MEMSTATUS=0 -DSQLITE_TEMP_STORE=2 -DSQLITE_DEFAULT_MMAP_SIZE=268435456`).

All times are **median milliseconds (lower is faster)**. Aggregate checksums matched across every engine on every workload.

## Window and write-durability suite

| Workload | Arterial | SBCL 2.7.0 | Stock SQLite 3.46.1 | Tuned SQLite 3.53.1 | Arterial vs Tuned |
| --- | ---: | ---: | ---: | ---: | ---: |
| Top 3 per team, 100k rows (`:memory:`) | 5.714 | 4.000 | 155.792 | 150.296 | 26.3x faster |
| 32 updates, 32 commits (WAL `FULL`) | 285.847 | 600.000 | 600.682 | 577.410 | 2.02x faster |
| 32 updates, 1 commit (WAL `FULL`) | 9.083 | 20.000 | 16.642 | 18.671 | 2.06x faster |
| 32 updates, 32 commits (WAL `NORMAL`) | 1.937 (min 0.982) | 16.000 | 1.035 | 0.937 | 2.07x slower med |
| 32 updates, 1 commit (WAL `NORMAL`) | 0.607 (min 0.401) | 4.000 | 0.121 | 0.099 | 6.13x slower |

## Prepared-bound core suite

| Workload (prepared, bound params) | Arterial | SBCL 2.7.0 | Stock SQLite 3.46.1 | Arterial vs Stock |
| --- | ---: | ---: | ---: | ---: |
| Bulk insert, 1,000 rows (WAL `FULL`) | 14.677 | 22.251 | 20.999 | 1.43x faster |
| Bulk insert, 1,000 rows (`:memory:`) | 0.668 | 0.372 | 0.892 | 1.34x faster |
| Point lookup, 200 queries (file, `NORMAL`) | 1.065 | 0.898 | 2.210 | 2.08x faster |
| Point lookup, 200 queries (file, `EXCLUSIVE`) | 0.318 | 0.247 | 0.635 | 2.00x faster |
| Point lookup, 200 queries (`:memory:`) | 0.226 | 0.116 | 0.608 | 2.69x faster |
| Range scan, 20 queries (file) | 0.375 | 0.522 | 2.146 | 5.72x faster |
| Range scan, 20 queries (`:memory:`) | 0.205 | 0.172 | 0.925 | 4.51x faster |
| Hash join (`:memory:`) | 0.102 | 0.072 | 0.975 | 9.56x faster |

## What drives these numbers

- **ext4 `i_size` / `jbd2` metadata commits (WAL `FULL`):** arterial-sql pre-allocates zero-written 256 KiB WAL chunks so commits overwrite allocated blocks inside `i_size`, cutting `fdatasync` latency from ~20.5 ms to ~9.4 ms per call. Every commit still calls a real `fdatasync`. The SQLite harness does not configure equivalent WAL chunk preallocation, so part of the ~2x WAL `FULL` lead reflects avoiding ext4 metadata journal commits rather than pure CPU speed.
- **Query plan shape (`top3_100k`):** arterial-sql executes bounded Top-K `ROW_NUMBER()` queries with a dedicated pushdown plan instead of sorting every row in each partition.
- **Compact row-patch WAL logging:** Same-size in-place updates up to 512 bytes emit `ROW_PATCH` frames (~136 bytes per autocommit update vs 4,198 bytes for a full 4 KiB page-after image).
- **Per-commit locking syscalls (WAL `NORMAL`):** Lock-generation bumps write directly to a read-write `MAP_SHARED` mapping (~0.33 µs/call vs ~2.9 µs with `pwrite`). In `NORMAL` mode, arterial-sql still takes four `flock` syscalls (~6.2 µs/commit) plus one WAL `pwrite` (~2.5 µs), setting an ~8.7 µs/commit kernel floor.
- **Per-update execution and commit framing (`upd32_1c_normal`):** When synchronization cost is amortized across 32 updates in a single commit, SQLite's compiled C VDBE spends ~3 µs/update total, whereas arterial-sql spends ~4.5 µs/update in execution plus ~5–6 µs/row in commit framing, CRC32, and cell-index lookup.

## Runtime C boundary and performance attribution

arterial-sql does not call OpenSSL/TLS or `libsqlite3`. Its foreign calls fall into three distinct buckets:

1. **C library computation (only two functions):**
   - `memcmp` (libc) compares 4 KiB page images to skip unchanged pages (~7.65x faster than a Lisp loop). It applies only to full-page commit and checkpoint diffs.
   - `crc32` (optional zlib) accelerates large 4 KiB WAL frames. Small row-patch frames use **pure-Lisp** CRC32 because it beat zlib FFI in micro-benchmarks (25 µs pure Lisp vs 49 µs via zlib FFI for 32 × 52-byte frames).
2. **Raw Linux syscalls (OS boundary, not C compute):** `open`, `close`, `pread`, `pwrite`, `lseek`, `unlink`, `fsync`, `fdatasync`, `ftruncate`, `flock`, `mmap`, `munmap`, `fcntl`, `setsockopt`, `signalfd`, `getpid`, and `_exit`. Any runtime must cross these same syscalls to persist data, sync disks, or coordinate processes.
3. **Pure Arterial Common Lisp wins:** All in-memory benchmarks (`top3_100k`, `hash_join_mem`, `range_scan_20_mem`, `point_lookup_200_mem`, `bulk_insert_1000_mem`) make zero C library calls, and the compact row-patch WAL path runs entirely in Lisp up to the kernel `pwrite`.

TLS (`libssl` / `libcrypto`), `libffi`, `libdl`, and `pthreads` are linked by the [Arterial runtime](https://rahulrajaram.github.io/arterial/) itself rather than called by arterial-sql.

## Methodology and environment caveats

- **Filesystem:** Linux ext4 inside a KVM guest.
- **CPU scaling and jitter:** `fsync()` drops virtual CPU frequency significantly, and shared-host contention caused a 150 ms spin-warmed CPU reference loop to vary between ~6 ms and ~30 ms across phases (in this run, Arterial's reference median was ~13 ms vs ~6 ms for C). Treat single-run ratios cautiously; the 32-commit `NORMAL` workload hit 0.982 ms minimum and 1.134 ms median on a quieter run.
- **Sample counts:** 5 query iterations and 7 update iterations per engine after 1 warmup iteration, fixed engine order.
- **Future cross-setup matrix:** Re-benchmarking on bare metal with a pinned CPU governor, non-ext4 filesystems (XFS, NVMe/APFS, tmpfs), randomized engine order, larger sample counts, and SQLite with chunk preallocation is planned to separate CPU and storage effects cleanly.
