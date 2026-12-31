# Third-party notices

arterial-sql itself is licensed under the MIT License (see [LICENSE](LICENSE)).

## Self-hosted documentation fonts

The static documentation site under `docs/_assets/fonts/` bundles Latin variable font subsets so that pages render consistently with zero third-party network requests:

| Font | File | License |
| --- | --- | --- |
| Roboto | `docs/_assets/fonts/roboto-latin.woff2` | SIL OFL 1.1 ([OFL-Roboto.txt](docs/_assets/fonts/OFL-Roboto.txt)) |
| Roboto Mono | `docs/_assets/fonts/roboto-mono-latin.woff2` | SIL OFL 1.1 ([OFL-RobotoMono.txt](docs/_assets/fonts/OFL-RobotoMono.txt)) |

## Runtime dependencies

When run under [Arterial](https://github.com/rahulrajaram/arterial) on Linux x86-64, arterial-sql uses libc POSIX I/O and `flock`/`mmap` symbols via CFFI, and optionally probes `crc32` from zlib for large WAL frames (falling back to pure-Lisp slicing-by-8 CRC32 when unavailable). Check your distribution's license terms and Arterial's `THIRD-PARTY-NOTICES.md` when redistributing binaries.
