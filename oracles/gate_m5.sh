#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
ulimit -n 65536 || true
python3 "$REPO/tests/bench_m5.py" --repo "$REPO" --out "${ASQL_BENCH_OUT:-${TMPDIR:-/tmp}/asql_results.json}"
