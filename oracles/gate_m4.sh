#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
ulimit -n 65536 || true
python3 "$REPO/tests/test_pgwire_m4.py" --repo "$REPO"
