#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
timeout 90 python3 "$REPO/tests/test_wal_crash_m3.py" --cl arterial --repo "$REPO"
