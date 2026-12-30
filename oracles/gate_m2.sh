#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
timeout 90 python3 "$REPO/tests/test_storage_m2.py" --cl arterial --repo "$REPO"
