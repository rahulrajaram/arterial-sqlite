#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
timeout 30 python3 "$REPO/tests/sqllogictest.py" --suite "$REPO/tests/suites/p1_features.slt" --cl arterial --repo "$REPO" --db ":memory:"
