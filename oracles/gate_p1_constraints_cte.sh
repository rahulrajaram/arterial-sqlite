#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
timeout 45 python3 "$REPO/tests/sqllogictest.py" --suite "$REPO/tests/suites/p1_constraints_cte.slt" --cl arterial --repo "$REPO" --db ":memory:"
