#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
GOLDEN="${GOLDEN:-$REPO/tests/suites/pg/core_golden.json}"

python3 "$REPO/tests/pg_oracle.py" --negative-control

if [[ "${RUN_REPLAY:-0}" == "1" ]]; then
  python3 "$REPO/tests/pg_oracle.py" --replay "$GOLDEN" --repo "$REPO"
fi

if [[ "${RUN_WAVE2_REPLAY:-0}" == "1" ]]; then
  python3 "$REPO/tests/pg_oracle.py" --replay "$REPO/tests/suites/pg/wave2_golden.json" --repo "$REPO"
fi
