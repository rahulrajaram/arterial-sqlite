#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
ARTERIAL="${ARTERIAL:-/tmp/arterial-c52/arterial}"
export ASQL_ROOT="$REPO"
export ASQL_MODE="version"
"$ARTERIAL" run "$REPO/load.lisp" >/dev/null
env -u ASQL_MODE "$ARTERIAL" eval -p '(load "'"$REPO"'/load.lisp") (assert (= 3421780262 (asql.util:crc32 (asql.util:string-to-utf8 "123456789")))) (princ "BUILD_OK") (terpri)' | grep -q "BUILD_OK"
echo "gate_build: PASS"
