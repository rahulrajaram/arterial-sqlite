#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
BASELINE="${ASQL_BENCH_BASELINE:-results-baseline.json}"
OUT="${TMPDIR:-/tmp}/asql_bench_delta_$$.json"
trap 'rm -f "$OUT"' EXIT

timeout 90 python3 "$REPO/tests/bench_m5.py" --repo "$REPO" --out "$OUT" >/dev/null
python3 - "$BASELINE" "$OUT" <<'PY'
import json, sys

base_p, cur_p = sys.argv[1], sys.argv[2]
cur = json.load(open(cur_p))
pg = cur["arterial_pgwire"]
emb = cur["arterial_embedded"]
try:
    base = json.load(open(base_p))
except FileNotFoundError:
    print(f"BENCH_DELTA: no baseline at {base_p}, cur qps={pg['qps']} p50={pg['p50_ms']}ms join={emb['hash_join_ms']}ms")
    sys.exit(0)

bpg = base["arterial_pgwire"]
bemb = base["arterial_embedded"]

checks = [
    ("pgwire_qps", pg["qps"], bpg["qps"], "higher", 0.65),
    ("pgwire_p50_ms", pg["p50_ms"], bpg["p50_ms"], "lower", 1.60),
    ("hash_join_ms", emb["hash_join_ms"], bemb["hash_join_ms"], "lower", 1.60),
    ("bulk_insert_ms", emb["bulk_insert_ms"], bemb["bulk_insert_ms"], "lower", 1.60),
    ("range_scan_20_ms", emb["range_scan_20_ms"], bemb["range_scan_20_ms"], "lower", 1.60),
]
fails = []
parts = []
for name, c, b, direction, factor in checks:
    ratio = c / b if b else 1.0
    parts.append(f"{name}={c}(base={b},x{ratio:.2f})")
    if direction == "higher" and c < b * factor:
        fails.append(f"{name} regressed: {c} < {b * factor:.1f} (base {b})")
    elif direction == "lower" and c > b * factor:
        fails.append(f"{name} regressed: {c} > {b * factor:.2f} (base {b})")

print("BENCH_DELTA: " + " ".join(parts))
if fails:
    for f in fails:
        print("BENCH_DELTA_FAIL: " + f, file=sys.stderr)
    sys.exit(1)
print("gate_bench_delta: PASS")
PY
