#!/usr/bin/env bash
set -euo pipefail
REPO="$(cd "$(dirname "$0")/.." && pwd)"
ARTERIAL="${ARTERIAL:-/tmp/arterial-c55/arterial}"

# Pre-flight Common Lisp paren-balance check with exact file:line:col
# (Arterial reports reader errors in loaded files at load.lisp:36:3).
python3 - "$REPO" <<'PY'
import glob, os, sys
repo = sys.argv[1]
bad = 0
for path in sorted(glob.glob(os.path.join(repo, "src", "**", "*.lisp"), recursive=True) + [os.path.join(repo, "load.lisp")]):
    text = open(path, encoding="utf-8", errors="replace").read()
    stack = []
    i, n = 0, len(text)
    line, col = 1, 1
    in_str = False
    block = 0
    while i < n:
        ch = text[i]
        nxt = text[i + 1] if i + 1 < n else ""
        if block > 0:
            if ch == "#" and nxt == "|":
                block += 1; i += 2; col += 2; continue
            if ch == "|" and nxt == "#":
                block -= 1; i += 2; col += 2; continue
        elif in_str:
            if ch == "\\":
                if nxt == "\n":
                    i += 2; line += 1; col = 1; continue
                i += 2; col += 2; continue
            if ch == '"':
                in_str = False
        else:
            if ch == ";":
                while i < n and text[i] != "\n":
                    i += 1
                continue
            if ch == "#" and nxt == "|":
                block = 1; i += 2; col += 2; continue
            if ch == "#" and nxt == "\\":
                i += 2; col += 2
                if i < n:
                    if text[i] == "\n":
                        i += 1; line += 1; col = 1
                    else:
                        i += 1; col += 1
                        # Multi-char character names like #\Space, #\Newline, #\Tab, #\Return
                        while i < n and (text[i].isalnum() or text[i] in "-_"):
                            i += 1; col += 1
                continue
            if ch == '"':
                in_str = True
            elif ch == "(":
                stack.append((line, col))
            elif ch == ")":
                if not stack:
                    print(f"{os.path.relpath(path, repo)}:{line}:{col}: extra closing ')'", file=sys.stderr)
                    bad += 1
                else:
                    stack.pop()
        if ch == "\n":
            line += 1; col = 1
        else:
            col += 1
        i += 1
    if in_str:
        print(f"{os.path.relpath(path, repo)}:EOF: unterminated string literal", file=sys.stderr)
        bad += 1
    if block > 0:
        print(f"{os.path.relpath(path, repo)}:EOF: unterminated #| ... |# block comment", file=sys.stderr)
        bad += 1
    for ol, oc in stack:
        print(f"{os.path.relpath(path, repo)}:{ol}:{oc}: unclosed '('", file=sys.stderr)
        bad += 1
if bad:
    sys.exit(1)
PY

export ASQL_ROOT="$REPO"
export ASQL_MODE="version"
"$ARTERIAL" run "$REPO/load.lisp" >/dev/null
env -u ASQL_MODE "$ARTERIAL" eval -p '(load "'"$REPO"'/load.lisp") (assert (= 3421780262 (asql.util:crc32 (asql.util:string-to-utf8 "123456789")))) (princ "BUILD_OK") (terpri)' | grep -q "BUILD_OK"
echo "gate_build: PASS"
