#!/bin/sh
# Title: a call refused for its number of arguments, or for a missing label,
#        prints the function's known result type as '_1
# Command: sh design/review-2026-12-26/repro/x-diagnostics-arity-names-cell.sh [GRAPHIX]
# Expected: "the function is fn(x: i64) -> { a: i64, b: string }", as the last
#   program's mismatch prints it.
# Observed (0ea245d8e): "the function is fn(x: i64) -> '_1" in 1 to 3.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
while IFS= read -r p; do
    printf '%s\n' "$p" > "$D/p.gx"; echo "$p"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | tail -1
done <<'EOS'
let f = |x: i64| {a: x, b: "s"}; f(1, 2)
let f = |x: i64| {a: x, b: "s"}; f()
let f = |#n: i64, x: i64| {a: x, b: "s"}; f(1)
let f = |x: i64| {a: x, b: "s"}; let y: i64 = f; y
EOS
