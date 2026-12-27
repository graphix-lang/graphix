#!/bin/sh
# Title: a refused field, index, call or struct update names inference cells
#        where the type is known: `('_1, string) has no element 7`
#
# Command: sh design/review-2026-12-26/repro/x-rerun-4-refusal-names-cell.sh [GRAPHIX]
#
# Expected: each names the type the check knows, `(i64, string) has no element
#   7`, as the same tuple written with a literal does (the first program).
# Observed (0ea245d8e): every part that came through a `let` prints as '_1.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
while IFS= read -r p; do
    printf '%s\n' "$p" > "$D/p.gx"
    echo "$p"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | tail -1
done <<'EOS'
let t = (1, "x"); t.7
let a = 1; let t = (a, "x"); t.7
let a = 1; let s = {n: a, m: "x"}; s.nn
let a = 1; let s = {n: a, m: "x"}; {s with z: 1}
let a = 1; let t = (a, "x"); t(1)
let a = 1; let v = `Foo(a, "x"); v.0
let a = 1; let t = (a, "x"); let (p, q, r) = t; 0
EOS
