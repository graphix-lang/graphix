#!/bin/sh
# Title: a body that needs a declared variable within a type naming another
#        declared variable is refused without the bound to write
# Command: sh design/review-2026-12-26/repro/t-typ-print-beyond-bound-names-var.sh [GRAPHIX]
# Expected: 1 and 2 end as 3 does: "the body needs 'a within 'b, which the
#   signature does not declare: write 'a: 'b" (and 'a: Array<'b>). 1c and 2c
#   have that bound, and pass.
# Observed (0ea245d8e): 1 "type mismatch 'b: unbound does not contain 'a:
#   unbound"; 2 "type mismatch Array<'b: unbound> does not contain 'a: unbound".
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" > "$D/out" 2>&1; rc=$?
    grep "type mismatch" "$D/out"; echo "check exit=$rc"
}
check "1" <<'P'
let f = |x: 'a, y: 'b| { let z: 'b = x; z }; f(1, 1)
P
check "1c" <<'P'
let f = 'a: 'b |x: 'a, y: 'b| { let z: 'b = x; z }; f(1, 1)
P
check "2" <<'P'
let f = |x: 'a, y: 'b| { let z: Array<'b> = x; z }; f([1], 1)
P
check "2c" <<'P'
let f = 'a: Array<'b> |x: 'a, y: 'b| { let z: Array<'b> = x; z }; f([1], 1)
P
check "3" <<'P'
let f = |x: 'a| { let z: Array<i64> = x; z }; f([1])
P
