#!/bin/sh
# Title: a refused `n <- s` loses "n is i64 and cannot hold string; declare n: .."
#        where s is an unannotated let
# Command: sh design/review-2026-12-26/repro/x-diagnostics-write-remedy-lost.sh [GRAPHIX]
# Expected: every one says "n is i64 and cannot hold string; declare n:
#   [i64, string] where it is bound (line 1, ..)", as 2 and 4 do: they differ
#   only in the annotation of s.
# Observed (0ea245d8e): 1, 3 and 5 say "type mismatch i64 does not contain
#   string", naming neither n nor the declaration.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | grep -v "^Error\|^Caused\|^$" | sed "s|$D/||g"
}
check "1 s inferred" <<'P'
let mut n: i64 = 0; let s = "a"; n <- s
P
check "2 s annotated" <<'P'
let mut n: i64 = 0; let s: string = "a"; n <- s
P
check "3 sampled" <<'P'
let mut n: i64 = 0; let k = 1; let s = "a"; n <- k ~ s
P
check "4 sampled literal" <<'P'
let mut n: i64 = 0; let k = 1; n <- k ~ "a"
P
check "5 in an on block" <<'P'
let mut n: i64 = 0; let k = 1; on k { n <- "s" }
P
