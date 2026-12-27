#!/bin/bash
# A union member the check tries and drops leaves its foreign write recorded:
# a module with an interface is refused though it decides nothing outside.
#
# Command: bash t-tvar-a-failed-trial-foreign-write.sh [path/to/graphix]
#
# Expected: exit=0 for all three. The module's call passes `(null, [])`,
#   which only the member `(null, Array<'b>)` holds: 'a is left as it was.
# Observed at 0ea245d8e:
#   refused  exit=1  "the check decides a type the code around the module
#                     left open: annotate `h`"
#   mirrored exit=0  (the same program, each pair's two fields swapped)
#   inline   exit=0  (the module's statement written in main.gx)
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d "${TMPDIR:-/tmp}/t-tvar-a.XXXXXX")
trap 'rm -rf "$D"' EXIT
check() { # name main module
    mkdir -p "$D/$1"
    printf '%s\n' "$2" > "$D/$1/main.gx"
    printf 'val e: i64\n' > "$D/$1/m.gxi"
    printf '%s\n' "$3" > "$D/$1/m.gx"
    out=$(timeout -s KILL 30 "$G" --no-cache --check "$D/$1/main.gx" 2>&1)
    echo "$1 exit=$? $(printf '%s' "$out" | tail -1)"
}
check refused "let g = |x: [('a, i64), (null, Array<'b>)]| x;
let h = {f: g};
h.f((null, [\"z\"]));
mod m;
m::e" 'let e = { super::h.f((null, [])); 0 }'
check mirrored "let g = |x: [(i64, 'a), (Array<'b>, null)]| x;
let h = {f: g};
h.f(([\"z\"], null));
mod m;
m::e" 'let e = { super::h.f(([], null)); 0 }'
check inline "let g = |x: [('a, i64), (null, Array<'b>)]| x;
let h = {f: g};
h.f((null, [\"z\"]));
let e = { h.f((null, [])); 0 };
e" 'let e = 0'
