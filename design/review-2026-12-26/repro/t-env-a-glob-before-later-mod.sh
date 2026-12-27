#!/bin/bash
# A name a glob provides is read before a `mod` further down whose glob provides it too, so moving the
# `mod` turns an accepted program into an ambiguous one.
# Command: bash design/review-2026-12-26/repro/t-env-a-glob-before-later-mod.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: 1 and 2 refused: `x` and `T` may be what the later module brings ("declare the module
#   before the name's first use"), as control A is, or ambiguous, as control B is.
# Observed at 0ea245d8e: 1 prints "a", 2 prints "s". Control B (1 with `mod m` moved up) is refused,
#   "`x` is ambiguous: both `/a` and `/m` provide it".
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
echo 'let x = "a"; type T = string' > "$D/a.gx"; echo 'let x = "m"; let y = "m"; type T = i64; type U = i64' > "$D/m.gx"
run() { echo "== $1"; echo "$2" > "$D/main.gx"
  timeout -s KILL 5 "$G" --no-cache "$D/main.gx" 2>&1 | grep -v '^ *$' | tail -1; }
run '1 a value' 'mod a; use a::*; use m::*; let r = x; mod m; r'
run '2 a type'  'mod a; use a::*; use m::*; let r = cast<T>("s"); mod m; r'
run 'control A: only m has it' 'mod a; use a::*; use m::*; let r = cast<U>("s"); mod m; r'
run 'control B: mod m first'   'mod a; use a::*; use m::*; mod m; let r = x; r'
