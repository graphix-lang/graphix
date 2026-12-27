#!/bin/bash
# The check accepts, and the build refuses, a generic lambda bound at a written function type that
# names a type of a module declared further down.
# Command: bash design/review-2026-12-26/repro/x-scoping-fn-annotation-above-mod.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: --check and the run agree: both print "s", as with the `mod` moved above the `let`, or
#   both refuse, naming the `mod` to move.
# Observed at 0ea245d8e: `--check` exits 0 and the run is refused: "an instance at fn(x: a::N) -> a::N
#   of a definition typed fn(x: '_1: unbound within '_2: unbound) -> '_2: unbound".
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
echo 'type N = string; let k = 1' > "$D/a.gx"
run() { echo "== $1"; printf '%s\n' "$2" > "$D/main.gx"
  timeout -s KILL 20 "$G" --no-cache --check "$D/main.gx"; echo "check exit=$?"
  timeout -s KILL 5 "$G" --no-cache "$D/main.gx" 2>&1 | tail -2; }
run 'by path'           'let f: fn(x: a::N) -> a::N = |x| x; mod a; f("s")'
run 'by import'         'let f: fn(x: N) -> N = |x| x; use a::N; mod a; f("s")'
run 'control: mod first' 'mod a; let f: fn(x: a::N) -> a::N = |x| x; f("s")'
