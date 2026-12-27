#!/bin/bash
# Two `use` statements that change places change what a name means, when one is a glob that brings the
# other's first segment.
# Command: bash design/review-2026-12-26/repro/x-scoping-use-order-with-glob.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: a list's declarations are in force throughout it, whatever their order, so both blocks
#   give one answer (or both are refused).
# Observed at 0ea245d8e: (5, "a::sub"): the same two imports, two values of two types.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
mkdir "$D/a"; echo 'mod sub; let y = 1' > "$D/a/mod.gx"
echo 'let x = "a::sub"' > "$D/a/sub.gx"; echo 'let x = 5' > "$D/sub.gx"
cat > "$D/main.gx" <<'GX'
mod a;
mod sub;
let r1 = { use sub::x; use a::*; let z = 1; x };
let r2 = { use a::*; use sub::x; let z = 1; x };
(r1, r2)
GX
timeout -s KILL 5 "$G" --no-cache "$D/main.gx" 2>&1 | tail -4
