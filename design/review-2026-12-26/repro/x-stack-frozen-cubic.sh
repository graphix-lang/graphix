#!/bin/bash
# The check is cubic in the lets of a function body that flow one into the next
# (compute_frozen / frozen_slot walks each slot's whole chain again and unions one part a link).
# Run: bash x-stack-frozen-cubic.sh [graphix binary]
# Expected: time about linear in the lets, as the control (the same body with its return type written).
# Observed (0ea245d8e, debug build, ms): 125 lets ~185, 250 ~380, 500 ~1700, 1000 ~11000; the control ~170 at 1000.
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -r "$D"' EXIT
for n in 125 250 500 1000; do
  python3 - "$n" "$D" <<'PY'
import sys
n, d = int(sys.argv[1]), sys.argv[2]
body = "let x0 = z;\n" + "".join(f"  let x{i} = g(x{i-1});\n" for i in range(1, n)) + f"  x{n-1}\n"
for name, ret in (("inferred", ""), ("written", " -> i64")):
    open(f"{d}/{name}.gx", "w").write(f"let g = |a| a;\nlet f = |z: i64|{ret} {{\n  {body}}};\nf(1)\n")
PY
  for p in inferred written; do
    s=$(date +%s%N); timeout -s KILL 120 "$G" --no-cache --check "$D/$p.gx" >/dev/null 2>&1; r=$?
    echo "lets=$n $p exit=$r $(( ($(date +%s%N) - s) / 1000000 ))ms"
  done
done
