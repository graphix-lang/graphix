#!/bin/bash
# Building a select over a deep variant or tuple type overflows the stack
# (Type::detach_open_refs_memo guards some arms, not Tuple/Set/Variant/Abstract/Settled).
# Run: bash x-stack-detach-overflow.sh [graphix binary]
# Expected: every line exit=0, as --check gives.
# Observed (0ea245d8e, debug build): --check exit=0 throughout; the build (--expand) and a plain run abort,
#   exit=134 "thread 'graphix-runtime' has overflowed its stack":
#   a chain of typedefs: 6000 exit=0, 8000 and 20000 exit=134;
#   a chain of lets given to a generic function that selects on it: 12000 exit=0, 20000 exit=134.
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -r "$D"' EXIT
try() {
  for m in --check --expand; do
    timeout -s KILL 120 "$G" --no-cache $m "$D/$1.gx" >/dev/null 2>"$D/err"; r=$?
    echo "$1 n=$2 $m exit=$r $(grep -a -m1 -o 'has overflowed its stack' "$D/err")"
  done
}
for n in 6000 8000 20000; do
  python3 - "$n" > "$D/types.gx" <<'PY'
import sys
n = int(sys.argv[1])
s = "type A0 = [`Z];\n" + "".join(f"type A{i} = [`N(A{i-1}), `Z];\n" for i in range(1, n))
print(s + f"let f = |x: A{n-1}| x;\nlet y = f(`Z);\nselect y {{ `Z => 0, `N(a) => 1 }}")
PY
  try types "$n"
done
for n in 12000 20000; do
  python3 - "$n" > "$D/lets.gx" <<'PY'
import sys
n = int(sys.argv[1])
s = "let x0 = 1;\n" + "".join(f"let x{i} = (x{i-1}, 1);\n" for i in range(1, n))
print(s + f"let g = |a| select a {{ (a, _) => 1 }};\ng(x{n-1})")
PY
  try lets "$n"
done
