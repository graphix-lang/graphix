#!/bin/bash
# t-scheme: the inferred type the REPL, the editor and the debugger show lists
#   a union's members in a random order, different from run to run
# command:  bash t-scheme-readoff-union-order.sh [path to graphix]
# expected: the same type line in every run (`-> ['a, 'b]`, the written order)
# observed: `-> ['a, 'b]` in about half the runs and `-> ['b, 'a]` in the rest
B=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
cat > "$D/u.gx" <<'GX'
let ch = |c, a, b| select c { true => a, false => b };
sys::time::timer(duration:1.s, true)
GX
for _ in 1 2 3 4 5 6 7 8 9 10 11 12; do
  timeout -s KILL 30 "$B" --no-cache debug --run "$D/u.gx" -c 'print ch' 2>&1 \
    | sed -n "s/^\(ch: fn(.*) -> \[[^]]*\]\) = .*/\1/p"
done | sort | uniq -c
