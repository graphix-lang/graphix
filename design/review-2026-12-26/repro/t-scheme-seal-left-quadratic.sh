#!/bin/bash
# t-scheme: SchemeGraph::seal_closing finds a leftover check already listed by a
#   linear scan (left_raw.iter().position(|e| e.same(l))): sealing a definition
#   takes time quadratic in the checks left to its instances
# command:  bash t-scheme-seal-left-quadratic.sh [path to graphix]
# expected: `x.a < y.a` costs what `x.a + y.a` does, about double at each level (each
#           level calls the one below twice, so its scheme holds twice as much)
# observed (debug build): `x < y` 13 levels 1.0 s, 14 3.3 s, 15 11.8 s; `x + y`
#           0.4 s, 0.7 s, 1.4 s. 11 of 12 stack samples at 16 levels are in
#           Left::same under seal_closing.
B=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
for n in 12 13 14 15; do
  for op in '<' '+'; do
    { echo "let f0 = |x, y| x.a $op y.a;"
      for ((i = 1; i < n; i++)); do
        echo "let f$i = |x, y| (f$((i-1))(x, y), f$((i-1))(x, y)).0;"
      done; echo 0; } > "$D/p.gx"
    s=$(date +%s.%N)
    timeout -s KILL 60 "$B" --no-cache --check "$D/p.gx" >/dev/null 2>&1
    awk -v a="$s" -v b="$(date +%s.%N)" -v n=$n -v op="$op" -v rc=$? \
      'BEGIN { printf "levels=%d  x %s y: %.2fs\n", n, op, b - a }'
  done
done
