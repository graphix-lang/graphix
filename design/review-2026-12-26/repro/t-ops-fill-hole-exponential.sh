#!/bin/bash
# Type::fill_hole walks a shared type as a tree: every application of a
# constructor (`Map<K, '_>`) rebuilds nothing but visits K once per path.
#
# Run:      GRAPHIX=/path/to/graphix ./t-ops-fill-hole-exponential.sh
# Expected: both columns flat: a chain of n shared pairs is n nodes.
# Observed (dev build): the array column stays at 0.16 s, the map column
#           doubles with each level: 20 0.3 s, 22 0.7 s, 24 2.5 s, 26 9.5 s.
GRAPHIX=${GRAPHIX:-graphix}
d=$(mktemp -d)
gen() { # levels, the argument of f
  echo 'let x0 = 1;'
  for i in $(seq 1 "$1"); do echo "let x$i = (x$((i-1)), x$((i-1)));"; done
  echo 'let f = |c: Collection| Collection::map(c, |v| (v, 1));'
  echo "f($2)"
}
for n in 20 22 24 26; do
  gen $n "[x$n]" > "$d/arr.gx"
  gen $n "{x$n => 1}" > "$d/map.gx"
  for k in arr map; do
    s=$(date +%s%N)
    timeout -s KILL 60 "$GRAPHIX" --no-cache --check "$d/$k.gx" >/dev/null 2>&1; rc=$?
    echo "$n $k $((($(date +%s%N) - s) / 1000000))ms exit=$rc"
  done
done
rm -r "$d"
