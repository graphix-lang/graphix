#!/bin/bash
# t-scheme: SchemeGraph::map_types walks a shared type as a tree
#   (collapse_self has no memo): the check takes time 2^n in the depth of a
#   shared type that a generic function inside a definition captures
# command:  bash t-scheme-map-types-dag-exponential.sh [path to graphix]
# expected: flat in n, as with the parameter `x` left unannotated (the last column)
# observed (debug build): `'a: Any |x: 'a|` 22 0.4 s, 24 1.3 s, 26 4.7 s, 28 18 s; `|x|` 0.15 s at each
B=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
prog() { # n, the parameter's header
  printf "let f = %s { let a0 = (x, x);" "$2"
  for ((i = 1; i < $1; i++)); do printf " let a$i = (a$((i-1)), a$((i-1)));"; done
  printf " let g = |y| (a$(($1-1)), y); (g(1), g) };\nf(1).0.1\n"
}
t() {
  local s=$(date +%s.%N)
  timeout -s KILL 60 "$B" --no-cache --check "$D/p.gx" >/dev/null 2>&1
  local rc=$?
  awk -v a="$s" -v b="$(date +%s.%N)" -v rc=$rc 'BEGIN { printf "%.2fs (rc %d)", b - a, rc }'
}
for n in 18 22 24 26 28; do
  prog $n "'a: Any |x: 'a|" > "$D/p.gx"; A=$(t)
  prog $n "|x|" > "$D/p.gx"; O=$(t)
  echo "n=$n  declared 'a: $A   unannotated: $O"
done
