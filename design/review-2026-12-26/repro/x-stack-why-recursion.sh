#!/bin/bash
# `graphix debug` cannot read the answer to `why` for a binding a recursion 30 or more calls deep computes:
# the answer nests past the depth serde_json reads.
# Run: bash x-stack-why-recursion.sh [graphix binary]
# Expected: at every depth the answer, cut where it has followed enough (`never()` never has a value).
# Observed (0ea245d8e): 25 and 29 answer; 30, 50 and 200 end the client with
#   "Error: recursion limit exceeded at line 1 column 44..", exit 1, and the `info` after it is not answered.
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -r "$D"' EXIT
for n in 25 29 30 50 200; do
  printf 'let rec f = |n: i64| -> i64 select uniq(n) { 0 => never(), n => 1 + f(n - 1) };\nlet last = f(%s);\nlast\n' "$n" > "$D/p.gx"
  timeout -s KILL 60 "$G" --no-cache debug --run "$D/p.gx" -c 'why last' -c info >"$D/out" 2>&1; r=$?
  echo "deep=$n exit=$r lines=$(wc -l <"$D/out") $(grep -a -m1 'recursion limit' "$D/out")"
done
