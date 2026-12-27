#!/bin/bash
# Title: whether a value may go to the open member of a union depends on when it arrives
# Run: ./t-bounds-relate-held-choice-order.sh   (GRAPHIX=<binary> to use another build)
# Expected: the two programs of each pair get one verdict. They differ only in a constant
#   named by a `let` (1), the order of two statements (2), or of two parameters (3).
#   design/tvar_constraints.md: "statement order does not change the verdict".
# Observed: the first program of each pair is accepted, the second refused with
#   "goes to no member of [..]: what reached the union before it decided 'b as ..".
B=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() {
  printf '%s\n' "$2" > "$D/p.gx"
  if timeout -s KILL 30 "$B" --check "$D/p.gx" > "$D/out" 2>&1; then echo "$1 accepted"
  else echo "$1 refused:$(grep -m1 'goes to no member' "$D/out")"; fi
}
F="let f = |v: [Array<i64>, 'b], w: 'b| v;"
check 1a "$F f([true], [\"s\"])"
check 1b "$F let z = true; f([z], [\"s\"])"
G="let f = |k: fn(x: 'a) -> i64, v: [Array<'a>, 'b], w: 'b| w; let mut k = never();"
check 2a "$G k <- |x: i64| x; let r = f(k, [\"s\"], 1); r"
check 2b "$G let r = f(k, [\"s\"], 1); k <- |x: i64| x; r"
check 3a "let f = |k: fn(x: 'a) -> i64, v: [Array<'a>, 'b], w: 'b| w; f(|x: i64| x, [\"s\"], 1)"
check 3b "let f = |v: [Array<'a>, 'b], k: fn(x: 'a) -> i64, w: 'b| w; f([\"s\"], |x: i64| x, 1)"
