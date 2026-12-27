#!/bin/sh
# Two statements swapped change the check's verdict: held union choices are paid in arrival order
# Command: sh x-typecheck-bounds-held-union-order.sh /path/to/graphix
# Expected: both orders of the same two statements get one verdict.
# Observed: "use first" exits 0; "write first" is refused:
#   type mismatch [i64, Array<i64>] does not contain Array<f64>
# The same by argument: two([2], [1.5]) is accepted, two(id([2]), [1.5]) refused.
G=${1:-graphix}
D=$(mktemp -d)
defs='let id = |x: ['"'a, Array<'a>"']| x;
let two = |x: ['"'a, Array<'a>], y: ['a, Array<'a>"']| x;'
try() {
  printf '%s\n%s\n0\n' "$defs" "$2" > "$D/p.gx"
  timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" > "$D/out" 2>&1
  echo "$1: exit=$? $(tail -1 "$D/out")"
}
try "use first  " 'let mut v = never(); let t = two(v, [1.5]); v <- id([2]);'
try "write first" 'let mut v = never(); v <- id([2]); let t = two(v, [1.5]);'
try "direct     " 'two([2], [1.5]);'
try "through id " 'two(id([2]), [1.5]);'
rm -r "$D"
