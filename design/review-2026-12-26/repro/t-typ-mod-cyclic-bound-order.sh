#!/bin/bash
# Whether a typedef whose parameter bound reaches itself is refused depends on
# the order its block declares the types in.
#
# usage: t-typ-mod-cyclic-bound-order.sh [graphix binary]
#
# expected: one verdict for all six orders of the same three declarations
#   (a list's type declarations are in force throughout it), the refusal
#   "recursive type D names itself in the bound of 'b"
# observed: refused where D is declared last (2 of 6), accepted otherwise
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
W=$(mktemp -d)
trap 'rm -rf "$W"' EXIT
D="type D<'a, 'b: Q> = \`X('a, 'b);"
P="type P<'p> = [\`N, \`C(D<'p, i64>)];"
Q="type Q = [i64, \`Z(P<i64>)];"
for o in "$D $P $Q" "$D $Q $P" "$P $D $Q" "$P $Q $D" "$Q $P $D" "$Q $D $P"; do
    printf '%s\n0\n' "$o" > "$W/t.gx"
    if out=$(timeout -s KILL 30 "$G" --check "$W/t.gx" 2>&1); then
        echo "accepted: $o"
    else
        echo "refused:  $o"
        grep -o "recursive type .*" <<< "$out"
    fi
done
