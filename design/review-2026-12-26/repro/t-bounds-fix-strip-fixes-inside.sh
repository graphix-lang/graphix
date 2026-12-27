#!/bin/bash
# Paying a `$` (or `?`) fixes the parameters and referents inside its operand:
# a later use of the same function or reference is refused, by statement order.
#
# Run:      GRAPHIX=/path/to/graphix bash t-bounds-fix-strip-fixes-inside.sh
# Expected: all six accepted. Each pair is one program in two orders, or the
#           same program with the `$` bound once, or with no `$`.
# Observed: 1 refused "i64 does not contain [i64, null]", 2 and 3 accepted;
#           4 refused "null does not contain i64", 5 accepted, 6 accepted.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
d=$(mktemp -d)
t() { printf '%s\n' "$2" > "$d/p.gx"; out=$(timeout -s KILL 30 "$G" --no-cache --check "$d/p.gx" 2>&1); echo "$1 exit=$? $(echo "$out" | grep mismatch)"; }
P='let c = true; let g = select c { true => |v| [v], false => null }; let n: [i64, null] = 1;'
t 1 "$P let r = g\$(1); let s = g\$(n); (r, s)"
t 2 "$P let s = g\$(n); let r = g\$(1); (r, s)"
t 3 "$P let h = g\$; let r = h(1); let s = h(n); (r, s)"
Q='let c = true; let mut last = null;'
t 4 "$Q let r = select c { true => &mut last, false => null }; let q = r\$; *q <- 5; last"
t 5 "$Q let q = &mut last; *q <- 5; last"
t 6 "$Q let r = [&mut last]; let q = r[0]\$; *q <- 5; last"
rm -rf "$d"
