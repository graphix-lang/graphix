#!/bin/bash
# A lambda held at a union has its parameter fixed as nothing before the
# choice is made, where its result comes from a `$` or a select over it.
#
# Run:      GRAPHIX=/path/to/graphix bash t-bounds-fix-held-lambda-param.sh
# Expected: all accepted: `w: 'b` is a string, so the lambda goes to the
#           function member and q is [i64, null].
# Observed: 1 and 2 refused "fn(q: _) -> i64 goes to no member of ..";
#           3 (the `$` not returned), 4 (q annotated) and 5 (no union) accepted.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
d=$(mktemp -d)
t() { printf '%s\n' "$2" > "$d/p.gx"; out=$(timeout -s KILL 30 "$G" --no-cache --check "$d/p.gx" 2>&1); echo "$1 exit=$? $(echo "$out" | grep mismatch)"; }
F="let f = |k: [fn(x: 'a) -> i64, 'b], v: 'a, w: 'b| -> i64 0; let n: [i64, null] = 1;"
t 1 "$F f(|q| q\$ + 1, n, \"s\")"
t 2 "$F f(|q| select q { null as _ => 0, i64 as i => i }, n, \"s\")"
t 3 "$F f(|q| { let z = q\$; 0 }, n, \"s\")"
t 4 "$F f(|q: [i64, null]| q\$ + 1, n, \"s\")"
t 5 "let f = |k: fn(x: 'a) -> i64, v: 'a, w: 'b| -> i64 0; let n: [i64, null] = 1; f(|q| q\$ + 1, n, \"s\")"
rm -rf "$d"
