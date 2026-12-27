#!/bin/bash
# t-scheme: the type shown for a function that returns a field of its
#   unannotated parameter says the function returns nothing (`-> _`)
# command:  bash t-scheme-readoff-projection-bottom.sh [path to graphix]
# expected: a result type that is a variable, e.g. `h: fn(r: 'a) -> 'b`
#           (id is shown as `fn(r: 'a) -> 'a`)
# observed: h: fn(r: 'a) -> _   and   w: fn(r: 'a) -> _
#           while `h({a: 1})` is i64 1 and `w({a: 2, b: 3})` is a struct
B=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
cat > "$D/p.gx" <<'GX'
let h = |r| r.a;
let w = |r| { r with a: 1 };
let id = |r| r;
let u = (h({a: 1}), w({a: 2, b: 3}));
sys::time::timer(duration:1.s, true)
GX
timeout -s KILL 30 "$B" --no-cache debug --run "$D/p.gx" -c 'print h' -c 'print w' -c 'print id' -c 'print u' 2>&1 | head -20
