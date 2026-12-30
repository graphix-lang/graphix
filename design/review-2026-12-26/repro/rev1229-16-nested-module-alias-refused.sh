#!/bin/bash
# Title: a sibling's function passed on by a nested module (`let s = m0::h0` in a::c) makes a pure Display impl refused (older leftover of rev1229-16)
# Command: GRAPHIX=/path/to/graphix ./nested-alias-refused.sh
# Expected: accepted, prints W2 (h0 is |x| x + 1)
# Head (b02fd936b): refused by --check, "method fmt of trait Display requires #[pure]"
# Base (a09a539e8): refused, the same. With `let s = |x: i64| m0::h0(x)` in a/c.gx both accept.
D=$(mktemp -d); mkdir $D/a
printf 'let h0 = |x: i64| x + 1' > $D/m0.gx; printf 'val h0: fn(x: i64) -> i64;' > $D/m0.gxi
printf 'use super::super::m0;\nlet s = %s' "${BODY:-m0::h0}" > $D/a/c.gx; printf 'val s: fn(x: i64) -> i64;' > $D/a/c.gxi
printf 'use super::m0;\nmod c;\ntype W = Abstract<i64>;\nlet mk = |x: i64| W(x);\nimpl Display for W { let fmt = |w| "W[c::s(w.0)]" }' > $D/a.gx
printf 'type W;\nimpl Display for W;\nval mk: fn(x: i64) -> W;' > $D/a.gxi
printf 'mod m0;\nmod a;\nprintln("[a::mk(1)]");\nsys::exit(sys::time::after_idle(duration:100.ms, 0))' > $D/main.gx
$GRAPHIX --no-cache $D/main.gx
