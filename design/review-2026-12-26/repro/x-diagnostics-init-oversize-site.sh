#!/bin/sh
# Title: the failure of an array::init past the element limit has no position in
#        a fused program, and under the node-walk names array.gx and prints the
#        list of every package
# Command: sh design/review-2026-12-26/repro/x-diagnostics-init-oversize-site.sh [GRAPHIX]
# Expected: one line naming the call, line 2 column 10, in both, as an integer
#   division by zero there is.
# Observed (0ea245d8e): fused, "collection init size 20000000 exceeds the 16777216
#   element limit" and no more; --no-fusion, ".. in module /array\n included from
#   expr mod core;\nmod array;\nmod args; .. mod gui at line: 16, column: 12", 20 lines.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
printf '%s\n' 'let n = 20000000;
let xs = array::init(n, |i| i);
sys::exit(sys::time::after_idle(duration:200.ms, 0));
array::len(xs)' > "$D/p.gx"
for m in "" --no-fusion; do
    echo "--- $m"; timeout -s KILL 30 "$G" --no-cache $m "$D/p.gx" 2>&1
done
