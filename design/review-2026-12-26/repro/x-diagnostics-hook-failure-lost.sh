#!/bin/sh
# Title: a user's Display, Ord or Eq implementation that produces no value is
#        replaced by a made-up answer, and the shell says nothing
# Command: sh design/review-2026-12-26/repro/x-diagnostics-hook-failure-lost.sh [GRAPHIX]
# Expected: a line on stderr naming the implementation, as for every other
#   failure of a running program (graphix::failure, which the shell shows).
# Observed (0ea245d8e): 1 prints "W(1)" and 2 prints [3, 1, 2] unsorted, stderr
#   empty. With RUST_LOG=warn the warnings exist, under the target
#   graphix_compiler::node::coretraits.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
printf '%s\n' 'type W = Abstract<i64>;
impl Display for W { let fmt = |w| select w.0 { 0 => "zero", _ => never() } };
sys::exit(sys::time::after_idle(duration:200.ms, 0));
"[W(1)]"' > "$D/1.gx"
printf '%s\n' 'type W = Abstract<i64>;
impl Ord for W { let cmp = |a, b| select (a.0, b.0) { (x, y) if x == y => `Equal, _ => never() } };
let r = array::sort([W(3), W(1), W(2)]);
sys::exit(sys::time::after_idle(duration:200.ms, 0));
array::map(r, |x| x.0)' > "$D/2.gx"
for p in 1 2; do
    for l in "" warn; do
        echo "--- $p RUST_LOG=$l"; [ -z "$l" ] && unset RUST_LOG || export RUST_LOG=$l
        timeout -s KILL 30 "$G" --no-cache "$D/$p.gx" 2>&1
    done
done
