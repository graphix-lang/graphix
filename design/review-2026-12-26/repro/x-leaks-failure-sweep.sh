#!/bin/sh
# Once a dynamic module holds one function that does not fuse, every cycle walks
# every fusion failure the whole program ever recorded.
#
# run:      sh x-leaks-failure-sweep.sh
# expected: the two programs run as many cycles: they differ only in whether the
#           loaded function (which no cycle calls again) fuses.
# observed: 1500 statements that do not fuse, beside a loaded function that
#           fuses:      ~862,000 cycles in 11 s
#           beside a loaded function that does not: ~517,000 (debug build, ~8 us
#           a cycle more, in FusionCtx::sweep_retired_failures, which
#           relocate_kernels calls at each cycle's start). With no such
#           statements the two are equal.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d)
prog() {
  echo 'let mut n = 0; n <- n + 1; let k = sys::time::timer(duration:1.h, false);'
  i=0; while [ $i -lt "$2" ]; do echo "let q$i = { let c = count(k); c + $i };"; i=$((i+1)); done
  echo "let st = mod d dynamic { sig { use core; val v: fn(x: i64) -> i64 }; source \"let v = |x| $1\" };"
  echo 'sys::time::timer(duration:1.s, true) ~ (n, d::v(1))'
}
for failures in 0 1500; do
  prog 'x + 1' $failures > "$D/fuses.gx"
  prog 'count(x) + x' $failures > "$D/fails.gx"
  for p in fuses fails; do
    printf '%s statements that do not fuse, loaded function %s: ' $failures $p
    timeout -s KILL 12 "$G" --no-cache "$D/$p.gx" 2>&1 | tail -n 1
  done
done
rm -r "$D"
