#!/bin/bash
# In a forked branch each delivery compares a variable's readers pairwise
#
# Command: bash x-parallel-reader-quadratic.sh [graphix binary]
# Expected: a forked run is about as fast as the serial one or faster, and
#           twice the slots take twice the time, in both programs.
# Observed (debug build at 0ea245d8e, default GRAPHIX_PAR=auto against off):
#             slots    let k: off  auto    read n: off  auto
#              8000           2.2   2.8
#             16000           4.7   8.5            3.5   1.9
#             32000           9.1  31.4            8.5   4.8
#           `let k = n * m` in `work` is delivered inside the statement's
#           branch and read by every slot; the control's slots read `n`,
#           which the runtime delivers before any branch exists. The two
#           programs do the same work and print the same lines.
B=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
prog() { # slots, the binding each slot reads
    cat <<P
let mut n = 0; n <- select n { i if i < 40 => i + 1, _ => never() };
let xs = array::init($1, |i| i);
let work = |m: i64| {
  let k = n * m;
  let rs = array::map(xs, |x| { let mut c = 0; c <- $2 ~ x; c + $2 });
  array::len(rs) + k
};
let a = work(2);
let b = work(3);
select n { 40 => sys::exit(n ~ 0), _ => never() };
(n, a, b)
P
}
TIMEFORMAT=%R
for s in 8000 16000 32000; do
    for v in k n; do
        prog $s $v > "$D/p.gx"
        for m in off auto; do
            t=$( { time GRAPHIX_PAR=$m timeout -s KILL 150 "$B" --no-cache "$D/p.gx" > /dev/null; } 2>&1 | tail -1)
            echo "slots=$s reads=$v GRAPHIX_PAR=$m ${t}s"
        done
    done
done
