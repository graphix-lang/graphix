#!/bin/bash
# x-debugger: an eval at a hold (a quiet cycle) changes what a seq's `await` computes.
# usage: GRAPHIX_BIN_DIR=/path/to/bin ./x-debugger-quiet-cycle-await.sh
# Prints the program's lines run alone, then run under a debugger that breaks
# on `n`, evaluates `n + 1` at each break and continues (any quiet cycle while
# held — `eval`, `set`, or `break ... == ...` — triggers the same drop).
# Expected: the same lines. Observed: alone r = 1, 11, 21, .. 91; under the
# debugger r = 1, 21, 41, 61, 81.
B=${GRAPHIX:-${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix}
here=$(cd "$(dirname "$0")" && pwd)
prog=$here/x-debugger-quiet-cycle-await.gx
tmp=$(mktemp -d); sock=$tmp/s.sock
echo "== alone"; timeout -s KILL 30 $B --no-cache $prog
echo "== break n; at each break: eval 'n + 1'; continue"
timeout -s KILL 40 $B --no-cache --debug=$sock $prog 2>/dev/null &
pp=$!
for i in $(seq 1 100); do [ -S $sock ] && break; sleep 0.1; done
timeout -s KILL 20 $B debug $sock -c 'break n' >/dev/null
for i in $(seq 1 12); do
    timeout -s KILL 20 $B debug $sock -c wait -c 'n + 1' -c continue >/dev/null 2>&1 || break
done
wait $pp
rm -rf $tmp
