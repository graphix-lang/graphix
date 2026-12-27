#!/bin/sh
# Title: checking `==` (or a map key, sort, uniq) over a named type that names its parameter twice is O(2^n) in its nesting
# Command: sh x-rerun-1-rep-ambiguity-dag-exponential.sh
# Expected: flat (~0.14 s, all startup), as the same program is without the `==` ("plain") and with a
#   struct literal in place of the named type
# Observed (debug build): == n=16 0.18 s, n=20 0.7 s, n=22 2.6 s, n=24 10 s; plain 0.14 s at every n
GX=${GX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
WORK=${WORK:-/home/eric/tmp/review-2026-12-26/work/x-rerun-1/dag}
mkdir -p "$WORK"
for last in 'x == x' 'x'; do
    for n in 16 20 22 24; do
        {
            echo "type P<'a, 'b> = {a: 'a, b: 'b};"
            echo "let mk = |x: 'a| -> P<'a, 'a> {a: x, b: x};"
            echo "let x0 = 1;"
            i=1
            while [ $i -le $n ]; do echo "let x$i = mk(x$((i - 1)));"; i=$((i + 1)); done
            echo "let x = x$n;"
            echo "$last"
        } > "$WORK/dag.gx"
        s=$(date +%s%N)
        timeout -s KILL 60 "$GX" --no-cache --check "$WORK/dag.gx" > /dev/null 2>&1
        echo "$last n=$n exit=$? $((($(date +%s%N) - s) / 1000000)) ms"
    done
done
