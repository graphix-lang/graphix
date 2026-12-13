#!/bin/bash
# A `use` in a later REPL input changes what a name means inside a function
# an earlier input defined, in every instance built afterwards, while the
# instance keeps the types of the definition's check: a value of the wrong
# type is computed with, and the shell aborts.
#
# Command:
#   bash design/review-2026-12-12/repro/x-scoping-later-use-rebinds-earlier-function.sh
#   (GRAPHIX=/path/to/graphix to pick the binary)
#
# Expected: `f` was defined while `n` was `str::len`, so `f("s")` is
#   ("s", 4) in case 1 and ("s", 3) in case 2, as a `let` re-binding of `n`
#   would leave it. In case 3 `f("a")` is ("a", 1).
# Observed (debug build at 35c244f57):
#   case 1: ("s", 139755018267185)   a string's pointer plus one, typed i64
#   case 2: the shell aborts: "fused call returned a Value whose shape (disc
#           0x400) does not match its declared return type"
#   case 3: `f("a")` is refused "in the instance of f("a") at this call site
#           .. cannot resolve Collection::count": a glob shadowed the prelude
#           name the function was checked with.
#   case 4 (--no-fusion): a standing `fresh` block defined before the `use`
#           reports "arith error" at its next start, with no new call at all.
#   case 5: a debugger session's `use array::max` stops a running program:
#           its fresh block prints v=3 .. v=6, then "binding the callee
#           failed .. an instance at fn(a: i64, @args: i64) -> i64 of a
#           definition typed fn<'a: Ordered>(a: Array<'a>) -> Option<'a>".
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-12/bin/graphix}
run() { timeout -s KILL 30 "$G" --no-cache -n -i "$@" 2>&1 | head -12; echo; }

echo "--- case 1: a re-use changes an earlier function's value"
run <<'GX'
use str::len as n;
let f = |x: 'a| (x, n("abc") + 1);
f(0)
use str::trim as n;
f("s")
GX

echo "--- case 2: the same, aborting"
run <<'GX'
use str::trim as n;
let f = |x: 'a| (x, str::len(n(" abc ")));
f(0)
use str::len as n;
f("s")
GX

echo "--- case 3: a first glob shadows a prelude name an earlier function reads"
run <<'GX'
let f = |x: 'a| (x, count(x));
f(1)
use Collection::*;
f("a")
GX

echo "--- case 4: a standing fresh block, node-walk"
run --no-fusion <<'GX'
use str::len as n;
let k = 0;
let v = fresh k { n("abc") + k };
v
use str::trim as n;
k <- 1
v
GX

echo "--- case 5: a debugger's use breaks the program it watches"
D=$(mktemp -d)
cat > "$D/prog.gx" <<'GX'
let clk = sys::time::timer(duration:300.ms, true);
let k = 0;
k <- clk ~ k + 1;
let v = fresh k { max(k, 3) };
println("v=[v]")
GX
( timeout -s KILL 10 "$G" --no-cache --debug="$D/sock" "$D/prog.gx" > "$D/out.txt" 2>&1 ) &
PID=$!
sleep 2
timeout -s KILL 6 "$G" debug "$D/sock" -c 'use array::max' 2>&1 | head -5
wait $PID
grep -v '^null$' "$D/out.txt" | cut -c1-400 | head -12
rm -rf "$D"
