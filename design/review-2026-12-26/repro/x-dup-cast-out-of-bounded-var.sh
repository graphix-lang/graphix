#!/bin/bash
# x-dup: a cast out of a declared type variable is judged by the variable's
# lower bounds only, never by its declared bound, so a source the check refuses
# when the parameter names its type is accepted when it is a variable bounded
# by that type.
#
# command:  bash x-dup-cast-out-of-bounded-var.sh [path to graphix]
# expected: all four refused: design/abstract_cast.md ("No impl, no crossing")
#           has the check refuse a cast whose source holds an abstract type
#           with no impl, and `Type::holds_ref` says a cast refuses a source
#           that holds a reference
# observed: refused   type W = Abstract<i64>; let f = |x: W| cast<string>(x); f(W(1))
#           accepted  type W = Abstract<i64>; let f = 'a: W |x: 'a| cast<string>(x); f(W(1))
#           refused   let f = |x: &i64| cast<i64>(x); let z = 1; f(&z)
#           accepted  let f = 'a: &i64 |x: 'a| cast<i64>(x); let z = 1; f(&z)
# run, each accepted one answers InvalidCast at every call.
B=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
f=$(mktemp --suffix=.gx)
trap 'rm -f "$f"' EXIT
while IFS= read -r p; do
    printf '%s\n' "$p" > "$f"
    if timeout -s KILL 30 "$B" --no-cache --check "$f" >/dev/null 2>&1; then r=accepted; else r="refused "; fi
    echo "$r  $p"
done <<'GX'
type W = Abstract<i64>; let f = |x: W| cast<string>(x); f(W(1))
type W = Abstract<i64>; let f = 'a: W |x: 'a| cast<string>(x); f(W(1))
let f = |x: &i64| cast<i64>(x); let z = 1; f(&z)
let f = 'a: &i64 |x: 'a| cast<i64>(x); let z = 1; f(&z)
GX
