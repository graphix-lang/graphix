#!/bin/bash
# `#[pure]` and `#[sync]` refuse pure functions, and `#[async]` accepts them, where the definition's own
# check guessed at a call: what it could not resolve yet is stored as async on the definition, and the
# instances, which know, never correct it.
# Command: bash design/review-2026-12-26/repro/c-lambda-b-pure-refuses-pure-calls.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: every `#[pure]` and `#[sync]` program prints its value, and the `#[async]` one is refused.
# Observed at 0ea245d8e: the lines marked `refused` are refused, "this function is not a pure function of
#   its arguments" ("this function is async" for `#[sync]`); each control, which differs only in the point
#   at issue, prints its value; the `#[async]` one prints 1.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
run() { echo "$2" > "$D/p.gx"; echo "$1: $2"; echo "    => $(timeout -s KILL 3 "$G" --no-cache "$D/p.gx" 2>/dev/null | head -1 | grep . || timeout -s KILL 3 "$G" --no-cache "$D/p.gx" 2>&1 | grep -o '#\[[a-z]*\]: this function[^-—]*' | tail -1)"; }
A='let app = |f, x: i64| f(x);'
# the callee wraps a trait method (every `array::max`, `all`, `sum`, `is_empty`, ..)
run refused 'let s = #[pure] |a: Array<i64>| array::max(a); s([1])'
run refused 'let s = #[sync] |a: Array<i64>| array::max(a); s([1])'
run control 'let s = #[pure] |a: Array<i64>| Collection::max(a); s([1])'
run accepted 'let s = #[async] |a: Array<i64>| array::max(a); s([1])'
# an argument beside a callback whose type the check has not fixed yet
run refused "$A let s = #[pure] |t: i64| app(|v| v, t + 1); s(1)"
run control "$A let s = #[pure] |t: i64| { let z: i64 = t + 1; app(|v| v, z) }; s(1)"
# a call that leaves a label with a function default out
D1='let app = |#f = |v: i64| v, x: i64| f(x);'
run refused "$D1 let s = #[pure] |t: i64| app(t); s(1)"
run control "$D1 let s = #[pure] |t: i64| app(#f: |v: i64| v, t); s(1)"
