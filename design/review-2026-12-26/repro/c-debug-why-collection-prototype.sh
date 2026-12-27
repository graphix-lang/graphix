#!/bin/bash
# `why` through a collection callback accounts for the prototype call, which never runs
# Command: ./c-debug-why-collection-prototype.sh   (graphix debug -c 'print x' -c 'why m')
# Expected: x is the elements 10 and 20 alone; why m says slot 1's select takes arm 1, whose
#   sample waits for its trigger, and follows e.
# Observed: a third x with no value, never written; why m says of the callback's call
#   '("nop")(collection_element)' that 'the select's argument has had no value', and never names e.
G=${G:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); S=$D/s.sock
finish() { pkill -KILL -f -- "--debug=$S"; wait 2>/dev/null; rm -rf "$D"; }
trap finish EXIT
start() { timeout -s KILL 60 "$G" --no-cache "$@" --debug="$S" "$D/p.gx" >"$D/out" 2>"$D/err" & for _ in $(seq 100); do [ -S "$S" ] && break; sleep 0.1; done; sleep 0.5; }
ask() { timeout -s KILL ${T:-20} "$G" debug "$S" "$@"; echo "[client exit=$?]"; }
cat >"$D/p.gx" <<"EOF"
let e = sys::time::timer(duration:1000.s, false);
let xs = [10, 20];
let m = array::map(xs, |x| select x { 10 => e ~ 1, _ => 0 });
m
EOF
start --no-fusion
ask -c "print x" -c "why m"
