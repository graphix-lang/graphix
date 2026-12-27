#!/bin/bash
# `set f = |x| ..` is refused: a function literal is said not to be an expression
# Command: ./c-debug-set-lambda-refused.sh
# Expected: both sets write g, and g(1) becomes 100.
# Observed: the literal is refused with 'a value is an expression'; the same literal in a block works.
G=${G:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); S=$D/s.sock
finish() { pkill -KILL -f -- "--debug=$S"; wait 2>/dev/null; rm -rf "$D"; }
trap finish EXIT
start() { timeout -s KILL 60 "$G" --no-cache "$@" --debug="$S" "$D/p.gx" >"$D/out" 2>"$D/err" & for _ in $(seq 100); do [ -S "$S" ] && break; sleep 0.1; done; sleep 0.5; }
ask() { timeout -s KILL ${T:-20} "$G" debug "$S" "$@"; echo "[client exit=$?]"; }
cat >"$D/p.gx" <<"EOF"
let mut g = |x: i64| -> i64 x + 1;
let t = sys::time::timer(duration:0.1s, true);
let r = g(t ~ 1);
"up"
EOF
start
ask -c "set g = |x: i64| -> i64 x * 100"
ask -c "set g = { let n = 100; |x: i64| -> i64 x * n }"
sleep 0.5; ask -c "print r"
