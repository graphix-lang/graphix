#!/bin/bash
# `break T == EXPR` accepts a value T can never equal, and never holds
# Command: ./c-debug-break-type-mismatch.sh
# Expected: 'break i == 3' (i is an i32) is refused as the language refuses 'i == 3' and as
#   'set i = 3' is refused.
# Observed: the break is accepted, i passes 3 and the wait is killed by its 4 s timeout
#   (exit=137); the same break on i32:3 holds.
G=${G:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); S=$D/s.sock
finish() { pkill -KILL -f -- "--debug=$S"; wait 2>/dev/null; rm -rf "$D"; }
trap finish EXIT
start() { timeout -s KILL 60 "$G" --no-cache "$@" --debug="$S" "$D/p.gx" >"$D/out" 2>"$D/err" & for _ in $(seq 100); do [ -S "$S" ] && break; sleep 0.1; done; sleep 0.5; }
ask() { timeout -s KILL ${T:-20} "$G" debug "$S" "$@"; echo "[client exit=$?]"; }
cat >"$D/p.gx" <<"EOF"
let t = sys::time::timer(duration:0.2s, true);
let mut i = i32:0;
i <- t ~ (i + i32:1) % i32:5;
i
EOF
start
ask -c "set i = 3"
ask -c "eval i == 3"
T=4 ask -c "break i == 3" -c "wait"
T=4 ask -c "break i == i32:3" -c "wait"
