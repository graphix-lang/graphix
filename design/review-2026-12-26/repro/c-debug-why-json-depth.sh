#!/bin/bash
# An account of `why` nests deeper than the client's JSON reader takes, which ends the session
# Command: ./c-debug-why-json-depth.sh   (graphix debug -c 'why x' -c 'info')
# Expected: why x answers with its account (cut at its own cap), then info answers; exit 0.
# Observed: 'Error: recursion limit exceeded at line 1 column N', exit 1, info never runs.
G=${G:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); S=$D/s.sock
finish() { pkill -KILL -f -- "--debug=$S"; wait 2>/dev/null; rm -rf "$D"; }
trap finish EXIT
start() { timeout -s KILL 60 "$G" --no-cache "$@" --debug="$S" "$D/p.gx" >"$D/out" 2>"$D/err" & for _ in $(seq 100); do [ -S "$S" ] && break; sleep 0.1; done; sleep 0.5; }
ask() { timeout -s KILL ${T:-20} "$G" debug "$S" "$@"; echo "[client exit=$?]"; }
cat >"$D/p.gx" <<"EOF"
let c = sys::time::timer(duration:1000.s, false);
let rec f = |n: i64| -> i64 select n { 0 => c ~ 1, n => f(n - 1) + 1 };
let x = f(40);
"up"
EOF
start
ask -c "why x" -c "info" 2>&1 | cut -c1-200
