#!/bin/bash
# `why` of a binding a connect writes never names the connect
# Command: ./c-debug-why-ignores-connects.sh   (graphix debug -c 'why shown')
# Expected: last waits on 'last <- e ~ 1', whose trigger has not fired.
# Observed: the account ends at '`never()` never has a value'; the write is not mentioned.
G=${G:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); S=$D/s.sock
finish() { pkill -KILL -f -- "--debug=$S"; wait 2>/dev/null; rm -rf "$D"; }
trap finish EXIT
start() { timeout -s KILL 60 "$G" --no-cache "$@" --debug="$S" "$D/p.gx" >"$D/out" 2>"$D/err" & for _ in $(seq 100); do [ -S "$S" ] && break; sleep 0.1; done; sleep 0.5; }
ask() { timeout -s KILL ${T:-20} "$G" debug "$S" "$@"; echo "[client exit=$?]"; }
cat >"$D/p.gx" <<"EOF"
let e = sys::time::timer(duration:1000.s, false);
let mut last: i64 = never();
last <- e ~ 1;
let shown = last + 1;
"up"
EOF
start --no-fusion
ask -c "why shown"
