#!/bin/bash
# `why` says the nothing starts at a `*t` whose target has no value
# Command: ./c-debug-why-through-reference.sh   (graphix debug -c 'why shown')
# Expected: shown reads *t, which is title, which has no value: its trigger has not fired.
# Observed: 'it reads: t: &string = &ref' and 'everything it reads has a value: the nothing
#   starts in this expression'.
G=${G:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); S=$D/s.sock
finish() { pkill -KILL -f -- "--debug=$S"; wait 2>/dev/null; rm -rf "$D"; }
trap finish EXIT
start() { timeout -s KILL 60 "$G" --no-cache "$@" --debug="$S" "$D/p.gx" >"$D/out" 2>"$D/err" & for _ in $(seq 100); do [ -S "$S" ] && break; sleep 0.1; done; sleep 0.5; }
ask() { timeout -s KILL ${T:-20} "$G" debug "$S" "$@"; echo "[client exit=$?]"; }
cat >"$D/p.gx" <<"EOF"
let e = sys::time::timer(duration:1000.s, false);
let title: string = e ~ "loaded";
let header = |t: &string| { let shown = "== [*t] =="; shown };
let line = header(&title);
line
EOF
start --no-fusion
ask -c "why shown"
