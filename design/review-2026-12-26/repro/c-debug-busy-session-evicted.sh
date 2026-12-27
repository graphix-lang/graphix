#!/bin/bash
# A session watching a busy program is disconnected in place of being told a break held it
# Command: ./c-debug-busy-session-evicted.sh
#   (graphix debug -c 'watch n' -c 'break n == 1500000' -c 'wait' -c 'info')
# Expected: watch events that do not fit are lost, wait answers 'break 2: held after cycle ..'
#   and info says held; exit 0.
# Observed (3 runs of 3): 'Error: the debugger closed the connection', exit 1; a second session
#   finds the program alive.
G=${G:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); S=$D/s.sock
finish() { pkill -KILL -f -- "--debug=$S"; wait 2>/dev/null; rm -rf "$D"; }
trap finish EXIT
start() { timeout -s KILL 60 "$G" --no-cache "$@" --debug="$S" "$D/p.gx" >"$D/out" 2>"$D/err" & for _ in $(seq 100); do [ -S "$S" ] && break; sleep 0.1; done; sleep 0.5; }
ask() { timeout -s KILL ${T:-20} "$G" debug "$S" "$@"; echo "[client exit=$?]"; }
printf 'let mut n = 0;\nn <- n + 1;\n"up"\n' >"$D/p.gx"
start
T=50 ask -c "watch n" -c "break n == 1500000" -c "wait" -c "info" >"$D/one" 2>&1
grep -v '^n = ' "$D/one"
echo "== a second session"
ask -c "info" 2>&1 | grep -v '^n = '
