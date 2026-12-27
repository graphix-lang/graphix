#!/bin/bash
# `why` says a binding it has already accounted for is bound by nothing, and one past its
# depth cap feeds itself
# Command: ./c-debug-why-revisited-binding.sh   (graphix debug -c 'why both' -c 'why v40')
# Expected: at its second place under both, now is said to be accounted for above; v7 is said to
#   be where the account was cut.
# Observed: under b, 'now ... nothing in the program's nodes binds it', though 'let now = e ~ 1'
#   does; v7 'met above: the program feeds it to itself', in a chain with no loop.
G=${G:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); S=$D/s.sock
finish() { pkill -KILL -f -- "--debug=$S"; wait 2>/dev/null; rm -rf "$D"; }
trap finish EXIT
start() { timeout -s KILL 60 "$G" --no-cache "$@" --debug="$S" "$D/p.gx" >"$D/out" 2>"$D/err" & for _ in $(seq 100); do [ -S "$S" ] && break; sleep 0.1; done; sleep 0.5; }
ask() { timeout -s KILL ${T:-20} "$G" debug "$S" "$@"; echo "[client exit=$?]"; }
{ echo "let e = sys::time::timer(duration:1000.s, false);"
echo "let now = e ~ 1; let a = now + 1; let b = now + 2; let both = a + b;"
echo "let v0 = e ~ 1;"
for i in $(seq 40); do echo "let v$i = v$((i-1)) + 1;"; done
echo "\"up\""; } >"$D/p.gx"
start --no-fusion
ask -c "why both"
ask -c "why v40" | tail -4 | sed "s/^ *//"
