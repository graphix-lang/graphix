#!/bin/bash
# A binding inside fused code is refused by name as if the program had none
# Command: ./c-debug-fused-name-hint.sh
# Expected: 'print b' says b is inside fused code, as 'print p.gx:2' does.
# Observed: 'no binding is named b'.
G=${G:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); S=$D/s.sock
finish() { pkill -KILL -f -- "--debug=$S"; wait 2>/dev/null; rm -rf "$D"; }
trap finish EXIT
start() { timeout -s KILL 60 "$G" --no-cache "$@" --debug="$S" "$D/p.gx" >"$D/out" 2>"$D/err" & for _ in $(seq 100); do [ -S "$S" ] && break; sleep 0.1; done; sleep 0.5; }
ask() { timeout -s KILL ${T:-20} "$G" debug "$S" "$@"; echo "[client exit=$?]"; }
printf "let a = 1;\nlet b = a * 2;\nlet c = b + 1;\nc\n" >"$D/p.gx"
start
ask -c "print b"
ask -c "print p.gx:2"
finish; D=$(mktemp -d); S=$D/s.sock
printf "let a = 1;\nlet b = a * 2;\nlet c = b + 1;\nc\n" >"$D/p.gx"
echo "== --no-fusion"; start --no-fusion; ask -c "print b"
