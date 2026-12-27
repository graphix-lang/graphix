#!/bin/bash
# A watch and a break report a wake's recompute as a fire
# Command: ./c-debug-watch-counts-a-wake.sh
# Expected: y fires once (count(y) stays 1), so 'break y' does not hold at a wake that only moved
#   it; or the cycle's account says so.
# Observed: 'break y' holds, and the list of what the cycle delivered does not have y.
G=${G:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); S=$D/s.sock
finish() { pkill -KILL -f -- "--debug=$S"; wait 2>/dev/null; rm -rf "$D"; }
trap finish EXIT
start() { timeout -s KILL 60 "$G" --no-cache "$@" --debug="$S" "$D/p.gx" >"$D/out" 2>"$D/err" & for _ in $(seq 100); do [ -S "$S" ] && break; sleep 0.1; done; sleep 0.5; }
ask() { timeout -s KILL ${T:-20} "$G" debug "$S" "$@"; echo "[client exit=$?]"; }
cat >"$D/p.gx" <<"EOF"
let t = sys::time::timer(duration:0.3s, true);
let mut k = 0;
k <- t ~ k + 1;
let mut c = 0;
c <- select k % 2 { 1 => k, _ => never() };
let out = select k % 2 {
    0 => { let y = c + 1; let fires = count(y); (y, fires) },
    _ => (0, 0)
};
out
EOF
start --no-fusion
sleep 2
ask -c "break y" -c "wait" -c "print y" -c "print fires"
