#!/usr/bin/env bash
# Title: Env::trait_extends stack-overflows and aborts the runtime on a redeclared-trait supertrait cycle
#
# Command:
#   timeout -s KILL 30 bash design/review-2026-12-12/repro/t-env-a-trait-extends-cycle-overflow.sh
#
# Expected:
#   Redeclaring `trait A: B` where `B` already extends `A` is rejected cleanly (cycle error),
#   and `Env::trait_extends` never overflows the stack or crashes the runtime.
#
# Observed:
#   `Env::deftrait` accepts `trait A: B {}` forming cycle `d::A -> B -> d::A`, and the next
#   `Env::trait_extends` call aborts the process:
#     thread 'graphix-runtime' has overflowed its stack
#     fatal runtime error: stack overflow, aborting

set -euo pipefail
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
TMP=$(mktemp -d)
PID=""
S1=""
trap 'kill -9 ${S1:-} ${PID:-} 2>/dev/null || true; wait ${S1:-} ${PID:-} 2>/dev/null || true; rm -rf "$TMP"' EXIT

SOCK="$TMP/dbg.sock"
cat > "$TMP/host.gx" << 'EOF'
let tick = 0;
tick <- sys::time::timer(duration:50.ms, true) ~ tick + 1;
tick
EOF

"$BIN/graphix" --no-cache --debug="$SOCK" "$TMP/host.gx" >"$TMP/host.out" 2>&1 &
PID=$!
for _ in $(seq 1 100); do
  [ -S "$SOCK" ] && break
  sleep 0.05
done

# 1. Declare mod d dynamic with trait A and hold the eval session open.
"$BIN/graphix" debug "$SOCK" \
  -c '(mod d dynamic { sig { trait A {}; val v: i64 }; source "let v = 1" }, 1)' \
  -c 'break tick == 999999' -c 'wait' >"$TMP/s1.out" 2>&1 &
S1=$!
for _ in $(seq 1 100); do
  [ -s "$TMP/s1.out" ] && break
  sleep 0.05
done

# 2. Declare a permanent trait B extending d::A.
"$BIN/graphix" debug "$SOCK" -c 'trait B: d::A {}'

# 3. Close session 1 so mod d (and trait d::A) is deleted while B retains supers=[id(d::A)].
kill "$S1" 2>/dev/null || true
wait "$S1" 2>/dev/null || true
S1=""
sleep 0.2

# 4. Redeclare d::A extending B (same TraitId) and trigger Env::trait_extends.
"$BIN/graphix" debug "$SOCK" \
  -c '(mod d dynamic { sig { use super::B; trait A: B {}; val v: i64 }; source "let v = 1" }, { trait X {}; let f = |v: d::A| { let g = |w: X| 1; g(v) }; 1 })' \
  || echo "step4_exit=$?"

sleep 0.2
if kill -0 "$PID" 2>/dev/null; then
  echo "host still alive"
else
  echo "host crashed"
fi
echo "--- host.out ---"
tail -n 20 "$TMP/host.out"
