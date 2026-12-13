#!/usr/bin/env bash
# Title: Qop own_top omitted from body_own_fingerprint causes wrong catch handler under JIT
# Command: bash design/review-2026-12-12/repro/f-jit-qop-own-top-redirect.sh
# Expected: Both --no-fusion (node-walk) and JIT deliver the error to log2 and print `(0, 10)`.
# Observed: --no-fusion prints `(0, 10)`, while JIT prints `(1, 0)` (error misdirected to outer catch log1).
set -euo pipefail

BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"

read -r -d '' SCRIPT << 'EOF' || true
let f = |x: [i64, Error<`E>]| x? + 1
let w = |x: [i64, Error<`E>]| #[native] f(x)
let log1 = 0
let log2 = 0
catch(e: Error<ErrChain<`E>>) log1 <- e ~ log1 + 1
let okv: [i64, Error<`E>] = 1
let errv: [i64, Error<`E>] = error(`E)
let s2 = #[native] f(okv)
{ let g1 = w; g1 <- w; g1(okv) }
{ catch(e: Error<ErrChain<`E>>) log2 <- e ~ log2 + 10; let g2 = w; g2 <- w; g2(errv) }
sys::exit(sys::time::after_idle(duration:100.ms, 0))
(log1, log2)
EOF

interp_out=$(printf '%s\n' "$SCRIPT" | timeout -s KILL 30 "$BIN" --no-cache --no-fusion 2>&1)
jit_out=$(printf '%s\n' "$SCRIPT" | timeout -s KILL 30 "$BIN" --no-cache 2>&1)

interp_val=$(printf '%s\n' "$interp_out" | grep -E '^\([0-9]+, [0-9]+\)$' | tail -n 1)
jit_val=$(printf '%s\n' "$jit_out" | grep -E '^\([0-9]+, [0-9]+\)$' | tail -n 1)

echo "interp (--no-fusion): $interp_val"
echo "jit    (default)    : $jit_val"
if [ "$interp_val" != "$jit_val" ]; then
    echo "DIVERGENCE: expected $interp_val, got $jit_val"
    exit 1
fi
