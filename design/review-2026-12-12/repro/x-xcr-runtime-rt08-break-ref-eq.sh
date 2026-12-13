#!/usr/bin/env bash
# Title: rt-08: Debugger `break <var> == <expr>` ignores reference equality semantics
# Command: bash design/review-2026-12-12/repro/x-xcr-runtime-rt08-break-ref-eq.sh
# Expected:
#   Case 1 (`break r == &b`): program breaks (info reports "held") when `r` is set to `&b`
#     (matching Graphix `r == &b` which is `true`).
#   Case 2 (`break r == r` on moving place ref `&a[i]` while `i == 0`): program does NOT
#     break when `i` changes to `1` (`r` now names `&a[1]`, not `&a[0]`).
# Observed:
#   Case 1: `info` reports `running` (breakpoint missed because `Stop::met` compares raw
#     reference cell BindIds without `ExecCtx::ref_targets`).
#   Case 2: `info` reports `held` (false breakpoint because moving place ref `&a[i]` reuses
#     its cell BindId while updating `ref_paths`).

set -euo pipefail
BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GRAPHIX="$BIN_DIR/graphix"
TMP_DIR="$(mktemp -d /tmp/rt08-repro.XXXXXX)"
trap 'rm -rf "$TMP_DIR"' EXIT

cat <<'EOF' > "$TMP_DIR/case1_miss.gx"
let a = 1;
let b = 2;
let r = &a;
r
EOF

cat <<'EOF' > "$TMP_DIR/case2_false.gx"
let a = [10, 20];
let i = 0;
let r = &a[i];
r
EOF

echo "=== Case 1: break r == &b then set r = &b (should be held) ==="
timeout -s KILL 20 "$GRAPHIX" --no-cache debug --run "$TMP_DIR/case1_miss.gx" \
  -c 'break r == &b' -c 'set r = &b' -c 'info'

echo "=== Case 2: break r == r at i=0 then set i = 1 (should be running) ==="
timeout -s KILL 20 "$GRAPHIX" --no-cache debug --run "$TMP_DIR/case2_false.gx" \
  -c 'break r == r' -c 'set i = 1' -c 'info'
