#!/usr/bin/env bash
# Title: GX::admits and debugger set ignore narrower inner bindings joined to a widened module val
#
# Command:
#   bash design/review-2026-12-12/repro/c-rt-admits-widened-val.sh
#
# Expected:
#   Writing "boom" to `m::x` (exported as `val x: [i64, string]` over `let x: i64 = 1`)
#   and writing `["boom"]` to `m_arr::x` (exported as `val x: Array<[i64, string]>` over
#   `let x: Array<i64> = [1]`) are refused because the shared runtime variable also backs
#   a narrower implementation binding.
#
# Observed:
#   1. Scalar case panics the runtime thread at `fusion/kernel.rs:316`:
#      `kernel param `x`: runtime String("boom") does not match the compiled Scalar(I64) slot`.
#   2. Composite array case bypasses `FusedKernel::stage` and silently computes
#      `m_arr::y: Array<i64> = [1]` (0 + 1 on `"boom"`) with no panic or error.

set -u
GRAPHIX_BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GRAPHIX="${GRAPHIX_BIN_DIR}/graphix"

TMPDIR="$(mktemp -d)"
trap 'rm -rf "$TMPDIR"' EXIT
export XDG_CACHE_HOME="${TMPDIR}/cache"

echo "=== Case 1: widened scalar val over annotated i64 let -> runtime panic ==="
mkdir -p "${TMPDIR}/scalar"
cat >"${TMPDIR}/scalar/m.gxi" <<'EOF'
val x: [i64, string];
val y: i64;
EOF
cat >"${TMPDIR}/scalar/m.gx" <<'EOF'
let x: i64 = 1;
let y = x + 1;
EOF
cat >"${TMPDIR}/scalar/main.gx" <<'EOF'
mod m;
m::y
EOF
timeout -s KILL 30 "$GRAPHIX" debug --run "${TMPDIR}/scalar/main.gx" \
    -c 'set m::x = "boom"' -c 'print m::y'
echo "exit=$?"

echo ""
echo "=== Case 2: widened Array val over annotated Array<i64> let -> silent wrong result [1] ==="
mkdir -p "${TMPDIR}/arr"
cat >"${TMPDIR}/arr/m_arr.gxi" <<'EOF'
val x: Array<[i64, string]>;
val y: Array<i64>;
EOF
cat >"${TMPDIR}/arr/m_arr.gx" <<'EOF'
let x: Array<i64> = [1];
let y = #[native] array::map(x, |n| n + 1);
EOF
cat >"${TMPDIR}/arr/main.gx" <<'EOF'
mod m_arr;
m_arr::y
EOF
timeout -s KILL 30 "$GRAPHIX" debug --run "${TMPDIR}/arr/main.gx" \
    -c 'set m_arr::x = ["boom"]' -c 'print m_arr::y'
echo "exit=$?"
