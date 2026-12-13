#!/usr/bin/env bash
# Title: Holds::step drops Type::app_filled temporary while node_addr remains in Holds::idents/memo (JIT type confusion & pointer leak)
# Command: bash design/review-2026-12-12/repro/t-holds-app-filled-addr-reuse.sh
# Expected: Input 2 rejected with type mismatch `(Array<i64>, Array<i64>) does not contain (Array<i64>, Array<string>)`
# Observed: Input 2 passes typechecking; JIT prints a raw 64-bit heap pointer + 1 (e.g. `140545975068737`) for `"boom" + 1`, while `--no-fusion` fails at runtime with `arith error ... Unexpected 'b'`
set -euo pipefail
BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
INPUT=$(cat <<'EOF'
trait C { val dummy: fn(self<i64>) -> i64 }; impl C for Array<'_> { let dummy = |a| 0 }; let make = 'c: C |a: 'c<i64>, b: 'c<string>| -> ('c<i64>, 'c<string>) (a, b); let p = make([1], ["boom"]); p
let bad: (Array<i64>, Array<i64>) = p; bad.1[0]$ + 1
EOF
)
echo "=== JIT ==="
printf '%s\n' "$INPUT" | timeout -s KILL 10 "$BIN_DIR/graphix" --no-cache
echo "=== NO-FUSION ==="
printf '%s\n' "$INPUT" | timeout -s KILL 10 "$BIN_DIR/graphix" --no-cache --no-fusion
