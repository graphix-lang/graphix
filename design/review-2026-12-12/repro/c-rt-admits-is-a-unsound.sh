#!/usr/bin/env bash
# Title: GX::admits, check_args, and debugger set use Type::is_a, admitting Bottom and mismatched ByRef values
#
# Command:
#   bash design/review-2026-12-12/repro/c-rt-admits-is-a-unsound.sh
#
# Expected:
#   Each ill-typed `set` is refused:
#   - writing "boom" to `_` (Type::Bottom) is refused
#   - writing ["boom"] to `Array<_>` is refused
#   - writing `&mut string` to `&mut i64` is refused
#   - writing `&i64` (shared) to `&mut i64` is refused
#
# Observed:
#   1. `set x = "boom"` into `let x = never()` panics the runtime thread at
#      `fusion/kernel.rs:316`: `kernel param `a`: runtime String("boom") does not match the compiled Scalar(I64) slot`.
#   2. `set a = ["boom"]` into `let a = []` is admitted and silently computes
#      `y: Array<i64> = [1]` (0 + 1 on `"boom"`).
#   3. `set p = rs` (`&mut string` into `&mut i64`) followed by `*p <- 42` writes
#      `I64(42)` into `s: string` and panics at `fusion/kernel.rs:316`:
#      `kernel param `s`: runtime I64(42) does not match the compiled String slot`.
#   4. `set p = rn` (`&i64` into `&mut i64`) followed by `*p <- 99` mutates the
#      immutable binding `n` to `99`.

set -u
GRAPHIX_BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GRAPHIX="${GRAPHIX_BIN_DIR}/graphix"

TMPDIR="$(mktemp -d)"
trap 'rm -rf "$TMPDIR"' EXIT
export XDG_CACHE_HOME="${TMPDIR}/cache"

echo "=== Case 1: Type::Bottom (let x = never()) -> runtime panic ==="
cat >"${TMPDIR}/bottom.gx" <<'EOF'
let x = never();
let a = any(x, 1);
let y = a + 1;
y
EOF
timeout -s KILL 30 "$GRAPHIX" debug --run "${TMPDIR}/bottom.gx" \
    -c 'set x = "boom"' -c 'print y'
echo "exit=$?"

echo ""
echo "=== Case 2: Array<Bottom> (let a = []) -> silent wrong result [1] ==="
cat >"${TMPDIR}/arr_bottom.gx" <<'EOF'
let a = [];
let b = any(a, [1]);
let y = #[native] array::map(b, |n| n + 1);
y
EOF
timeout -s KILL 30 "$GRAPHIX" debug --run "${TMPDIR}/arr_bottom.gx" \
    -c 'set a = ["boom"]' -c 'print y'
echo "exit=$?"

echo ""
echo "=== Case 3: Type::ByRef referent mismatch (&mut string into &mut i64) -> runtime panic ==="
cat >"${TMPDIR}/byref_type.gx" <<'EOF'
let s = "hello";
let rs = &mut s;
let n = 1;
let p = &mut n;
let trigger = 0;
let _ = select trigger { k if k == 1 => *p <- k ~ 42, _ => never() };
let y = #[native] str::len(s);
y
EOF
timeout -s KILL 30 "$GRAPHIX" debug --run "${TMPDIR}/byref_type.gx" \
    -c 'set p = rs' -c 'set trigger = 1' -c 'print y'
echo "exit=$?"

echo ""
echo "=== Case 4: Type::ByRef mutability mismatch (&i64 into &mut i64) -> mutates immutable n ==="
cat >"${TMPDIR}/byref_mut.gx" <<'EOF'
let n = 1;
let rn = &n;
let mut_n = 2;
let p = &mut mut_n;
let trigger = 0;
let _ = select trigger { k if k == 1 => *p <- k ~ 99, _ => never() };
n
EOF
timeout -s KILL 30 "$GRAPHIX" debug --run "${TMPDIR}/byref_mut.gx" \
    -c 'set p = rn' -c 'set trigger = 1' -c 'print n'
echo "exit=$?"
