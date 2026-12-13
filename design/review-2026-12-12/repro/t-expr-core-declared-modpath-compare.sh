#!/usr/bin/env bash
# Title: declared::fn_sig and script_may_be_trait compare bare Name against leading-slash ModPath, breaking scripts with .gxi interfaces
# Command: bash design/review-2026-12-12/repro/t-expr-core-declared-modpath-compare.sh
# Expected: Both standalone .gx+.gxi scripts pass --check (matching identical static modules)
# Observed: Both fail --check:
#   (1) scr_alias.gx fails with "the type of the operand of ? or $ is not known here" because fn_sig compares "NullFn" == "/NullFn" (always false)
#   (2) scr_trait.gx fails with "a function type with type variables of its own ... stands only as a definition's signature" because script_may_be_trait compares "Sh" == "/Sh" (always false)

set -u
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

# Case 1: unapplied function type alias in script .gxi (declared.rs::fn_sig)
cat << 'EOF' > "$WORK/scr_alias.gxi"
type NullFn = fn(x: [i64, null]) -> i64;
val f: NullFn;
EOF
cat << 'EOF' > "$WORK/scr_alias.gx"
let f = |x| x$;
f(1)
EOF

echo "=== Case 1: script with unapplied fn type alias in .gxi ==="
"$BIN" --no-cache --check "$WORK/scr_alias.gx"
rc1=$?
echo "Case 1 exit=$rc1"

# Case 2: trait-parameterized val implemented by a binding read in script .gxi (lib.rs::script_may_be_trait)
cat << 'EOF' > "$WORK/scr_trait.gxi"
trait Sh { val sh: fn(self) -> string };
val f: fn(x: Sh) -> string;
EOF
cat << 'EOF' > "$WORK/scr_trait.gx"
let g = |x: Sh| Sh::sh(x);
let f = g;
impl Sh for i64 { let sh = |s| "[s]" };
f(1)
EOF

echo "=== Case 2: script with trait-param val implemented by binding read ==="
"$BIN" --no-cache --check "$WORK/scr_trait.gx"
rc2=$?
echo "Case 2 exit=$rc2"

# Control: identical code as static modules passes
cat << 'EOF' > "$WORK/main_ctrl.gx"
mod scr_alias;
mod scr_trait;
(scr_alias::f(1), scr_trait::f(1))
EOF
echo "=== Control: identical static modules ==="
"$BIN" --no-cache --check "$WORK/main_ctrl.gx"
rc_ctrl=$?
echo "Control exit=$rc_ctrl"

if [ "$rc1" -ne 0 ] && [ "$rc2" -ne 0 ] && [ "$rc_ctrl" -eq 0 ]; then
    echo "REPRODUCED"
    exit 0
fi
echo "NOT REPRODUCED"
exit 1
