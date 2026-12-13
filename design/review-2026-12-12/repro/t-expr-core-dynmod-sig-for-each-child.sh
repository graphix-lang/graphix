#!/usr/bin/env bash
# Title: ExprKind::for_each_child and map_children omit ModuleKind::Dynamic.sig trait defaults, leaving mod statements unresolved
# Command: bash design/review-2026-12-12/repro/t-expr-core-dynmod-sig-for-each-child.sh
# Expected: Both normal_trait.gx and dyn_trait.gx resolve `mod sub` and pass --check
# Observed: normal_trait.gx passes (exit 0), while dyn_trait.gx fails with "external modules are not allowed in this context" because resolver skips ModuleKind::Dynamic.sig trait defaults

set -u
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
WORK="$(mktemp -d)"
trap 'rm -rf "$WORK"' EXIT

cat << 'EOF' > "$WORK/sub.gx"
let v = 42
EOF

cat << 'EOF' > "$WORK/normal_trait.gx"
trait T {
    val f: fn(self) -> i64 = |_| { mod sub; sub::v }
};
impl T for i64 {};
T::f(1)
EOF

cat << 'EOF' > "$WORK/dyn_trait.gx"
let st = mod m dynamic {
    sig {
        trait T {
            val f: fn(self) -> i64 = |_| { mod sub; sub::v }
        };
        val y: i64
    };
    source "let y = 1"
};
impl m::T for i64 {};
m::T::f(1)
EOF

echo "=== Control: normal trait default with mod sub ==="
"$BIN" --no-cache --check "$WORK/normal_trait.gx"
rc_norm=$?
echo "normal_trait exit=$rc_norm"

echo "=== Dynamic module sig trait default with mod sub ==="
"$BIN" --no-cache --check "$WORK/dyn_trait.gx"
rc_dyn=$?
echo "dyn_trait exit=$rc_dyn"

if [ "$rc_norm" -eq 0 ] && [ "$rc_dyn" -ne 0 ]; then
    echo "REPRODUCED"
    exit 0
fi
echo "NOT REPRODUCED"
exit 1
