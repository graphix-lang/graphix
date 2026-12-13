#!/usr/bin/env bash
# Title: on::bound_in omits top-level declarations and Trait/Impl, hoisting #onc cells above mod and trait declarations
# Command: bash design/review-2026-12-12/repro/t-seq-on-hoist-above-decl.sh
# Expected: All three valid `on` blocks pass --check (exit 0)
# Observed:
#   - Case 1 (`on k { mod m; (1, || m::v) }`): fails with `m::v not defined`
#   - Case 2 (`on k { trait Foo { ... }; (1, |x: Foo| Foo::g(x)) }`): fails with `trait Foo used as a type above its declaration`
#   - Case 3 (nested `trait Foo` in select arm of `on`): fails with `Foo::g not defined`

set -euo pipefail
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/m.gx" <<'EOF'
let v = 10;
EOF

cat > "$TMP/case1.gx" <<'EOF'
let k = 1;
on k {
    mod m;
    (1, || m::v)
}
EOF

cat > "$TMP/case2.gx" <<'EOF'
let k = 1;
on k {
    trait Foo { val g: fn(self) -> i64 };
    (1, |x: Foo| Foo::g(x))
}
EOF

cat > "$TMP/case3.gx" <<'EOF'
let k = 1;
let flag = true;
on k {
    select flag {
        true => {
            trait Foo { val g: fn(self) -> i64 };
            let p = (1, |x: Foo| Foo::g(x));
            p.0
        },
        false => 0
    }
}
EOF

echo "=== Case 1 (top-level mod in on) ==="
timeout -s KILL 10 "$BIN" --no-cache --check "$TMP/case1.gx" 2>&1 || true
echo "=== Case 2 (top-level trait in on) ==="
timeout -s KILL 10 "$BIN" --no-cache --check "$TMP/case2.gx" 2>&1 || true
echo "=== Case 3 (nested trait in select arm in on) ==="
timeout -s KILL 10 "$BIN" --no-cache --check "$TMP/case3.gx" 2>&1 || true
