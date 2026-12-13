#!/usr/bin/env bash
# Type::Primitive(SHARED_PRIMS) (array/error) omitted from holds_abstract, compared_ref, and map_refs
# Command: bash design/review-2026-12-12/repro/t-cast-prim-array-hooks-refs.sh
# Expected:
#   1. graphix-fuzz check agrees with ((true, "[M(1)]"), (true, "[M(1)]"))
#   2. aliased place refs inside array/error compare equal: (true, true, true, true)
#   3. ordering refs inside array or keying Map<array, i64> with refs fails at runtime
# Observed:
#   1. DIVERGENCE: interp ((false, "[M(1)]"), (true, "[M(1)]")) vs jit ((false, "[Mod2(1)]"), (true, "[M(1)]"))
#   2. prints (true, false, true, false)
#   3. silently orders refs and builds map keyed by refs: prints (true, 2)
set -u
BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/hooks_div.gx" <<'EOF'
type Mod2 = Abstract<i64>;
impl Eq for Mod2 {
    let eq = |a, b| (a.0 % 2) == (b.0 % 2);
    let hash = |a| a.0 % 2
};
impl Display for Mod2 {
    let fmt = |a| "M([a.0])"
};
let f = |x: array, y: array| (x == y, "[x]");
let g = |x: Array<Any>, y: Array<Any>| (x == y, "[x]");
(f([Mod2(1)], [Mod2(3)]), g([Mod2(1)], [Mod2(3)]))
EOF

cat > "$TMP/ref_eq.gx" <<'EOF'
let a = [1, 2];
let r1 = &a[0];
let r2 = &a[0];
let x1: Array<Any> = [r1];
let y1: Array<Any> = [r2];
let x2: array = [r1];
let y2: array = [r2];
let e1: Error<Any> = error(r1);
let e2: Error<Any> = error(r2);
let e3: error = error(r1);
let e4: error = error(r2);
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(x1 == y1, x2 == y2, e1 == e2, e3 == e4)
EOF

cat > "$TMP/ref_ord.gx" <<'EOF'
let a = 1;
let b = 2;
let x: array = [&a];
let y: array = [&b];
let m: Map<array, i64> = {x => 1, y => 2};
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(x < y, map::len(m))
EOF

echo "=== 1. hooks & interp/JIT divergence ==="
timeout -s KILL 60 "$BIN_DIR/graphix-fuzz" check "$TMP/hooks_div.gx"
echo "fuzz_exit=$?"
echo "=== 2. aliased place refs == in array/error ==="
timeout -s KILL 30 "$BIN_DIR/graphix" --no-cache "$TMP/ref_eq.gx"
echo "=== 3. ordering/map-key refs inside array ==="
timeout -s KILL 30 "$BIN_DIR/graphix" --no-cache "$TMP/ref_ord.gx"
