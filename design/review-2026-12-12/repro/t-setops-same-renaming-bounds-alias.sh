#!/usr/bin/env bash
# Title: same_up_to_renaming rejects equivalent .gxi/.gx impl heads on reordered bounds and transparent type aliases
# Command: bash design/review-2026-12-12/repro/t-setops-same-renaming-bounds-alias.sh
# Expected: all three checks exit 0 (reordered bounds Number + Ordered vs Ordered + Number, transparent alias Id<'a> vs 'a in .gxi/.gx impl, and transparent alias Id<'a> on dynamic abstract reload)
# Observed: all three are falsely refused:
#   Case 1 (reordered bounds): exit 1 ("fn<'a: Number + Ordered>(Array<'a>) -> _ is not fn<'a: Number + Ordered>(Array<'a>) -> _")
#   Case 2 (transparent alias Id<'a>): exit 1 ("fn(Array<'a>) -> _ is not fn(Array<Id<'a>>) -> _")
#   Case 3 (dynamic abstract reload Id<'a>): DynamicLoadError ("C is already defined as Abstract<'a>: ... its representation cannot change")
set -u
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

echo "=== Case 1: reordered bounds Number + Ordered vs Ordered + Number ==="
mkdir -p "$TMP/c1"
cat <<'EOF' > "$TMP/c1/m.gxi"
trait Foo { val go: fn(self) -> i64 };
impl<'a: Number + Ordered> Foo for Array<'a>;
EOF
cat <<'EOF' > "$TMP/c1/m.gx"
impl<'a: Ordered + Number> Foo for Array<'a> {
    let go = |self| 1
};
EOF
cat <<'EOF' > "$TMP/c1/main.gx"
mod m;
m::Foo::go([1])
EOF
timeout -s KILL 15 "$BIN" --no-cache --check "$TMP/c1/main.gx"
echo "CASE1_RC=$?"

echo "=== Case 2: transparent alias Id<'x> = 'x in .gxi/.gx impl head ==="
mkdir -p "$TMP/c2"
cat <<'EOF' > "$TMP/c2/m.gxi"
type Id<'x> = 'x;
trait Foo { val go: fn(self) -> i64 };
impl<'a> Foo for Array<Id<'a>>;
EOF
cat <<'EOF' > "$TMP/c2/m.gx"
impl<'a> Foo for Array<'a> {
    let go = |self| 1
};
EOF
cat <<'EOF' > "$TMP/c2/main.gx"
mod m;
m::Foo::go([1])
EOF
timeout -s KILL 15 "$BIN" --no-cache --check "$TMP/c2/main.gx"
echo "CASE2_RC=$?"

echo "=== Case 3: transparent alias Id<'x> = 'x on dynamic abstract reload ==="
cat <<'EOF' > "$TMP/c3.gx"
let ep = 0;
ep <- select ep { n if n < 10 => n + 1, _ => never() };
let src: string = never();
src <- select ep {
    2 => """type C<'a> = Abstract<'a>;
        let mk = |x: i64| C(x)
    """,
    6 => """type Id<'x> = 'x;
        type C<'a> = Abstract<Id<'a>>;
        let mk = |x: i64| C(x)
    """,
    _ => never()
};
let s = mod d dynamic {
    sig {
        type C<'a>;
        val mk: fn(x: i64) -> C<i64>
    };
    source src
};
sys::exit(sys::time::after_idle(duration:200.ms, 0));
s
EOF
timeout -s KILL 15 "$BIN" --no-cache "$TMP/c3.gx"
echo "CASE3_RC=$?"
