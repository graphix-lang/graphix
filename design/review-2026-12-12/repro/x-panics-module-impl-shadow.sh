#!/usr/bin/env bash
# Title: check_sig_items re-resolves interface impl trait in body env -> panic & silent unsoundness
# Command: bash design/review-2026-12-12/repro/x-panics-module-impl-shadow.sh
# Expected:
#   Case 1 (valid static module implementing a::Foo while importing b::Foo): exits 0 cleanly
#   Case 2 (dynamic module importing b::Foo without implementing a::Foo): returns DynamicLoadError (runtime survives)
#   Case 3 (module omitting a::Foo impl when m.gxi declares both a::Foo and b::Foo): rejected at check time
# Observed:
#   Case 1: thread 'graphix-runtime' panicked at graphix-compiler/src/node/module.rs:1658:60: bound by bind_sig
#   Case 2: thread 'graphix-runtime' panicked at graphix-compiler/src/node/module.rs:1658:60: bound by bind_sig (kills runtime)
#   Case 3: exits 0 silently (missing a::Foo impl accepted; a::Foo::f(x) silently evaluates to bottom)

set -u
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"
TMP="$(mktemp -d)"
trap 'rm -rf "$TMP"' EXIT

echo "=== Case 1: valid static module panics --check ==="
mkdir -p "$TMP/c1"
cat > "$TMP/c1/a.gx" <<'EOF'
trait Foo { val f: fn(self) -> i64 }
EOF
cat > "$TMP/c1/b.gx" <<'EOF'
trait Foo { val g: fn(self) -> string }
EOF
cat > "$TMP/c1/m.gxi" <<'EOF'
use super::a::*;
type A = Abstract<i64>;
impl Foo for A;
EOF
cat > "$TMP/c1/m.gx" <<'EOF'
use super::b::Foo;
impl super::a::Foo for A { let f = |x| x.0 }
EOF
cat > "$TMP/c1/main.gx" <<'EOF'
mod a;
mod b;
mod m;
0
EOF
timeout -s KILL 15 "$BIN" --no-cache --check "$TMP/c1/main.gx"
echo "case1_rc=$?"

echo "=== Case 2: dynamic module kills graphix-runtime ==="
mkdir -p "$TMP/c2"
cp "$TMP/c1/a.gx" "$TMP/c1/b.gx" "$TMP/c1/m.gxi" "$TMP/c2/"
cat > "$TMP/c2/main.gx" <<'EOF'
use sys;
mod a;
mod b;
let st = mod m dynamic {
  sig {
    use super::a::*;
    use super::b::Foo as BFoo;
    type A = Abstract<i64>;
    impl Foo for A
  };
  source "use super::b::Foo; let _ = 0"
};
sys::exit(sys::time::after_idle(duration:200.ms, 0));
st
EOF
timeout -s KILL 15 "$BIN" --no-cache "$TMP/c2/main.gx"
echo "case2_rc=$?"

echo "=== Case 3: unimplemented interface trait silently accepted ==="
mkdir -p "$TMP/c3"
cat > "$TMP/c3/a.gx" <<'EOF'
trait Foo { val f: fn(self) -> i64 }
EOF
cat > "$TMP/c3/b.gx" <<'EOF'
trait Foo { val f: fn(self) -> i64 }
EOF
cat > "$TMP/c3/m.gxi" <<'EOF'
use super::a::*;
type A = Abstract<i64>;
val mk: fn(i64) -> A;
impl Foo for A;
impl super::b::Foo for A;
EOF
cat > "$TMP/c3/m.gx" <<'EOF'
use super::b::Foo;
let mk = |x: i64| -> A A(x);
impl super::b::Foo for A { let f = |x| x.0 + 1 }
EOF
cat > "$TMP/c3/main.gx" <<'EOF'
use sys;
mod a;
mod b;
mod m;
let x = m::mk(41);
let r = a::Foo::f(x);
sys::exit(sys::time::after_idle(duration:100.ms, 0));
r
EOF
timeout -s KILL 15 "$BIN" --no-cache "$TMP/c3/main.gx"
echo "case3_rc=$?"
