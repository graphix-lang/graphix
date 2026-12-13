#!/usr/bin/env bash
# Title: Interface isolation holes (check_one_meaning misses use/qualified shadowing, check_script_sig omits it, check_val_variables uses body env)
# Command: timeout -s KILL 30 bash design/review-2026-12-12/repro/c-module-interface-use-shadow-ub.sh
# Expected:
#   1) Static module whose .gx shadows interface `Number` via `use super::other::Number` is refused at check.
#   2) Standalone script whose .gx declares `type Number = string` against .gxi `val g: fn(x: Number) -> string` is refused at check.
#   3) Static module whose .gxi writes `val x: F<'a>` where interface `F<'a> = Array<'a>` is refused (`variable outside a function type`), and valid `F<'a> = fn(x: 'a) -> 'a` is accepted.
# Observed:
#   1) `--check` exits 0; running under JIT aborts with SIGABRT (`misaligned pointer dereference ... 0x2a`).
#   2) `--check` on standalone script exits 0.
#   3) `check_val_variables` reads `.gx`'s `use super::other::F`, accepting invalid `val x: Array<'a>` (exit 0) and refusing valid `val x: fn(x: 'a) -> 'a` (exit 1).

set -u
BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GRAPHIX="$BIN_DIR/graphix"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

echo "=== 1) Static module use-shadowing -> JIT SIGABRT ==="
mkdir -p "$tmp/use_shadow"
cat > "$tmp/use_shadow/other.gx" << 'EOF'
type Number = string;
EOF
cat > "$tmp/use_shadow/m.gxi" << 'EOF'
val g: fn(x: Number) -> string;
EOF
cat > "$tmp/use_shadow/m.gx" << 'EOF'
use super::other::Number;
let g = |x: Number| x;
EOF
cat > "$tmp/use_shadow/main.gx" << 'EOF'
mod other;
mod m;
let s: string = m::g(42);
let f = |t: string| #[native] str::len(t);
let r = f(s);
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(s, r)
EOF
"$GRAPHIX" --check "$tmp/use_shadow/main.gx"
echo "use_shadow check rc=$?"
timeout -s KILL 20 "$GRAPHIX" --no-cache "$tmp/use_shadow/main.gx"
echo "use_shadow jit rc=$?"

echo "=== 2) Standalone script missing check_one_meaning ==="
mkdir -p "$tmp/script"
cat > "$tmp/script/foo.gxi" << 'EOF'
val g: fn(x: Number) -> string;
EOF
cat > "$tmp/script/foo.gx" << 'EOF'
type Number = string;
let g = |x: Number| x;
0
EOF
"$GRAPHIX" --check "$tmp/script/foo.gx"
echo "script check rc=$?"

echo "=== 3a) check_val_variables accepts forbidden val Array<'a> via body use ==="
mkdir -p "$tmp/val_var_bad"
cat > "$tmp/val_var_bad/other.gx" << 'EOF'
type F<'a> = fn(x: 'a) -> 'a;
EOF
cat > "$tmp/val_var_bad/m.gxi" << 'EOF'
use super::*;
val x: F<'a>;
EOF
cat > "$tmp/val_var_bad/m.gx" << 'EOF'
use super::other::F;
let x: Array<_> = [];
EOF
cat > "$tmp/val_var_bad/main.gx" << 'EOF'
type F<'a> = Array<'a>;
mod other;
mod m;
m::x
EOF
"$GRAPHIX" --check "$tmp/val_var_bad/main.gx"
echo "val_var_bad check rc=$?"

echo "=== 3b) check_val_variables refuses valid val fn('a) -> 'a via body use ==="
mkdir -p "$tmp/val_var_good"
cat > "$tmp/val_var_good/other.gx" << 'EOF'
type F<'a> = Array<'a>;
EOF
cat > "$tmp/val_var_good/m.gxi" << 'EOF'
use super::*;
val x: F<'a>;
EOF
cat > "$tmp/val_var_good/m.gx" << 'EOF'
use super::other::F;
let x = |y| y;
EOF
cat > "$tmp/val_var_good/main.gx" << 'EOF'
type F<'a> = fn(x: 'a) -> 'a;
mod other;
mod m;
m::x(1)
EOF
"$GRAPHIX" --check "$tmp/val_var_good/main.gx"
echo "val_var_good check rc=$?"
