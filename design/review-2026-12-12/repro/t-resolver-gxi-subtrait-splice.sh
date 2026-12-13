#!/usr/bin/env bash
# Title: add_interface_modules defers default-less subtraits after vals, refusing valid modules
# Command: bash design/review-2026-12-12/repro/t-resolver-gxi-subtrait-splice.sh
# Expected: `--check` exits 0 for both modules (each trait has no default body and its supertrait
#           is already in scope ahead of the body).
# Observed: Both fail with `no trait \`Sub\` in scope` on `impl Sub for i64 {}`.

set -euo pipefail
BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GX="$BIN_DIR/graphix"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

# 1) Supertrait declared in the same .gxi (default-less, placed in front)
mkdir -p "$tmp/case1"
printf 'mod m;\nm::g(1)\n' > "$tmp/case1/main.gx"
printf 'val a: i64;\ntrait Base { val f: fn(self) -> i64 };\ntrait Sub: Base {};\nval g: fn(x: Sub) -> i64\n' > "$tmp/case1/m.gxi"
printf 'impl Base for i64 { let f = |s| s };\nimpl Sub for i64 {};\nlet g = |x: Sub| Base::f(x);\nlet a = 1\n' > "$tmp/case1/m.gx"

echo "--- Case 1: Sub: Base after val a ---"
timeout -s KILL 30 "$GX" --no-cache --check "$tmp/case1/main.gx" || true

# 2) Core supertrait (Eq)
mkdir -p "$tmp/case2"
printf 'mod m;\nm::a\n' > "$tmp/case2/main.gx"
printf 'val a: i64;\ntrait Sub: Eq {}\n' > "$tmp/case2/m.gxi"
printf 'impl Sub for i64 {};\nlet a = 1\n' > "$tmp/case2/m.gx"

echo "--- Case 2: Sub: Eq after val a ---"
timeout -s KILL 30 "$GX" --no-cache --check "$tmp/case2/main.gx" || true
