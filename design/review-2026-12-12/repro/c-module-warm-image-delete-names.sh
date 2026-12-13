#!/usr/bin/env bash
# Title: Warm-image divergence: Module::delete (nc-09) permanently destroys untagged ScopeNames tables
# Command: timeout -s KILL 30 bash design/review-2026-12-12/repro/c-module-warm-image-delete-names.sh
# Expected: Both cold and warm-image runs print `[0, 0]`, `[0]`, `[3]`.
# Observed: Cold run prints `[0, 0]`, `[0]`, `[3]`; warm-image run fails at runtime bind on the still-live slot with `len not defined` and never prints `[3]`.

set -u
BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GRAPHIX="$BIN_DIR/graphix"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT
mkdir -p "$tmp/cache"
chmod 700 "$tmp/cache"

cat > "$tmp/m.gxi" << 'EOF'
val f: fn(x: Array<'a>) -> i64;
EOF
cat > "$tmp/m.gx" << 'EOF'
use array::len;
let f = |x| len(x);
EOF
cat > "$tmp/main.gx" << 'EOF'
let xs = [1, 2];
let trigger = 0;
let out = array::map(xs, |e| {
  mod m;
  let f: [fn(x: Array<i64>) -> i64, null] = null;
  f <- e ~ m::f;
  select trigger {
    t@ 2 => (t ~ f)$([1, 2, e]),
    _ => 0
  }
});
let step = 0;
step <- select step { 0 => 1, 1 => 2, _ => never() };
xs <- select step { 1 => [1], _ => never() };
trigger <- select step { 2 => 2, _ => never() };
sys::exit(sys::time::after_idle(duration:100.ms, 0));
out
EOF

echo "=== COLD (--no-cache) ==="
timeout -s KILL 20 "$GRAPHIX" --no-cache "$tmp/main.gx"
echo "=== CACHE POPULATE ==="
XDG_CACHE_HOME="$tmp/cache" timeout -s KILL 20 "$GRAPHIX" "$tmp/main.gx"
echo "=== WARM IMAGE ==="
XDG_CACHE_HOME="$tmp/cache" timeout -s KILL 20 "$GRAPHIX" "$tmp/main.gx"
