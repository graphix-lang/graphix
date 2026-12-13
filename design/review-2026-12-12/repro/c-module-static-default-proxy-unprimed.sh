#!/usr/bin/env bash
# Title: Module::update fails to prime static interface trait-default proxies after cycle 1, leaving trait calls bottom forever
# Command: timeout -s KILL 30 bash design/review-2026-12-12/repro/c-module-static-default-proxy-unprimed.sh
# Expected: Both top-level and select-arm runs print `"default"` (select-arm prints `"init"` then `"default"`).
# Observed: Top-level prints `"default"`, while select-arm prints only `"init"` because `Module::update` only primes non-private trait-default proxies when `compiled == true`.

set -u
BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GRAPHIX="$BIN_DIR/graphix"
tmp="$(mktemp -d)"
trap 'rm -rf "$tmp"' EXIT

cat > "$tmp/m.gxi" << 'EOF'
use super::Show;
type T = Abstract<i64>;
impl Show for T;
val make: fn(x: i64) -> T;
EOF
cat > "$tmp/m.gx" << 'EOF'
impl Show for T {};
let make = |x| T(x);
EOF
cat > "$tmp/top.gx" << 'EOF'
let s = { g: |x| "default" };
trait Show {
  val show: fn(self) -> string = s.g
};
mod m;
let res = Show::show(m::make(1));
sys::exit(sys::time::after_idle(duration:100.ms, 0));
res
EOF
cat > "$tmp/arm.gx" << 'EOF'
let s = { g: |x| "default" };
trait Show {
  val show: fn(self) -> string = s.g
};
let step = 0;
step <- select step { 0 => 1, _ => never() };
let res = select step {
  0 => "init",
  t@ 1 => {
    mod m;
    Show::show(m::make(t))
  },
  _ => "other"
};
sys::exit(sys::time::after_idle(duration:100.ms, 0));
res
EOF

echo "=== TOP LEVEL ==="
timeout -s KILL 20 "$GRAPHIX" --no-cache "$tmp/top.gx"
echo "=== SELECT ARM ==="
timeout -s KILL 20 "$GRAPHIX" --no-cache "$tmp/arm.gx"
