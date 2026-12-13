#!/usr/bin/env bash
# Title: Env::bound_dispatchers / trait_of_binding miss spliced interface trait anchors
#
# Command:
#   timeout -s KILL 30 bash design/review-2026-12-12/repro/t-env-a-interface-trait-anchor-drop.sh
#
# Expected:
#   Both the control block and the dropped static interface module `m` (`m.gxi` + `m.gx`)
#   retain trait `Mk` and `impl Mk for C` while the escaped closure `saved` lives, so
#   `saved(3)` evaluates to `30` in both cases.
#
# Observed:
#   Control returns `30`. For the static interface module `m`, `saved(3)` fails at runtime:
#     h(C(x)): binding the callee failed: a run-time bind at h(C(x)) did not type:
#     an instance at fn(v: C) -> i64 of a definition typed fn(v: Mk) -> i64
#   because `m.gx` splices `trait Mk` with a new anchor that `Env::bound_dispatchers` and
#   `Env::trait_of_binding` miss, so `f` fails to capture the anchor and `Module::delete`
#   drops the trait and its impl.

set -euo pipefail
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
TMP=$(mktemp -d)
trap 'rm -rf "$TMP"' EXIT

cat > "$TMP/host.gx" << 'EOF'
let saved: fn(x: i64) -> i64 = never();
saved
EOF

cat > "$TMP/m.gxi" << 'EOF'
trait Mk {};
type C;
impl Mk for C;
val get: fn(x: i64) -> i64
EOF

cat > "$TMP/m.gx" << 'EOF'
type C = Abstract<i64>;
impl Mk for C {};
let f = |v: Mk| 30;
let get = |x: i64| {
  let h: fn(v: C) -> i64 = never();
  h <- f;
  h(C(x))
}
EOF

echo "=== 1) Control: dropped block trait ==="
"$BIN/graphix" --no-cache debug --run "$TMP/host.gx" \
  -c '{ type C = Abstract<i64>; trait Mk {}; impl Mk for C {}; let f = |v: Mk| 30; saved <- |x: i64| { let h: fn(v: C) -> i64 = never(); h <- f; h(C(x)) }; 1 }' \
  -c 'saved(3)'

echo "=== 2) Bug: dropped static interface module trait ==="
"$BIN/graphix" --no-cache debug --run "$TMP/host.gx" \
  -c '{ mod m; saved <- m::get; 1 }' \
  -c 'saved(3)'
