#!/usr/bin/env bash
# Title: RouteMemo::by_closed collides distinct TypeRefs sharing scope/name, causing unsound select routing and a runtime coverage hole
# Command: bash design/review-2026-12-12/repro/t-bounds-select-a-routememo-typeref-collision.sh
# Expected: `select v { (_, null) => 1 }` is rejected as non-exhaustive because `(`B, m2::T)` holds a `string`, and `select v { (_, null) => 1, _ => 2 }` evaluates to `2`.
# Observed: Completely independently of Holds::ident (tags `A/`B stay distinct and no binds merge m1::T with m2::T), RouteMemo::by_closed collides on m2::T (string) against the cached m1::T (null) entry because TypeRef::eq/Hash ignore `resolved`. `select v { (_, null) => 1 }` passes as exhaustive and fails at runtime with `no arm matches: a coverage hole in the check`, while adding `_ => 2` is falsely refused as unreachable (`pattern _ will never match`).
set -u

BIN_DIR="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}"
GRAPHIX="$BIN_DIR/graphix"

echo "=== Case 1: exhaustive check accepts non-exhaustive select -> runtime coverage hole ==="
timeout -s KILL 20 "$GRAPHIX" --no-cache <<'EOF'
let _ = mod m1 dynamic { sig { type T = null; }; source "0" }
let _ = mod m2 dynamic { sig { type T = string; }; source "0" }
use m1::T
let a: T = null
use m2::T
let b: T = "hello"
let v = select true { true => (`B, b), false => (`A, a) }
select v { (_, null) => 1 }
EOF
echo "case1_exit=$?"

echo "=== Case 2: reachable fallback arm falsely refused as dead ==="
timeout -s KILL 20 "$GRAPHIX" --no-cache <<'EOF'
let _ = mod m1 dynamic { sig { type T = null; }; source "0" }
let _ = mod m2 dynamic { sig { type T = string; }; source "0" }
use m1::T
let a: T = null
use m2::T
let b: T = "hello"
let v = select true { true => (`B, b), false => (`A, a) }
select v { (_, null) => 1, _ => 2 }
EOF
echo "case2_exit=$?"
