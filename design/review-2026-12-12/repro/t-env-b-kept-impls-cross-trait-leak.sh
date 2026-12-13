#!/bin/sh
# Title: Env::kept_impls_named keys kept impls only by TraitId, leaking deleted T1's kept impls into redeclared T2
# Command: sh design/review-2026-12-12/repro/t-env-b-kept-impls-cross-trait-leak.sh
# Expected:
#   Case 1: 1041 (g calls redeclared T2's impl s + 999)
#   Case 2: "hello" (g calls redeclared T2's impl returning string)
# Observed:
#   Case 1: prints 142 (holder's kept impl of deleted T1 overrides T2's impl inside g)
#   Case 2: runtime error: "binding the callee failed: a run-time bind at m::T::m(x) did not type ... an instance at fn(self: i64) -> string of a definition typed fn(s: i64) -> i64"

BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"

echo "=== Case 1: Deleted T1's kept impl suppresses redeclared T2's impl (wrong result 142 vs 1041) ==="
timeout -s KILL 20 "$BIN" --no-cache debug --run /dev/null \
  -c 'let holder: [fn(fn(i64) -> i64) -> i64, null] = null' \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" } { _ => { impl m::T for i64 { let m = |s| s + 100 }; let f = |cb: fn(i64) -> i64| { let _ = m::T::m(0); cb(42) }; holder <- f; 0 } }' \
  -c '0' \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" } { v => v }' \
  -c 'impl m::T for i64 { let m = |s| s + 999 }; let g = |x: i64| m::T::m(x); holder$(g)'

echo "=== Case 2: Deleted T1's kept impl crashes redeclared T2's callback on signature mismatch ==="
timeout -s KILL 20 "$BIN" --no-cache debug --run /dev/null \
  -c 'let holder: [fn(fn(i64) -> string) -> string, null] = null' \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" } { _ => { impl m::T for i64 { let m = |s| s + 100 }; let f = |cb: fn(i64) -> string| { let _ = m::T::m(0); cb(42) }; holder <- f; 0 } }' \
  -c '0' \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> string } }; source "let _ = 0" } { v => v }' \
  -c 'impl m::T for i64 { let m = |s| "hello" }; let g = |x: i64| m::T::m(x); holder$(g)'
