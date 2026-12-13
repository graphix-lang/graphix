#!/bin/sh
# Title: Env::unrecord_trait leaves self.impls[def.id], so a redeclared trait inherits the deleted trait's live impls
# Command: sh design/review-2026-12-12/repro/t-env-b-unrecord-trait-leaks-impls.sh
# Expected:
#   Case 1: compile error (redeclared m::T has no impl for i64)
#   Case 2: 1041 (redeclared m::T accepts its own impl for i64)
#   Case 3: compile error at typecheck0 (redeclared m::T has no impl for i64)
# Observed:
#   Case 1: silently dispatches to deleted T1's impl and prints 142
#   Case 2: falsely refused with "conflicting implementation: T is already implemented for i64"
#   Case 3: passes typecheck0 and fails elaboration (ELAB-AUDIT: "an instance at fn(self: i64) -> string of a definition typed fn(s: i64) -> i64")

BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"

echo "=== Case 1: Redeclared trait silently dispatches to deleted trait's impl ==="
timeout -s KILL 20 "$BIN" --no-cache debug --run /dev/null \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" } { v => v }' \
  -c 'impl m::T for i64 { let m = |s| s + 100 }' \
  -c '0' \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" } { v => v }' \
  -c 'm::T::m(42)'

echo "=== Case 2: Redeclared trait falsely refuses its own impl as conflicting ==="
timeout -s KILL 20 "$BIN" --no-cache debug --run /dev/null \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" } { v => v }' \
  -c 'impl m::T for i64 { let m = |s| s + 100 }' \
  -c '0' \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" } { v => v }' \
  -c 'impl m::T for i64 { let m = |s| s + 999 }; m::T::m(42)'

echo "=== Case 3: Redeclared trait with different method return type passes check and fails elaboration ==="
GRAPHIX_ELAB_AUDIT=1 timeout -s KILL 20 "$BIN" --no-cache debug --run /dev/null \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" } { v => v }' \
  -c 'impl m::T for i64 { let m = |s| s + 100 }' \
  -c '0' \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> string } }; source "let _ = 0" } { v => v }' \
  -c 'let s: string = m::T::m(42); s'
