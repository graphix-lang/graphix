#!/bin/sh
# Title: Module::delete skips ctx.keep_trait for dynamic modules' sig traits, causing live host functions to fail elaboration after check passes
# Command: sh design/review-2026-12-12/repro/t-env-b-dyn-mod-delete-skips-keep-trait.sh
# Expected: prints 142 (host_fn is not inside m's dynamic load, so it is not retired when m is deleted, and m::T's host impl still exists; identical static module deletion prints 142)
# Observed: host_fn(42) passes typecheck0 and fails typecheck1 elaboration:
#   [err] ELAB-AUDIT typecheck1 ... `m::T::m(x)`: ... trait method call through an unknown trait
#   error: in expr host_fn(42): in the instance of host_fn(42) at this call site: ... trait method call through an unknown trait

BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"

GRAPHIX_ELAB_AUDIT=1 timeout -s KILL 20 "$BIN" --no-cache debug --run /dev/null \
  -c 'select mod m dynamic { sig { trait T { val m: fn(self) -> i64 } }; source "let _ = 0" } { v => v }' \
  -c 'impl m::T for i64 { let m = |s| s + 100 }; let host_fn = |x| m::T::m(x)' \
  -c '0' \
  -c 'host_fn(42)'
echo "Exit: $?"
