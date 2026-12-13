#!/usr/bin/env bash
# Title: Applied::get, TypeFp::fp_ref, and Freeze::find omit TypeRef::def_key(), causing ABI type confusion and misaligned pointer dereference (SIGABRT)
# Command: bash design/review-2026-12-12/repro/f-kernel-applied-typeref-defkey-abort.sh
# Expected: Both default (JIT) and --no-fusion (interp) print `42` and exit 0.
# Observed: --no-fusion prints `42` (exit 0); default (JIT) panics with
#   `misaligned pointer dereference: address must be a multiple of 0x8 but is 0x2a`
#   and aborts (exit 134).
set -u
BIN="${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix"

PROG='let sa = mod a dynamic { sig { type T = string }; source "" }
let sb = mod b dynamic { sig { type T = i64 }; source "" }
type Id<'\''a> = '\''a
use a::T
let x: Id<T> = "hi"
use b::T
let y: Id<T> = 42
let xs = [x, y]
let f = |z| select z { string as s => str::len(s), i64 as n => n }
f(xs[1]$)
'

echo "=== --no-fusion (expected: 42) ==="
printf '%s' "$PROG" | timeout -s KILL 30 "$BIN" --no-cache --no-fusion
echo "INTERP_EXIT=$?"

echo "=== default JIT (observed: SIGABRT misaligned pointer dereference 0x2a) ==="
printf '%s' "$PROG" | timeout -s KILL 30 "$BIN" --no-cache
JIT_EXIT=$?
echo "JIT_EXIT=$JIT_EXIT"
exit "$JIT_EXIT"
