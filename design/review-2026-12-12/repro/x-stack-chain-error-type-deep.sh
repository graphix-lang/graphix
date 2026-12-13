#!/bin/sh
# Title: Type::chain_error_type recurses without ensure_sufficient and searches
#        JUDGING linearly, causing red-zone mmap/munmap thrashing (hang) and
#        stack overflow on a flat ErrChain typedef chain
#
# Command: sh design/review-2026-12-12/repro/x-stack-chain-error-type-deep.sh [GRAPHIX] [DEPTH]
#          (GRAPHIX defaults to ${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix,
#           DEPTH to 22000)
#
# The program is flat (no source nesting):
#
#   type E0 = ErrChain<i64>;
#   type E1 = ErrChain<E0>;
#   ..
#   type E22000 = ErrChain<E21999>;
#   let h = |e: Any| 0;
#   let f = |x: Result<i64, E22000>| seq { try { x? } with(e) { h(e) } };
#   0
#
# Because `chain_error_type` has no `ensure_sufficient`, two unguarded frames
# per typedef exhaust 15 MiB of the 16 MiB runtime stack around DEPTH=20650
# (or ~1300 on a 2 MiB embedder thread), entering stack::RED_ZONE (1 MiB).
# Inside the red zone, every `Type::eq` call in `JUDGING.contains(self)`
# (~41,400 linear comparisons per frame) triggers `stacker::_grow` (mmap +
# munmap of a 32 MiB segment), turning a 7.6s check at DEPTH=20600 into a
# multi-minute hang at DEPTH=20700 (+0.5%) before overflowing the remaining
# 1 MiB stack.
#
# Expected: `--check` completes promptly in O(DEPTH) time with no stack danger.
# Observed (debug build at 669c64ea4):
#   DEPTH=20600: exit 0 in ~7.8s
#   DEPTH=20700 (+0.5%): exit 0 in ~22.1s (~3x jump upon entering RED_ZONE)
#   DEPTH=22000: killed by 30s timeout (exit 137); DEPTH=30000 killed at 90s
# gdb on DEPTH=20700+: graphix-runtime in munmap <- StackRestoreGuard::drop <-
#   stacker::_grow <- <Type as PartialEq>::eq <- JUDGING.contains <-
#   ~41,400 frames of Type::chain_error_type.
GRAPHIX=${1:-${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix}
DEPTH=${2:-22000}
DIR=$(mktemp -d)
trap 'rm -rf "$DIR"' EXIT
python3 - "$DEPTH" > "$DIR/prog.gx" << 'PY'
import sys
d = int(sys.argv[1])
print("type E0 = ErrChain<i64>;")
for i in range(1, d + 1):
    print(f"type E{i} = ErrChain<E{i-1}>;")
print("let h = |e: Any| 0;")
print(f"let f = |x: Result<i64, E{d}>| seq {{ try {{ x? }} with(e) {{ h(e) }} }};")
print("0")
PY
XDG_CACHE_HOME="$DIR/cache" timeout -s KILL 30 "$GRAPHIX" --check --no-cache "$DIR/prog.gx"
echo "exit=$?"
