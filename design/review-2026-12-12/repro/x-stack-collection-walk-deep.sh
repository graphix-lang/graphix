#!/bin/sh
# Title: node::collection::inspect_pure_call::walk (and walk_selects) overflow
#        the runtime thread's stack on a deep pure collection callback
#
# Command: sh design/review-2026-12-12/repro/x-stack-collection-walk-deep.sh [GRAPHIX] [FUNCS] [NEST]
#          (GRAPHIX defaults to ${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix,
#           FUNCS to 600, NEST to 180 -> 108,000 nodes across CallSite boundaries)
#
# Each function stays well under the parser nesting cap (NEST=180 < 1000):
#
#   let g0 = |x: i64| never(x);
#   let g1 = |x: i64| never(never(...g0(x)...));
#   ..
#   let g600 = |x: i64| never(never(...g599(x)...));
#   let r = array::map([1], |x| g600(x));
#   sys::exit(sys::time::after_idle(duration:100.ms, 0));
#   1
#
# `--check --no-cache` accepts it (exit 0), and calling `g600(1)` directly
# (without `array::map`) prints `1` and exits 0. Passing `|x| g600(x)` to
# `array::map` runs `inspect_pure_call::walk`, which descends through
# `CallSite` into `GXLambda` bodies and `for_each_child` with no
# `ensure_sufficient`.
#
# Expected: prints 1, exit 0 (what FUNCS=300 or a direct `g600(1)` call does).
# Observed (FUNCS=600, NEST=180, debug build at 669c64ea4, default fusion and --no-fusion):
#   thread 'graphix-runtime' (..) has overflowed its stack
#   fatal runtime error: stack overflow, aborting          (exit 134)
# gdb: repeating frames of
#   node::collection::inspect_pure_call::walk -> walk::{closure} ->
#   <Never as Update>::for_each_child -> walk.
GRAPHIX=${1:-${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix}
FUNCS=${2:-600}
NEST=${3:-180}
DIR=$(mktemp -d)
trap 'rm -rf "$DIR"' EXIT
python3 - "$FUNCS" "$NEST" > "$DIR/prog.gx" << 'PY'
import sys
k, n = int(sys.argv[1]), int(sys.argv[2])
print("let g0 = |x: i64| never(x);")
pre, suf = "never(" * n, ")" * n
for i in range(1, k + 1):
    print(f"let g{i} = |x: i64| {pre}g{i-1}(x){suf};")
print(f"let r = array::map([1], |x| g{k}(x));")
print("sys::exit(sys::time::after_idle(duration:100.ms, 0));")
print("1")
PY
XDG_CACHE_HOME="$DIR/cache" timeout -s KILL 30 "$GRAPHIX" --no-cache "$DIR/prog.gx"
echo "exit=$?"
