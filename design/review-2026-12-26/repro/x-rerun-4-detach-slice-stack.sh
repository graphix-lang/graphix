#!/bin/sh
# Title: DetachMemo::detach_slice overflows the stack on a deep tuple, variant,
#        set or abstract type (Type::detach_open_refs_memo guards only the
#        array, struct, ref and cell arms)
#
# Command: sh design/review-2026-12-26/repro/x-rerun-4-detach-slice-stack.sh [GRAPHIX] [LINES]
#          GRAPHIX defaults to ${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix
#
# LINES (default 300) lets, each wrapping the one before in 50 tuples, so no
# expression nests past 50 and the value's type is LINES * 50 deep:
#
#   let a0 = 1;
#   let a1 = ((..((a0, 1), 1)..), 1);
#   ..
#   let g = |u| a300;
#   let r = g(1);
#   0
#
# Expected: every mode prints 0 (what --check, --no-fusion and the same chain
#   of arrays do).
# Observed (debug build at 0ea245d8e): --check and --no-fusion succeed; a run
#   and --expand abort:
#     thread 'graphix-runtime' (..) has overflowed its stack
#     fatal runtime error: stack overflow, aborting
#   200 lines pass. gdb on a chain of 20000 lets, each `T(the one before): some
#   41,600 frames of Type::detach_open_refs_memo / DetachMemo::detach_slice /
#   Type::cow_slice under DefFnType::resolve, called by
#   fusion::lowering::build_lambda_kernel.
GRAPHIX=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
LINES_=${2:-300}
DIR=$(mktemp -d)
trap 'rm -rf "$DIR"' EXIT
gen() { # opening, closing
    awk -v n="$LINES_" -v o="$1" -v c="$2" 'BEGIN {
        for (j = 0; j < 50; j++) { a = a o; b = b c }
        print "let a0 = 1;"
        for (i = 1; i <= n; i++) print "let a" i " = " a "a" (i - 1) b ";"
        print "let g = |u| a" n ";"
        print "let r = g(1);"
        print "0"
    }'
}
gen '(' ', 1)' > "$DIR/tuple.gx"
gen '`T(' ')' > "$DIR/variant.gx"
gen '[' ']' > "$DIR/array.gx"
for p in tuple variant array; do
    for mode in "--check" "--no-fusion --expand" "--expand"; do
        XDG_CACHE_HOME="$DIR/cache" timeout -s KILL 60 "$GRAPHIX" --no-cache $mode \
            "$DIR/$p.gx" > "$DIR/out" 2>&1 &
        wait $!
        rc=$?
        echo "$p $mode: exit=$rc $(grep -m1 -o 'stack overflow, aborting' "$DIR/out")"
    done
done
