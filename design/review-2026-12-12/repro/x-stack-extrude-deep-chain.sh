#!/bin/sh
# Title: --check overflows the stack in bounds::Solving::extrude when a function
#        writes a value built by a long chain of lets to an outer binding
#        (extrude recurses per cell and per type level with no ensure_sufficient)
#
# Command: sh design/review-2026-12-12/repro/x-stack-extrude-deep-chain.sh [GRAPHIX] [DEPTH]
#          (GRAPHIX defaults to ${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix, DEPTH to 8000)
#
# The program is flat (no source nesting):
#
#   let outer = never();
#   let f = |x| {
#   let a0 = x;
#   let a1 = (a0, 1);
#   ..
#   let a8000 = (a7999, 1);
#   outer <- a8000;
#   0
#   };
#   0
#
# Expected: the check accepts it, exit 0 (what DEPTH=5000 does).
# Observed (DEPTH=8000, debug build at 669c64ea4):
#   thread 'graphix-runtime' (..) has overflowed its stack
#   fatal runtime error: stack overflow, aborting          (exit 134)
# gdb: ~6900 repeats of Solving::extrude -> extrude::{closure#4} (a cell's
#   lower bounds) -> extrude -> Type::cow_children -> extrude::{closure#12},
#   under Solving::relate_in <- Type::check_contains <- Connect::typecheck0.
# `[a0]` chains abort the same way.
GRAPHIX=${1:-${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix}
DEPTH=${2:-8000}
DIR=$(mktemp -d)
trap 'rm -rf "$DIR"' EXIT
{
    echo "let outer = never();"
    echo "let f = |x| {"
    echo "let a0 = x;"
    i=1
    while [ "$i" -le "$DEPTH" ]; do
        echo "let a$i = (a$((i - 1)), 1);"
        i=$((i + 1))
    done
    echo "outer <- a$DEPTH;"
    echo "0"
    echo "};"
    echo "0"
} > "$DIR/prog.gx"
XDG_CACHE_HOME="$DIR/cache" timeout -s KILL 120 "$GRAPHIX" --check --no-cache "$DIR/prog.gx"
echo "exit=$?"
