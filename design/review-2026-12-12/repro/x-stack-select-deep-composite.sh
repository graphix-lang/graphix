#!/bin/sh
# Title: a select over a value whose type is a deep tuple/struct/variant nest
#        overflows the runtime thread's stack at its first consult
#        (typ::cast::shallow_child <-> shallowify recurse with no ensure_sufficient)
#
# Command: sh design/review-2026-12-12/repro/x-stack-select-deep-composite.sh [GRAPHIX] [DEPTH]
#          (GRAPHIX defaults to ${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix, DEPTH to 10000)
#
# The program is flat: no source nesting, so the parser's limit does not
# apply, and `--check` accepts it at any depth:
#
#   let a0 = 1;
#   let a1 = (a0, 1);
#   ..
#   let a10000 = (a9999, 1);
#   let r = select a10000 { v => 1 };
#   sys::exit(sys::time::after_idle(duration:100.ms, 0));
#   r
#
# Expected: prints 1, exit 0 (what DEPTH=5000 does).
# Observed (DEPTH=10000, debug build at 669c64ea4, with and without --no-fusion):
#   thread 'graphix-runtime' (..) has overflowed its stack
#   fatal runtime error: stack overflow, aborting          (exit 134)
# gdb: ~7200 repeats of shallow_child -> shallow_child -> Type::cow_slice ->
#   Type::cow_children -> shallowify, under ShallowScrutinee::discriminant <-
#   PatternNode::shallow_discriminant <- Select::update.
# `{a: a0}` and `` `A(a0) `` chains abort the same way; `[a0]`, `[<a0>]` and
# `{"k" => a0}` chains do not (their parts go through shallow_part, which is
# guarded).
GRAPHIX=${1:-${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix}
DEPTH=${2:-10000}
DIR=$(mktemp -d)
trap 'rm -rf "$DIR"' EXIT
{
    echo "let a0 = 1;"
    i=1
    while [ "$i" -le "$DEPTH" ]; do
        echo "let a$i = (a$((i - 1)), 1);"
        i=$((i + 1))
    done
    echo "let r = select a$DEPTH { v => 1 };"
    echo "sys::exit(sys::time::after_idle(duration:100.ms, 0));"
    echo "r"
} > "$DIR/prog.gx"
XDG_CACHE_HOME="$DIR/cache" timeout -s KILL 120 "$GRAPHIX" --no-cache --no-fusion "$DIR/prog.gx"
echo "exit=$?"
