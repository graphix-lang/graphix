#!/bin/sh
# Title: --check overflows the stack in bounds::Solving::reach and
#        Solving::reach_above on a long chain of lets, each built from the one
#        before (one unguarded recursion per cell of the chain)
#
# Command: sh design/review-2026-12-12/repro/x-stack-reach-cell-chain.sh MODE [GRAPHIX] [DEPTH]
#          MODE is `above` or `reach`; GRAPHIX defaults to
#          ${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix, DEPTH to 70000
#
# Both programs are flat (no source nesting).
#
# MODE=above: the chain is a function's body, generalized when the function
# closes (Solving::generalize -> quantify_in -> reach_above):
#
#   let f = |x| {
#   let a0 = x;
#   let a1 = (a0, 1);
#   ..
#   let a70000 = (a69999, 1);
#   a70000
#   };
#   0
#
# MODE=reach: the chain is top-level and a function reads its end
# (CallSite::typecheck0 -> Ref::copy_scheme -> Solving::instantiate_into ->
# reach). Ending the chain with `let y = select 1 { 1 => a70000, _ => null };
# let z = y$;` reaches the same recursion from Solving::fix_round.
#
#   let a0 = 1;
#   let a1 = (a0, 1);
#   ..
#   let a70000 = (a69999, 1);
#   let g = |u| a70000;
#   let r = g(1);
#   0
#
# Expected: the check accepts each, exit 0 (what DEPTH=50000 does).
# Observed (DEPTH=70000, debug build at 669c64ea4), both modes:
#   thread 'graphix-runtime' (..) has overflowed its stack
#   fatal runtime error: stack overflow, aborting          (exit 134)
# gdb: ~63000 frames of Solving::reach_above (above), ~67000 frames of
#   Solving::reach (reach), nothing else between them.
MODE=${1:?MODE is above or reach}
GRAPHIX=${2:-${GRAPHIX_BIN_DIR:-/tmp/review-2026-12-12/bin}/graphix}
DEPTH=${3:-70000}
DIR=$(mktemp -d)
trap 'rm -rf "$DIR"' EXIT
chain() {
    i=1
    while [ "$i" -le "$DEPTH" ]; do
        echo "let a$i = (a$((i - 1)), 1);"
        i=$((i + 1))
    done
}
case "$MODE" in
    above)
        {
            echo "let f = |x| {"
            echo "let a0 = x;"
            chain
            echo "a$DEPTH"
            echo "};"
            echo "0"
        } > "$DIR/prog.gx"
        ;;
    reach)
        {
            echo "let a0 = 1;"
            chain
            echo "let g = |u| a$DEPTH;"
            echo "let r = g(1);"
            echo "0"
        } > "$DIR/prog.gx"
        ;;
    *)
        echo "MODE is above or reach" >&2
        exit 2
        ;;
esac
XDG_CACHE_HOME="$DIR/cache" timeout -s KILL 120 "$GRAPHIX" --check --no-cache "$DIR/prog.gx"
echo "exit=$?"
