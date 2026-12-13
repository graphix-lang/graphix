#!/bin/sh
# Title: the first call, from a later REPL input, of a function whose body
#        holds a seq is refused ("this input would decide a type of an
#        earlier input"); the same call entered again is accepted
#
# Command: sh design/review-2026-12-12/repro/x-repl-seq-fn-first-call-refused.sh
#          (GRAPHIX=/path/to/graphix to pick the binary)
#
# Session, one input a line:
#      let w = |y: i64| -> i64 seq y { let a = y + 1; a * 2 }
#      w(1)
#      w(1)
#      let v = |y: i64| -> i64 seq y { y + 1 }; v(1)
#      v(1)
#      let k = |x: i64| { catch(e) println("[e]"); x + 1 }
#      k(1)
#      let t = |x: i64| { let u = never(); x }
#      t(1)
#
# Expected: `w(1)` shows `-: i64` and 4 both times; the fourth line shows 2.
# Observed: the first `w(1)` is refused:
#             error: in expr w(1) ..
#             this input would decide a type of an earlier input: annotate
#             the binding it decides
#           the second `w(1)`, the same text, shows `-: i64` and 4: the
#           refused input left its decision behind. The fourth line (the
#           definition and its first call on one line, two statements) is
#           refused the same way and rolls the definition back, so `v(1)`
#           is "v not defined": entering it again never helps.
#           `k(1)` and `t(1)` are refused the same way: it is any
#           function whose body leaves a type open that its signature does
#           not reach (a catch binder nothing decides, an unused
#           `never()` or `[]`), and every seq has one (the machine's own
#           `catch(#seqcatch) rethrow(#seqcatch)`).
#           The same holds for `seqq`, a seq with `try .. with`, a
#           function of a module loaded with `mod` in an earlier input,
#           and the debugger's eval (`graphix --no-fusion debug --run
#           prog.gx -c 'w(1)'` where prog.gx defines w and never calls
#           it). As one script the program runs.
# GRAPHIX_TASK_AUDIT=1 names the write: Catch::typecheck0_instance (or
# Qop::typecheck0_instance -> InstanceTypes::settle -> Type::take_row) ->
# TVar::write_binding -> lower_in -> TVar::claim: the instance binds its
# own cell to the definition's row, and the lowering of the row's open
# cell, which an earlier input made, is counted as a decision about it.
GRAPHIX=${GRAPHIX:-/home/eric/tmp/review-2026-12-12/bin/graphix}
CACHE=$(mktemp -d)
( while IFS= read -r l; do printf '%s\n' "$l"; sleep 1; done; sleep 1 ) <<'EOS' \
    | XDG_CACHE_HOME=$CACHE timeout -s KILL 60 "$GRAPHIX" --no-netidx --no-cache --no-init 2>&1
let w = |y: i64| -> i64 seq y { let a = y + 1; a * 2 }
w(1)
w(1)
let v = |y: i64| -> i64 seq y { y + 1 }; v(1)
v(1)
let k = |x: i64| { catch(e) println("[e]"); x + 1 }
k(1)
let t = |x: i64| { let u = never(); x }
t(1)
EOS
echo "exit=$?"
rm -rf "$CACHE"
