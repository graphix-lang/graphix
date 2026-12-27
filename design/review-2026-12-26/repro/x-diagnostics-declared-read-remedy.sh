#!/bin/sh
# Title: reading through a declared type variable says "annotate the binding",
#        which is annotated already; only a bound of the variable helps
# Command: sh design/review-2026-12-26/repro/x-diagnostics-declared-read-remedy.sh [GRAPHIX]
# Expected: 1 to 3 say what node::unknown_read words: "the definition declares
#   `'a`, so declare a bound it reads as a struct, `'a: {..}`, or write its type
#   there"; 4 to 6 name a bound too. 7 and 8 are 1 and 5 with one, and pass.
# Observed (0ea245d8e): 1 to 3 "reading a struct needs its type known here:
#   annotate the binding"; 4 to 6 "type mismatch .. does not contain 'a: unbound"
#   with a generated variable and no remedy.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | grep -v "^Error\|^Caused\|^$" | sed "s|$D/||g"
}
check "1" <<'P'
let f = |x: 'a| x.b; f({b: 1})
P
check "2" <<'P'
let f = |x: 'a| x.0; f((1, 2))
P
check "3" <<'P'
let f = |x: 'a| {x with b: 2}; f({b: 1})
P
check "4" <<'P'
let f = |x: 'a| x[0]; f([1])
P
check "5" <<'P'
let f = |x: 'a| x(1); f(|y| y)
P
check "6" <<'P'
let f = |x: 'a| *x; f(&1)
P
check "7 passes" <<'P'
let f = 'a: {b: i64} |x: 'a| x.b; f({b: 1})
P
check "8 passes" <<'P'
let f = 'a: fn(x: i64) -> i64 |x: 'a| x(1); f(|y| y)
P
