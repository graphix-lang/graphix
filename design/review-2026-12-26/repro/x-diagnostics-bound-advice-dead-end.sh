#!/bin/sh
# Title: following the advice given for `|x: 'a| x + 1` leads to a refusal with
#        no advice: no bound of 'a makes it pass
# Command: sh design/review-2026-12-26/repro/x-diagnostics-bound-advice-dead-end.sh [GRAPHIX]
# Expected: the first refusal says what works: write the parameter's type
#   (`|x: i64|`) or leave it untyped (5 and 6 pass).
# Observed (0ea245d8e): 1 says "add Singleton to the bound of 'a"; 2 does that
#   and is refused with no remedy, as is 3 (and `'a: i64`: no bound passes). The
#   same for `==` (7, 8), whose second refusal says the two are never equal
#   (f(1) would make them so), and `<` (9, 10); there a bound at the other
#   operand's type passes (11, 12), which nothing says.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | grep -v "^Error\|^Caused\|^$" | sed "s|$D/||g"
}
check "1" <<'P'
let f = |x: 'a| x + 1; f(2)
P
check "2 as told" <<'P'
let f = 'a: Singleton |x: 'a| x + 1; f(2)
P
check "3 the bound the message quotes" <<'P'
let f = 'a: Number + Singleton |x: 'a| x + 1; f(2)
P
check "5 passes" <<'P'
let f = |x: i64| x + 1; f(2)
P
check "6 passes" <<'P'
let f = |x| x + 1; f(2)
P
check "7 ==" <<'P'
let f = |x: 'a| x == 1; f(2)
P
check "8 == as told" <<'P'
let f = 'a: Discernible |x: 'a| x == 1; f(2)
P
check "9 <" <<'P'
let f = |x: 'a| x < 1; f(2)
P
check "10 < as told" <<'P'
let f = 'a: Ordered |x: 'a| x < 1; f(2)
P
check "11 passes" <<'P'
let f = 'a: i64 |x: 'a| x == 1; f(2)
P
check "12 passes" <<'P'
let f = 'a: Number |x: 'a| x < 1; f(2)
P
