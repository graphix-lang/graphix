#!/bin/sh
# Title: a refusal prints what a Collection function returns as its constructor's
#        cells beside an argument, never as the Array the call gave
# Command: sh design/review-2026-12-26/repro/t-typ-print-app-ctor-lower-unfilled.sh [GRAPHIX]
# Expected: 1 and 2 name the value as 3 and 4 do: "string does not contain
#   Array<..>". They are the same calls through a function whose parameter is
#   annotated `Collection<i64>`, or whose constructor is declared.
# Observed (0ea245d8e): 1 "string does not contain 'self: unbound within
#   Collection & '#c: unbound within Collection above Array<'_> above '#c:
#   unbound within Collection above Array<'_><'b: unbound above i64>";
#   2 "string does not contain 'f: unbound within Collection above
#   Array<'_><string>".
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | grep "type mismatch"
}
check "1" <<'P'
let double = |c: Collection<i64>| Collection::map(c, |x| x * 2);
let y = double([1, 2]);
str::len(y)
P
check "2" <<'P'
let show = 'f: Collection |c: 'f<i64>| -> 'f<string> Collection::map(c, |x| "[x]");
let y: string = show([1, 2]);
y
P
check "3" <<'P'
let double = |c| Collection::map(c, |x| x * 2);
let y = double([1, 2]);
str::len(y)
P
check "4" <<'P'
let y: string = Collection::map([1, 2], |x| x * 2);
y
P
