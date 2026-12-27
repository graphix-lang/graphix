#!/bin/bash
# A `val` with a type variable refuses an unannotated `let` whose decided type
# fits it; the same `let` annotated with that very type is accepted.
#
# run:      ./x-check-build-val-refuses-decided-let.sh   (GRAPHIX=<binary> to override)
# expected: every program accepted: null fits [fn(x: 'a) -> null, null], and a
#           fn(x: Any) -> i64 fits fn(x: 'a) -> i64
# observed: the unannotated one of each pair is refused, "where the signature
#           declares 'a, a type each use picks, the implementation writes it to a
#           binding outside its let ..", though nothing is written
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
try() {
    printf '%s\n' "$1" > "$D/m.gxi"; printf '%s\n' "$2" > "$D/m.gx"
    printf 'mod m;\n%s\n' "$3" > "$D/p.gx"
    echo "val:  $1"; echo "body: $2"
    if out=$(timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1); then
        echo "  accepted"
    else
        echo "  REFUSED: $(printf '%s' "$out" | tail -1 | cut -c1-240)"
    fi
}
V='val c: {n: i64, on: [fn(x: '"'"'a) -> null, null]}'
try "$V" 'let c = {n: 1, on: null}' 'm::c.n'
try "$V" 'let c: {n: i64, on: null} = {n: 1, on: null}' 'm::c.n'
V='val f: fn(x: '"'"'a) -> i64'
try "$V" 'let k = |z: i64| |x: Any| z; let f = k(0)' '(m::f(1), m::f("s"))'
try "$V" 'let k = |z: i64| |x: Any| z; let f: fn(x: Any) -> i64 = k(0)' '(m::f(1), m::f("s"))'
