#!/bin/sh
# Title: the notes a type mismatch can carry are never computed in the check:
#        the `Keep hint, the impl bound that is not met, the impl a module hides
# Command: sh design/review-2026-12-26/repro/x-diagnostics-trait-notes-lost.sh [GRAPHIX]
# Expected:
#   1 "..: a [`Keep(T), null] keeps v as `Keep(v)" (TypeMismatch::render)
#   2 "Array<string> does not implement Show: a bound of its impl is not met:
#     string does not implement Show" (Type::bound_refusal), as 3 says of 'a
#   4 "W does not implement Show here: the impl in module /a is not in its
#     interface (declare `impl Show for W;` there)" (Type::bound_refusal)
# Observed (0ea245d8e): the bare "type mismatch .. does not contain ..", each time.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | grep -v "^Error\|^Caused\|^$" | sed "s|$D/||g"
}
check "1" <<'P'
array::filter_map([1, 2], |x| select x { 1 => null, n => n })
P
check "2" <<'P'
trait Show { val show: fn(self) -> string };
impl Show for i64 { let show = |x| "i" };
impl<'b: Show> Show for Array<'b> { let show = |xs| "arr" };
let s: Array<string> = ["a"];
Show::show(s)
P
check "3 a declared variable: told" <<'P'
trait Show { val show: fn(self) -> string };
impl Show for i64 { let show = |x| "i" };
impl<'b: Show> Show for Array<'b> { let show = |xs| "arr" };
let f = |s: Array<'a>| Show::show(s);
0
P
echo "--- 4 a.gx implements Show for W, a.gxi does not say so; b.gx uses it"
printf 'type W = Abstract<i64>;\ntrait Show { val show: fn(self) -> string };\nval mk: fn(x: i64) -> W;\n' > "$D/a.gxi"
printf 'impl Show for W { let show = |w| "[w.0]" };\nlet mk = |x| W(x)\n' > "$D/a.gx"
printf 'val out: string;\n' > "$D/b.gxi"
printf 'let out = super::a::Show::show(super::a::mk(1))\n' > "$D/b.gx"
printf 'mod a;\nmod b;\nb::out\n' > "$D/main.gx"
timeout -s KILL 30 "$G" --no-cache --check "$D/main.gx" 2>&1 | tail -1
