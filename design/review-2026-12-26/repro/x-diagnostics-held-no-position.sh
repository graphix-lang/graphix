#!/bin/sh
# Title: a refusal of a value held at a union (or a trait) names no position,
#        and in a program of several files names the wrong file
# Command: sh design/review-2026-12-26/repro/x-diagnostics-held-no-position.sh [GRAPHIX]
# Expected: each refusal is placed at the argument or initializer, as programs
#   2 and 7 are (the same mistake where the value's type is decided already);
#   the last, whose mistake is at a.gx line 3, names a.gx.
# Observed (0ea245d8e): programs 1, 3, 4, 5 and 6 print the bare mismatch or
#   "could go to more than one member", with no line and no expression; the
#   last says "Error: in file main.gx" and nothing about a.gx.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
check() { # reads one program from stdin
    cat > "$D/p.gx"; echo "--- $1"; cat "$D/p.gx"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | grep -v "^Error\|^Caused\|^$" | sed "s|$D/||g"
}
check "1 union argument, not placed" <<'P'
let draw = |c: [Array<i64>, Array<f64>]| 1;
let label = "x";
let a = draw([1, 2]);
let b = draw([label]);
a + b
P
check "2 the same with the array annotated: placed" <<'P'
let draw = |c: [Array<i64>, Array<f64>]| 1;
let bad: Array<string> = ["x"];
let a = draw([1, 2]);
let b = draw(bad);
a + b
P
check "3 initializer" <<'P'
let u = 1;
let x: [Map<string, i64>, Map<string, string>] = {"a" => true};
x
P
check "4 ambiguous member: no position, and nothing to annotate is named" <<'P'
let f = |x: ['a, 'b]| x;
let u = 1;
f(1)
P
check "5 goes to no member" <<'P'
let f = |x: ['a, 'b], y: 'a, z: 'b| x;
let u = 1;
f(true, 1, "s")
P
check "6 trait argument" <<'P'
trait Show { val show: fn(self) -> string };
impl Show for i64 { let show = |x| "i" };
impl<'b: Show> Show for Array<'b> { let show = |xs| "arr" };
Show::show(["a"])
P
check "7 trait argument, annotated: placed" <<'P'
trait Show { val show: fn(self) -> string };
impl Show for i64 { let show = |x| "i" };
impl<'b: Show> Show for Array<'b> { let show = |xs| "arr" };
let s: Array<string> = ["a"];
Show::show(s)
P
echo "--- 8 the mistake is in a.gx, line 3"
printf 'let u = 1;\nlet g = |x: [Array<i64>, Array<string>]| x;\nlet y = g([1.5]);\nlet w = 2\n' > "$D/a.gx"
printf 'mod a;\na::w\n' > "$D/main.gx"
timeout -s KILL 30 "$G" --no-cache --check "$D/main.gx" 2>&1 | sed "s|$D/||g"
