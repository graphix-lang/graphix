#!/bin/bash
# Title: the capture check misses a use of the type behind a call it cannot trace; the wrong answer stands
# Command: GRAPHIX=.. ./capture-check-misses.sh
# Expected: refused, naming `let scale` to move up (ruling D97 1(a); book udt/traits.md: "must also be evaluated
#           before any use of the type in the same compilation unit"), or `false`: P(1) and P(2) differ under % 10.
# Observed on head: `true` from every line, both engines, no message.
# Observed on base: the same.
d=$(mktemp -d); trap 'rm -rf $d' EXIT
E1='type P = Abstract<i64>;'; I=$'let scale = 10;\nimpl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };\nprintln("[r]");\nsys::exit(sys::time::after_idle(duration:50.ms, 0))'
t() { printf '%s\n%s\n%s\n' "$E1" "$2" "$I" > $d/p.gx; for m in "" --no-fusion; do printf '%-28s %-12s %s\n' "$1" "$m" "$(timeout 20 $GRAPHIX --no-cache $m $d/p.gx 2>&1 | tail -1 | cut -c1-200)"; done; }
F='let f = |x: i64| P(x) == P(2);'
t "function in a struct" "$F let s = {f: f}; let r = s.f(1);"
t "function in an array" "$F let fs = [f]; let r = (fs[0]\$)(1);"
t "through a reference" "$F let g = &f; let r = (*g)(1);"
t "let mut function" "let mut f = |x: i64| P(x) == P(2); let r = f(1);"
t "chosen by a select" "$F let h = |x: i64| P(x) == P(3); let k = 1; let g = select k { 1 => f, _ => h }; let r = g(1);"
t "a trait's method" "trait T { val m: fn(self) -> bool }; impl T for i64 { let m = |x| P(x) == P(2) }; let r = T::m(1);"
t "a trait's default body" "trait T { val m: fn(self) -> bool = |s| P(1) == P(2) }; impl T for i64 {}; let r = T::m(1);"
mkdir $d/p; printf 'mod p;\nprintln("[p::r]");\nsys::exit(sys::time::after_idle(duration:50.ms, 0))\n' > $d/main.gx
printf 'type P;\nimpl Eq for P;\nval r: bool;\nmod tbl;\n' > $d/p.gxi
printf 'type P = Abstract<i64>;\nlet r = P(1) == P(2);\nmod tbl;\nimpl Eq for P { let eq = |x, y| x.0 %% tbl::scale == y.0 %% tbl::scale }\n' > $d/p.gx
echo 'val scale: i64' > $d/p/tbl.gxi; echo 'let scale = 10' > $d/p/tbl.gx
for m in "" --no-fusion; do printf '%-28s %-12s %s\n' "val of a sibling with a .gxi" "$m" "$(timeout 20 $GRAPHIX --no-cache $m $d/main.gx 2>&1 | tail -1 | cut -c1-200)"; done
