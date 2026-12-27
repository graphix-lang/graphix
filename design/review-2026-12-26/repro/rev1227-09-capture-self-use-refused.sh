#!/bin/bash
# Title: a captured `let` whose own initializer uses the type (or a use at another instantiation) is refused,
#        with advice that cannot be followed
# Command: GRAPHIX=.. ./capture-self-use-refused.sh
# Expected: all accepted: false / true / "+1" / (false, false). Nothing reads the method before the let has its value.
# Observed on head: all four refused: "move `let zero` above the use", where the use is `V(0)` inside `let zero`
#           itself; the last says `B<string>` is used at `B(1)`, a B<i64>.
# Observed on base: accepted, both engines print the expected values.
d=$(mktemp -d); trap 'rm -rf $d' EXIT
t() { echo "== $1"; printf '%s;\nsys::exit(sys::time::after_idle(duration:50.ms, 0))\n' "$2" > $d/p.gx; for m in "" --no-fusion; do timeout 20 $GRAPHIX --no-cache $m $d/p.gx 2>&1 | tail -1 | cut -c1-230; done; }
t "Eq against a zero of the type" 'type V = Abstract<i64>; let zero = V(0);
impl Eq for V { let eq = |a, b| a.0 - zero.0 == b.0 - zero.0 }; println("[V(1) == V(2)]")'
t "Ord from a table of the type" 'type S = Abstract<string>; let order = [S("lo"), S("mid"), S("hi")];
let rank = |s: string| array::fold(array::enumerate(order), 0, |r, (i, o)| select o.0 == s { true => i, false => r });
impl Ord for S { let cmp = |a, b| Ord::cmp(rank(a.0), rank(b.0)) }; println("[S("mid") < S("hi")]")'
t "Display relative to a first value" 'type V = Abstract<i64>; let first = V(1);
impl Display for V { let fmt = |v| "+[v.0 - first.0]" }; println("[V(2)]")'
t "impl for B<string>, use of B<i64> above" 'type B<'"'"'a> = Abstract<'"'"'a>; let x = B(1) == B(2); let scale = 10;
impl Eq for B<string> { let eq = |a, b| str::len(a.0) % scale == str::len(b.0) % scale }; println("([x], [B("a") == B("bcd")])")'
