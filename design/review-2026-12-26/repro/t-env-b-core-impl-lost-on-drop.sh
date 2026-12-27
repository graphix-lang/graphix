#!/bin/bash
# Title: a function that outlives its block loses the block's Eq, Ord, Display and Cast impls
# Command: bash t-env-b-core-impl-lost-on-drop.sh
#   (each line is one REPL input; the REPL drops an input that is an
#   expression when the next one starts, `find` and `show` stay)
# Expected: the second evaluation of each function answers what the first did:
#   ["a", "b", "c", "d", "e"] twice, "A<1> true {"A":10}" twice, as the user
#   trait `Sh` does ("sh1" twice).
# Observed:
#   ["a", "b", "c", "d", "e"]
#   ["missing", "missing", "missing", "missing", "missing"]
#   "A<1> true {"A":10}"
#   "A(1) false error:`JsonError("A has no Cast implementation")"
#   "sh1"
#   "sh1"
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
timeout -s KILL 60 "$G" --no-cache <<'GX' | grep -v '^$\|^Welcome\|^Press\|^-:'
let mut find: fn(x: i64) -> string = |x| "none"
{ type R = Abstract<i64>; impl Ord for R { let cmp = |a, b| select (a.0 < b.0, a.0 == b.0) { (true, _) => `Greater, (_, true) => `Equal, _ => `Less } }; let m = {R(1) => "a", R(2) => "b", R(3) => "c", R(4) => "d", R(5) => "e"}; find <- |x| select m{R(x)} { error as _ => "missing", s => s }; array::map([1, 2, 3, 4, 5], |i| select m{R(i)} { error as _ => "missing", s => s }) }
array::map([1, 2, 3, 4, 5], find)
let mut show: fn(x: i64) -> string = never()
{ type A = Abstract<i64>; impl Display for A { let fmt = |a| "A<[a.0]>" }; impl Eq for A { let eq = |a, b| true }; impl Cast for A { let to_value = |a: A| a.0 * 10 }; show <- |x| "[A(x)] [A(x) == A(x + 1)] [json::write_str(A(x))]"; show(1) }
show(1)
let mut sh: fn(x: i64) -> string = never()
{ type A = Abstract<i64>; trait Sh { val sh: fn(self) -> string }; impl Sh for A { let sh = |a| "sh[a.0]" }; sh <- |x| Sh::sh(A(x)); sh(1) }
sh(1)
GX
