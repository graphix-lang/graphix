#!/bin/bash
# Title: in an impl, a bare call of the trait's method means the dispatcher or this impl's own method
#   by the order the two methods are written in
# Command: bash design/review-2026-12-26/repro/c-traits-impl-bare-sibling-order.sh   (GRAPHIX=<binary> to pick one)
# Expected: the order of an impl's methods changes nothing: a bare method name dispatches, as it does
#   in a trait's default bodies (pin `default_calls_its_sibling_through_dispatch`): wrong_* print 100,
#   array_* print "1; 2", pin_* print 3.
# Observed: with the called method written first, wrong_first prints 1 (this impl's `size`, on a value
#   the other impl is for), array_first is refused ("Array<'a1..> does not contain 'a") and pin_first
#   is refused ("C does not contain D"). pin_last is the impl of the pin
#   `a_method_of_a_dropped_impl_naming_a_later_method_dispatches_by_the_trait`; pin_first swaps its
#   two methods.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
run() { # name, program
  printf '%s\n' "$2" > "$D/$1.gx"
  "$G" --no-cache --check "$D/$1.gx" >/dev/null 2>&1; c=$?
  printf '%-12s check=%s  %s\n' "$1" "$c" "$(timeout -s KILL 5 "$G" --no-cache "$D/$1.gx" 2>&1 | tail -1)"
}
T='trait T { val size: fn(self) -> i64; val total: fn(self) -> i64 }; impl T for Array<i64> { let size = |s| 100; let total = |s| 0 };'
TOT='let total = |s| { let a: Array<i64> = [1]; size(a) }'
X='let x: Array<[i64, string]> = [1, "a"]; T::total(x)'
run wrong_first "$T impl T for Array<[i64, string]> { let size = |s| 1; $TOT }; $X"
run wrong_last  "$T impl T for Array<[i64, string]> { $TOT; let size = |s| 1 }; $X"
S='trait Show { val show: fn(self) -> string; val debug: fn(self) -> string }; impl Show for i64 { let show = |s| "[s]"; let debug = |s| "i64:[s]" };'
SH='let show = |s| str::join(#sep: ", ", array::map(s, |x| show(x)))'
DB='let debug = |s| str::join(#sep: "; ", array::map(s, |x| show(x)))'
run array_first "$S impl<'a: Show> Show for Array<'a> { $SH; $DB }; Show::debug([1, 2])"
run array_last  "$S impl<'a: Show> Show for Array<'a> { $DB; $SH }; Show::debug([1, 2])"
H='trait Sh { val sh: fn(self) -> i64; val k: fn(self) -> i64 }; type D = Abstract<i64>; impl Sh for D { let sh = |d: D| 0; let k = |d: D| d.0 }; type C = Abstract<i64>;'
run pin_first   "$H impl Sh for C { let k = |c: C| c.0 * 2; let sh = |c: C| k(D(c.0)) + 1 }; Sh::sh(C(2))"
run pin_last    "$H impl Sh for C { let sh = |c: C| k(D(c.0)) + 1; let k = |c: C| c.0 * 2 }; Sh::sh(C(2))"
