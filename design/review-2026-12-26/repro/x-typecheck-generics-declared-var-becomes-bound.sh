#!/bin/bash
# Title: a declared variable passed where a union holds an undecided variable is taken as its bound, not as itself
#
# `opt::or_default` is `fn(o: Option<'a>, default: 'a) -> 'a`. In each program below a
# value of a declared variable is passed for `Option<'b>` (or `['q, null]`). 1 writes the
# variable bare, 2 writes the same variable `'a: Any` in the header: the design doc and the
# skill say the two are one declaration.
#
# Run:      GRAPHIX=/path/to/graphix bash x-typecheck-generics-declared-var-becomes-bound.sh
# Expected: 1 to 7 accepted by --check, and 6 and 7 build and print 1.
# Observed: 1 accepted; 2, 3, 4 refused: "type mismatch 'a: unbound within Any does not
#           contain Any", ".. Number", ".. { id: i64 }"; 5 refused: "[i64, null] does not
#           contain [Number, null]" (f(1) has type [Number, null]);
#           6 and 7 accepted by --check, and refused by the build:
#           "no implementation of S for S" (the value has the trait S as its type).
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
d=$(mktemp -d)
t() {
  printf '%s\n' "$2" > "$d/p.gx"
  out=$(timeout -s KILL 30 "$G" --no-cache --check "$d/p.gx" 2>&1); echo "$1 check=$? $(echo "$out" | grep -E 'mismatch' | cut -c1-150)"
  [ -z "$3" ] || { out=$(timeout -s KILL 30 "$G" --no-cache --expand "$d/p.gx" 2>&1); echo "$1 build=$? $(echo "$out" | grep -E 'no implementation' | cut -c1-150)"; }
}
t 1 "let f = |x: 'a, y: 'a| -> 'a opt::or_default(x, y); f(1, 2)"
t 2 "let f = 'a: Any |x: 'a, y: 'a| -> 'a opt::or_default(x, y); f(1, 2)"
t 3 "let f = 'a: Number |x: 'a, y: 'a| -> 'a opt::or_default(x, y); f(1, 2)"
t 4 "let f = 'a: {id: i64} |x: 'a, y: 'a| -> 'a opt::or_default(x, y); f({id: 1}, {id: 2})"
t 5 "let un = |v: ['q, null]| -> ['q, null] v; let f = 'a: Number |x: 'a| un(x); let r: [i64, null] = f(1); r"
S="trait S { val s: fn(self) -> i64 }; impl S for i64 { let s = |x| x };"
t 6 "$S let f = |x: S| S::s(opt::or_default(x, x)); f(1)" build
t 7 "$S let f = |x: S| opt::or_default(x, x); S::s(f(1))" build
rm -rf "$d"
