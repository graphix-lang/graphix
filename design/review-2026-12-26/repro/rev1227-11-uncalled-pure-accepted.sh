#!/bin/bash
# Title: an uncalled #[pure] definition that is impure passes the build
# Command: GRAPHIX=.. ./uncalled_pure_accepted.sh
# Expected: each refused with "#[pure]: this function is not a pure function of its arguments", as each is once called.
# Observed on head: all accepted. Observed on base: all refused.
d=$(mktemp -d); trap 'rm -rf $d' EXIT
t() { printf '%s\n%s\n' "$2" 'println("accepted"); sys::exit(sys::time::after_idle(duration:50.ms, 0))' > $d/p.gx; echo "$1: $(timeout 20 $GRAPHIX --no-cache $d/p.gx 2>&1 | tail -1 | cut -c1-90)"; }
t "a variable's first argument decides the impl" "trait T { val m: fn(self) -> i64 }; impl T for i64 { let m = |x| x }; impl T for string { let m = |s| count(s) };
let f = 'a: T |a: 'a, b: 'a| -> i64 T::m(b); let g = #[pure] |x: i64| f(x, \"s\");"
t "omitted default is a named impure function" "let imp = |v: i64| count(v); let app = |#f = imp, x: i64| f(x); let g = #[pure] |x: i64| app(x);"
