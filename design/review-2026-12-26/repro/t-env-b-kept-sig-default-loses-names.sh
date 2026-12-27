#!/bin/bash
# Title: a function kept past a dropped dynamic module cannot run its sig trait's default method
# Command: bash t-env-b-kept-sig-default-loses-names.sh
# Expected: "dh1" twice, "len3" twice, "dh1" twice (the default calls its sibling
#   `m` bare, or a name the sig imports), as the same trait declared in the
#   block itself, or in a static module's interface, gives.
# Observed: the first call answers, the call after the block is dropped is
#   bottom and logs "... in the instance of foo::T::d(x) at this call site: ..
#   in: m: m not defined" ("len not defined" for the second). The third block
#   is the control: its trait is the block's own, and both calls answer.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
timeout -s KILL 60 "$G" --no-cache <<'GX' 2>&1 | grep -v '^$\|^Welcome\|^Press\|^-:'
let mut h: fn(x: i64) -> string = never()
{ let st = mod foo dynamic { sig { use core; trait T { val m: fn(self) -> string; val d: fn(self) -> string = |s| "d[m(s)]" } }; source "let z = 0" }; impl foo::T for i64 { let m = |s| "h[s]" }; h <- |x| foo::T::d(x); h(1) }
h(1)
let mut i: fn(x: i64) -> string = never()
{ let st = mod foo dynamic { sig { use core; use str::len; trait T { val m: fn(self) -> string; val d: fn(self) -> string = |s| "len[len("abc")]" } }; source "let z = 0" }; impl foo::T for i64 { let m = |s| "h[s]" }; i <- |x| foo::T::d(x); i(1) }
i(1)
let mut j: fn(x: i64) -> string = never()
{ trait T { val m: fn(self) -> string; val d: fn(self) -> string = |s| "d[m(s)]" }; impl T for i64 { let m = |s| "h[s]" }; j <- |x| T::d(x); j(1) }
j(1)
GX
