#!/usr/bin/env bash
# A binding that outlives its REPL input with an undecided Concrete type
# variable is accepted when the variable stands only in a callback's parameter;
# the variable settles to bottom, a later call type checks, and the typed read
# inside it can never succeed. (ti-04 / t-settle-01, cases 3 to 5.)
#
# run:      bash x-rerun-2-repl-callback-concrete-settles-bottom.sh
#           (BIN=<dir of the graphix binary> to use another build)
# expected: `let h = ..` is refused in each case ("the type 'a must be known
#           here"), as it is when 'a stands in the return type (last case)
# observed: factory, select and mut accept `let h` and the call, answer
#           nothing and log
#             JsonError("no concrete return type found")
#           the annotated control prints 6; the return case is refused
BIN=${BIN:-/home/eric/tmp/review-2026-12-26/bin}
case_() {
  echo "=== $1"
  timeout -s KILL 10 "$BIN/graphix" -n -i --no-cache <<<"$2" 2>&1 \
    | grep -v -E 'Welcome|Press|^$'
}
P="let on_json = 'a: Concrete + JsonData + NoError |s: string, cb: fn(v: 'a) -> i64| -> i64 cb(json::read(s)\$)"
MK="let mk = |strict: bool| { let g = 'a: Concrete + JsonData + NoError |s: string, cb: fn(v: 'a) -> i64| -> i64 cb(json::read(#strict: strict, s)\$); g }"
case_ factory "$MK
let h = mk(true)
h(\"5\", |v: i64| v + 1)"
case_ select "$P
let h = select true { true => on_json, false => on_json }
h(\"5\", |v: i64| v + 1)"
case_ mut "$P
let mut h = on_json
h(\"5\", |v: i64| v + 1)"
case_ "control: annotated" "$MK
let h: fn(s: string, cb: fn(v: i64) -> i64) -> i64 = mk(true)
h(\"5\", |v: i64| v + 1)"
case_ "control: 'a in the return type" "let mk = |strict: bool| { let g = 'a: Concrete + JsonData + NoError |s: string| -> 'a json::read(#strict: strict, s)\$; g }
let h = mk(true)"
