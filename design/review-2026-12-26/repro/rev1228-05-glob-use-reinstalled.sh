#!/bin/bash
# A function's body resolves its glob `use`s again at every compile of the body, through the table the first
# compile left. The instance reads another binding than the check did: a wrong value, or SIGSEGV in native code.
# Command: GRAPHIX=<graphix> bash rev1228-05-glob-use-reinstalled.sh
# `use sub::*; use m::*;` where `m` has a submodule `sub` of its own. In a block, and at the check, `sub::*` is the
#   program's `sub`. At the instance `sub` is found through `m::*`, so `m::sub::*` is globbed besides.
# Expected: in 1 and 2 the block and the function print the same value. In 2 it is "outer": "an item never sees a name its
#   sibling installs" (compile_use_items_at, node/module/uses.rs). (Which value 1 should give is the live CR x-scoping-05.)
#   3-5 print outer-1, outer-1, (["outer"], 1); 6 runs, or the check refuses it.
# Observed on eaf5f7108 (head) and 02006be5a (base), the same: --check accepts all six. 1 and 2: fused exit 139 (SIGSEGV),
#   --no-fusion prints "block outer, function 4702111234474983745". 3: fused exit 139; 4: fused exit 134 (abort); both with
#   --no-fusion log ArrayIndexError("expected an array") and print nothing. 5: the run is refused, "a node of an instance is
#   (i64, i64) where its definition's check settled (Array<string>, i64)". 6: the run is refused, "`q` is ambiguous".
# Observed on b30e3195f: 1 and 2 print one value for both forms; 3, 4 and 6 are refused by the check; 5 runs.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT; mkdir "$D/m"
echo 'let q = 1' > "$D/sub.gx"; echo 'mod sub; let w = "m"' > "$D/m.gx"
echo 'let v = 4702111234474983745; let q = 2' > "$D/m/sub.gx"
X='sys::exit(sys::time::after_idle(duration:200.ms, 0))'
run() { echo "== $1"; echo "mod sub; mod m; $2; $X" > "$D/main.gx"
  "$G" --check "$D/main.gx" >/dev/null 2>&1; echo "check exit=$?"
  for x in "" --no-fusion; do "$G" --no-cache $x "$D/main.gx" 2>&1 | grep -v '^ *$\|WARNING' | tail -1 | sed "s#$D/##g"; echo "run $x exit=${PIPESTATUS[0]}"; done; }
run '1 two uses'  'let v = "outer"; let b = { use sub::*; use m::*; v }; let f = |p| { use sub::*; use m::*; v }; println("block [b], function [f(1)]")'
run '2 one group' 'let v = "outer"; let b = { use {m::*, sub::*}; v }; let f = |p| { use {m::*, sub::*}; v }; println("block [b], function [f(1)]")'
run '3 a function' 'let v = ["outer"]; let f = |p: i64| { use sub::*; use m::*; v }; let g = |i| { let s = f(1)[0]$; "[s]-[i]" }; println(g(1))'
run '4 a callback' 'let v = ["outer"]; let g = |i| { let s = array::map([1], |x| { use sub::*; use m::*; v })[0]$[0]$; "[s]-[i]" }; println(g(1))'
run '5 a tuple' 'let v = ["outer"]; let f = |p| { use sub::*; use m::*; (v, p) }; println("[f(1)]")'
run '6 the check accepts, the build refuses' 'let f = |p| { use sub::*; use m::*; q }; println("[f(1)]")'
