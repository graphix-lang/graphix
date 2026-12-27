#!/bin/bash
# The capture check resolves a body's `use`s in its own order, not the compiler's: where the two
# differ the function is generalized over an open outer binding, and the kernel crashes.
# Command: GRAPHIX=<graphix> bash capture-walk-installs-uses-in-other-order.sh
# Two modules are named `sub`: the program's own (its `acc` is still open) and `a::sub` (closed).
# Expected: each reads the outer `sub::acc` (it prints "s-1", the outer's), so `f` captures it and is one
#   instance: "s-1", "4702111234474983745-1", as the control, which names the path in the body.
# Observed on 02006be5a and b30e3195f: --check accepts; 1-3 die with SIGSEGV (exit 139);
#   --no-fusion prints both values.
# 1: `use sub::acc; use a::*;`       the compiler installs in written order, the walk globs first
# 2: `use {a::sub, sub::acc};`       to the compiler an item never sees its sibling, to the walk it does
# 3: `use sub as t; use a::*;`       as 1, through a renamed module
# 4: `use {m::*, sub::*};`           as 2, with two globs (`m` has a `sub` of its own)
# 5: `use n::sub; use sub::k as n;`  two `use`s that lead through each other: the compiler installs each at
#                                   its statement, the walk drops both
# Found by a random differential run (gencap2.py, 3790 valid bodies): 14 misses, all with a grouped `use`
#   or two `use`s that lead through each other; the 14 were not each reduced.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT; mkdir "$D/a"
echo 'let mut acc = {a: ["s"]}; let set = |v| { acc <- v; null }' > "$D/sub.gx"
echo 'mod sub' > "$D/a.gx"; echo 'let acc = {a: ["inner"]}' > "$D/a/sub.gx"
run() { echo "== $1"; echo "mod sub; mod a; let f = |p| { $2 }; let z = f(1); let w = sub::set({a: [4702111234474983745]}); let g = |i| { let v = z.0[0]\$; \"[v]-[i]\" }; println(g(1)); sys::exit(sys::time::after_idle(duration:200.ms, 0))" > "$D/main.gx"
  "$G" --check "$D/main.gx" >/dev/null 2>&1; echo "check exit=$?"
  for m in "" --no-fusion; do "$G" --no-cache $m "$D/main.gx" 2>/dev/null | grep -v '^ *$' | tail -2; echo "run $m exit=${PIPESTATUS[0]}"; done; }
run 1 'use sub::acc; use a::*; (acc.a, p)'
run 2 'use {a::sub, sub::acc}; (acc.a, p)'
run 3 'use sub as t; use a::*; (t::acc.a, p)'
run control 'let q = 1; (sub::acc.a, p)'
mkdir -p "$D/m" "$D/n"; echo 'mod sub' > "$D/m.gx"; echo 'let other = 1' > "$D/m/sub.gx"
sed -i 's/^/ /' "$D/sub.gx"
echo 'mod sub' > "$D/n.gx"; cp "$D/sub.gx" "$D/n/sub.gx"
run4() { echo "== $1"; echo "mod m; mod n; mod sub; let f = |p| { $2 }; let z = f(1); let w = $3::set({a: [4702111234474983745]}); let g = |i| { let v = z.0[0]\$; \"[v]-[i]\" }; println(g(1)); sys::exit(sys::time::after_idle(duration:200.ms, 0))" > "$D/main.gx"
  "$G" --check "$D/main.gx" >/dev/null 2>&1; echo "check exit=$?"
  for m in "" --no-fusion; do "$G" --no-cache $m "$D/main.gx" 2>/dev/null | grep -v '^ *$' | tail -2; echo "run $m exit=${PIPESTATUS[0]}"; done; }
run4 4 'use {m::*, sub::*}; (acc.a, p)' sub
mkdir -p "$D/sub" "$D/n/sub"; echo 'let q = 1' | tee "$D/sub/k.gx" > "$D/n/sub/k.gx"
echo 'mod k; let mut acc = {a: ["s"]}; let set = |v| { acc <- v; null }' > "$D/n/sub.gx"
echo 'mod k; let acc: {a: Array<string>} = {a: ["outer"]}' > "$D/sub.gx"
run4 5 'use n::sub; use sub::k as n; (sub::acc.a, p)' n::sub
