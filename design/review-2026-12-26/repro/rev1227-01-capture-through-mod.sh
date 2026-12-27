#!/bin/bash
# A `mod` in a function's body hides what the module reads of the function's surroundings from the
# capture check: the check accepts, the kernel dereferences an i64 the program picked.
# Command: GRAPHIX=<graphix> bash mod-in-body-capture.sh
# Expected: as the control (the module's text written in the body): `f` is one instance, the run
#   prints "s-1" and "4702111234474983745-1".
# Observed on 02006be5a: --check exits 0; the run dies with SIGSEGV (exit 139) for 1 (a `use`)
#   and 2 (a path) and 3 (in a `fresh` body). With --no-fusion both values print. The explicit form 4,
#   `|x: 'a| { mod sub; .. }`, is accepted where the control `|x: 'a| (acc.a, x)` is refused,
#   "a generic function cannot capture `acc` whose type is not yet decided".
# Observed on b30e3195f: the same. Older than this range, but the hole c-bind-01 describes.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
tail='let z = f(1); acc <- {a: [4702111234474983745]}; let g = |i| { let v = z.0[0]$; "[v]-[i]" }; println(g(1)); sys::exit(sys::time::after_idle(duration:200.ms, 0))'
run() { echo "== $1"; printf '%s\n' "$2" > "$D/sub.gx"; printf '%s\n' "$3" > "$D/main.gx"
  "$G" --check "$D/main.gx" >/dev/null 2>&1; echo "check exit=$?"
  for m in "" --no-fusion; do "$G" --no-cache $m "$D/main.gx" 2>&1 | grep -v '^ *$' | tail -2; echo "run $m exit=${PIPESTATUS[0]}"; done; }
run '1 use super::acc' 'use super::acc; let get = |y| acc.a' 'let mut acc = {a: ["s"]}; let f = |x| { mod sub; (sub::get(0), x) }; '"$tail"
run '2 super::acc.a' 'let v = super::acc.a' 'let mut acc = {a: ["s"]}; let f = |x| { mod sub; (sub::v, x) }; '"$tail"
run '3 in a fresh body' 'let v = super::acc.a' 'let mut acc = {a: ["s"]}; let f = |x| fresh x { mod sub; (sub::v, x) }; '"$tail"
run 'control: written in the body' '1' 'let mut acc = {a: ["s"]}; let f = |x| { let v = acc.a; (v, x) }; '"$tail"
run "4 explicit 'a" 'let v = super::acc.a' 'let mut acc = {a: ["s"]}; let f = |x: '"'"'a| { mod sub; (sub::v, x) }; println("[f(1)]"); sys::exit(sys::time::after_idle(duration:200.ms, 0))'
run "control 4" '1' 'let mut acc = {a: ["s"]}; let f = |x: '"'"'a| (acc.a, x); println("[f(1)]"); sys::exit(sys::time::after_idle(duration:200.ms, 0))'
