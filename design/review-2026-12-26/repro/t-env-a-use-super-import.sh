#!/bin/bash
# `use super::x` and `use self::x` of a name the target module itself imports are refused, though the
# path `super::x` reads it.
# Command: bash design/review-2026-12-26/repro/t-env-a-use-super-import.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: each program checks, as its control (the same name by its path) does.
# Observed at 0ea245d8e: 1 refused "use: no `len` in ``"; 2 "use: no `Mode` in ``"; 3 "use: no `len`
#   in ``"; 4 (a dynamic module's sig) "the sig imports `len`, which nothing above this module
#   declares"; the controls pass.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
run() { echo "== $1"; echo "$2" > "$D/main.gx"; echo "$3" > "$D/sub.gx"
  timeout -s KILL 20 "$G" --no-cache --check "$D/main.gx" 2>&1 | grep -v '^ *$' | tail -1; echo "check exit=${PIPESTATUS[0]}"; }
run '1 a value'      'use array::len; mod sub; len([1]) + sub::v' 'use super::len; let v = len([1, 2])'
run '1 control'      'use array::len; mod sub; len([1]) + sub::v' 'let v = super::len([1, 2])'
run '2 a type'       'use sys::fs::Mode; mod sub; let q: Mode = `Read; (q, sub::v)' 'use super::Mode; let v: Mode = `Read'
run '2 control'      'use sys::fs::Mode; mod sub; let q: Mode = `Read; (q, sub::v)' 'let v: super::Mode = `Read'
run '3 self, a block' 'use array::len; { use self::len as l; l([1, 2]) }' ''
run '3 control'      'use array::len; { let l = self::len; l([1, 2]) }' ''
D1='use array::len; let q = len([1]); let st = mod m dynamic { sig { use '; D2='::len; val v: i64 }; source "let v = len(\[1, 2\])" }; (q, st, m::v)'
run '4 a dynamic sig' "${D1}super${D2}" ''
run '4 control: use array::len' "${D1}array${D2}" ''
