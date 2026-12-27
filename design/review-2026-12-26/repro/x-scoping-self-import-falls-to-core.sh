#!/bin/bash
# `use self::x` or `use super::x` of a value bound further down silently reads core's `x`, or an outer
# block's, in place of being refused.
# Command: bash design/review-2026-12-26/repro/x-scoping-self-import-falls-to-core.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: each program refused, as the controls are ("mymax not defined"): the import names the
#   module's own binding, whose value exists only below its `let`.
# Observed at 0ea245d8e: the first prints (2, 99), core's `max` inside the module and the program's
#   outside it; the second prints 1 (core's `min`); the third prints "block v". Each says only
#   "unused import". Only the two controls are refused.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
run() { echo "== $1"; printf '%s\n' "$2" > "$D/main.gx"
  timeout -s KILL 5 "$G" --no-cache "$D/main.gx" 2>&1 | grep -v '^ *$' | tail -3; }
printf 'use super::max;\nlet r = max(1, 2)\n' > "$D/c.gx"
run 'super::max, core has a max' 'mod c; let max = |a: i64, b: i64| 99; let t = 1; (c::r, max(1, 2))'
run 'self::min, core has a min' 'let r = { let z = 1; use self::min; min(1, 2) }; let min = |a: i64, b: i64| 99; r'
run 'self::v, the block has a v' 'let r = { let v = "block v"; let g = { use self::v; let z = 0; v }; g }; let v = 7; r'
printf 'use super::mymax;\nlet r = mymax(1, 2)\n' > "$D/c.gx"
run 'control: a name core has not' 'mod c; let mymax = |a: i64, b: i64| 99; let t = 1; (c::r, mymax(1, 2))'
run 'control: the same name by its path' 'let r = { let z = 1; self::min(1, 2) }; let min = |a: i64, b: i64| 99; r'
