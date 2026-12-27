#!/bin/bash
# Passing a function as an argument walks the functions it captures as a tree: exponential on helpers
# that share helpers, and quadratic over a run for a callback that wraps a callback
# (fn_def_fingerprint has no memo).
# Run: bash x-stack-fingerprint-dag.sh [graphix binary]
# Expected: `pass` builds in the time of `control` (the same helpers, not passed); `cps` grows about as `plain`.
# Observed (0ea245d8e, debug build, ms): pass 30: ~450, 32: ~1100, 34: ~2300, 36: ~5700; control ~145 throughout.
#   cps 500: ~470, 1000: ~890, 2000: ~2400, 3000: ~5100; plain 220-300.
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -r "$D"' EXIT
ms() { local s=$(date +%s%N); timeout -s KILL 120 "$@" >/dev/null 2>&1; echo "exit=$? $(( ($(date +%s%N) - s) / 1000000 ))ms"; }
for n in 30 32 34 36; do
  python3 - "$n" "$D" <<'PY'
import sys
n, d = int(sys.argv[1]), sys.argv[2]
s = "let f0 = |x: i64| x;\nlet f1 = |x: i64| x + 1;\n"
s += "".join(f"let f{i} = |x: i64| f{i-1}(x) + f{i-2}(x);\n" for i in range(2, n + 1))
open(f"{d}/pass.gx", "w").write(s + f"let ap = |g: fn(x: i64) -> i64| 1;\nap(f{n})\n")
open(f"{d}/control.gx", "w").write(s + f"let ap = |g: i64| 1;\nlet h = f{n};\nap(1)\n")
PY
  for p in pass control; do echo "helpers=$n $p $(ms "$G" --no-cache --expand "$D/$p.gx")"; done
done
END='sys::exit(sys::time::after_idle(duration:50.ms, r ~ 0));
r'
for n in 500 1000 2000 3000; do
  printf 'let rec sum = |n: i64, k: fn(x: i64) -> i64| -> i64 select n { 0 => k(0), n => sum(n - 1, |x| k(x + n)) };\nlet r = sum(%s, |x| x);\n%s\n' "$n" "$END" > "$D/cps.gx"
  printf 'let rec sum = |n: i64, k: i64| -> i64 select n { 0 => k, n => 1 + sum(n - 1, k + n) };\nlet r = sum(%s, 0);\n%s\n' "$n" "$END" > "$D/plain.gx"
  for p in cps plain; do echo "deep=$n $p $(ms "$G" --no-cache --no-fusion "$D/$p.gx")"; done
done
