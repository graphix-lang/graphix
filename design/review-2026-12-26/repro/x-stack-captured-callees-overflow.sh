#!/bin/bash
# Binding a function at run time overflows the stack when it reaches a long chain of functions, each naming
# the one before it (BoundKey::of's collect_captured_callees recurses with no ensure_sufficient).
# Run: bash x-stack-captured-callees-overflow.sh [graphix binary]
# Expected: 3, then the value of the function written to g, exit 0, as --no-fusion prints.
# Observed (0ea245d8e, debug build): 60000 functions exit 0; 80000 exit 134 (stack overflow); --no-fusion exit 0.
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -r "$D"' EXIT
for n in 60000 80000; do
  python3 - "$n" "$D" <<'PY'
import sys
n, d = int(sys.argv[1]), sys.argv[2]
s = "let f0 = |x: i64| x;\n" + "".join(f"let f{i} = |x: i64| {{ let z = f{i-1}; x + {i%7} }};\n" for i in range(1, n))
s += f"let clk = sys::time::timer(duration:20.ms, false);\nlet mut g = |x: i64| x;\ng <- clk ~ f{n-1};\n"
s += "let r = g(3);\nsys::exit(sys::time::after_idle(duration:300.ms, 0));\nr\n"
open(f"{d}/p.gx", "w").write(s)
PY
  for m in "" --no-fusion; do
    timeout -s KILL 120 "$G" --no-cache $m "$D/p.gx" >"$D/out" 2>"$D/err"; r=$?
    echo "functions=$n [$m] exit=$r out=$(tr '\n' ' ' <"$D/out") $(grep -a -m1 -o 'has overflowed its stack' "$D/err")"
  done
done
