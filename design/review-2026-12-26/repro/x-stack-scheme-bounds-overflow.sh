#!/bin/bash
# Checking an interface overflows the stack on a val whose variables bound one another in a long chain
# (check_scheme_bounds in check_interface_names recurses with no ensure_sufficient).
# Run: bash x-stack-scheme-bounds-overflow.sh [graphix binary]
# Expected: exit 0 at both sizes, as the same bounds on a lambda give.
# Observed (0ea245d8e, debug build, --check): 150000 bounds exit 0; 300000 exit 134 (stack overflow);
#   the lambda exit 0 at 300000.
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -r "$D"' EXIT
for n in 150000 300000; do
  python3 - "$n" "$D" <<'PY'
import sys
n, d = int(sys.argv[1]), sys.argv[2]
b = ", ".join([f"'a{i}: 'a{i+1}" for i in range(n)] + [f"'a{n}: i64"])
open(f"{d}/sig.gx", "w").write(f"let st = mod foo dynamic {{ sig {{ val f: fn<{b}>(x: 'a0) -> i64 }}; source \"let f = |x| 1\" }};\nst\n")
open(f"{d}/lambda.gx", "w").write(f"let f = {b} |x: 'a0| cast<string>(x);\n1\n")
PY
  for p in sig lambda; do
    timeout -s KILL 120 "$G" --no-cache --check "$D/$p.gx" >/dev/null 2>"$D/err"; r=$?
    echo "$p bounds=$n exit=$r $(grep -a -m1 -o 'has overflowed its stack' "$D/err")"
  done
done
