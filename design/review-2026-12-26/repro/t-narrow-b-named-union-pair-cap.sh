#!/bin/bash
# A typedef with over 1000 members, or a literal of over 1000 distinct parts, is refused against its name
#
# bash t-narrow-b-named-union-pair-cap.sh   (GRAPHIX=<the graphix binary>)
#
# Expected: all five programs check (each is fully annotated and finite).
# Observed: the ones that write the type out check; the ones that name it are
# refused past 1000 members:
#   named union, 1000 members: ok
#   named union, 1002 members: type check exceeded the recursive expansion limit (1000 pairs)
#     comparing Big and `V909: annotate the types
#   same union written out, 1002 members: ok
#   select over the named union, 1002 members: type check exceeded the recursive expansion limit ...
#   literal tree of a declared type: type check exceeded the recursive expansion limit ...
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
gen() { python3 - "$1" "$2" <<'PY'
import sys, random
kind, n = sys.argv[1], int(sys.argv[2])
v = [f'`V{i}' for i in range(n)]
big, sub = '[' + ', '.join(v) + ']', '[' + ', '.join(v[1:]) + ']'
if kind == 'named':
    print(f'type Big = {big};\n|x: {sub}| {{ let b: Big = x; b }}')
elif kind == 'inline':
    print(f'|x: {sub}| {{ let b: {big} = x; b }}')
elif kind == 'select':
    print(f'type Big = {big};\n|x: Big| select x {{ `V0 => 0, Big as _ => 1 }}')
else:
    r = random.Random(3)
    def tree(n):
        if n <= 1: return r.choice(['`Num(1)', '`Var("x")'])
        if n == 2: return f'`Neg({tree(1)})'
        k = r.randrange(1, n - 1)
        return f'`{r.choice(["Add", "Mul"])}({tree(k)}, {tree(n - 1 - k)})'
    print('type E = [`Num(i64), `Var(string), `Neg(E), `Add(E, E), `Mul(E, E)];')
    print(f'let e: E = {tree(n)};\ne')
PY
}
try() {
  gen "$2" "$3" > "$D/p.gx"
  if out=$(timeout -s KILL 60 "$G" --no-cache --check "$D/p.gx" 2>&1); then echo "$1: ok"
  else echo "$1: $(echo "$out" | tail -1 | cut -c1-140)"; fi
}
try "named union, 1000 members" named 1000
try "named union, 1002 members" named 1002
try "same union written out, 1002 members" inline 1002
try "select over the named union, 1002 members" select 1002
try "literal tree of a declared type" tree 5000
