#!/bin/bash
# Title: a call of a generic function judges again a comparison inside its local generic helper, at the wrong types
#
# `g` is generic over `p` and compares a value holding `p` with one holding the
# enclosing function's declared `'a`. Each call of `f` relates that comparison again
# with `p` still open.
#
# Run:      GRAPHIX=/path/to/graphix bash x-typecheck-generics-nested-helper-check-refuses.sh
# Expected: every line rc=0
# Observed: 1 to 3 rc=0; 4 rc=1 from --check, "cannot compare Array<null> with
#           Array<string>: neither type holds the other", at `f("k", "k")`;
#           5 passes --check, and --expand panics in a debug build, "BUG: InstanceTypes::copied
#           succeeded but bounds::instance failed" (graphix-compiler/src/node/lambda/instance.rs)
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
d=$(mktemp -d)
t() {
  printf '%s\n' "$3" > "$d/p.gx"
  out=$(timeout -s KILL 30 "$G" --no-cache "$2" "$d/p.gx" 2>&1); echo "$1 $2 rc=$? $(echo "$out" | grep -E 'cannot compare|BUG' | head -1 | cut -c1-200)"
}
t 1 --check 'let f = |x: string, y: string| { let g = |p| [p, null] == [x]; g(y) }; f("k", "k")'
t 2 --check 'let f = |x, y| { let g = |p| [p, null] == [x]; g(y) }; f("k", "k")'
t 3 --check "let f = 'a: Discernible |x: 'a, y: 'a| [y, null] == [x]; f(\"k\", \"k\")"
t 4 --check "let f = 'a: Discernible |x: 'a, y: 'a| { let g = |p| [p, null] == [x]; g(y) }; f(\"k\", \"k\")"
P="let f = 'a: Any |x: 'a| { let g = |p| select (x, p) { (_, \`A) => 1, (_, \`B) => 2 }; (g(\`A), g(\`B)) }; (f(\"k\"), f(1.5))"
t 5 --check "$P"
t 5 --expand "$P"
rm -rf "$d"
