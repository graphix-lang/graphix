#!/bin/bash
# The debugger's `why` does not say what a `$` dropped unless the operand is
# written as a call, a cast, an index or a slice.
# Run: x-node-contract-why-dropped-operand.sh [graphix binary]
# Expected, by design/debugger.md's table ("the error its operand holds, or the
#   null it strips"): "dropped the error .." or "its operand is null, which it
#   strips" for every one of the eight.
# Observed: only `ok` has it. The other seven end in
#   "everything it reads has a value: the nothing starts in this expression".
G=${1:-graphix}
P=$(mktemp -d)/why.gx
cat > "$P" <<'X'
let k = 1;
let mut sel: [i64, null] = null;
let mut zero = 0;
let a = [1, 2, 3];
let s: {f: [i64, null]} = {f: null};
let r = &sel;
let ok = a[7]$;
let paren = (a[7])$;
let var = sel$;
let field = s.f$;
let deref = (*r)$;
let sampled = (k ~ sel)$;
let checked = (1 /? zero)$;
let picked = select k { 1 => error(`Bad("x")), n => n }$;
(ok, paren, var, field, deref, sampled, checked, picked)
X
for v in ok paren var field deref sampled checked picked; do
  echo "== $v: $(timeout -s KILL 30 "$G" --no-cache --no-fusion debug --run "$P" -c "why $v" 2>&1 |
    grep -v '^\[err\]' | grep -o 'dropped.*\|its operand.*\|everything it reads.*' | head -1)"
done
rm -r "$(dirname "$P")"
