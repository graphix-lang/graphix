#!/usr/bin/env bash
# A debugger `set` of a function binding answers success, but no call uses the new function
# command:  ./c-rt-set-static-fn.sh            (GRAPHIX=path/to/graphix to override)
# expected: `set f = g` is refused (as a later `f <- g` to a statically called
#           function is), or f(1) becomes 100 and f(3) 300, as with `let mut f`
# observed: "f <- |x: i64| -> i64 x * 100", `print f` shows the new function,
#           and every call, also one evaluated afterwards, runs the old one: 8
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D
cat > "$D/set_fn.gx" <<'GX'
let f = |x: i64| -> i64 x + 5;
let g = |x: i64| -> i64 x * 100;
let mut n = 1;
f(n)
GX
timeout -s KILL 60 "$G" --no-cache debug --run "$D/set_fn.gx" \
  -c 'set f = g' -c 'print f' -c 'set n = 3' -c 'eval f(3)'
echo "--- the same with let mut f"
sed -i 's/^let f/let mut f/' "$D/set_fn.gx"
timeout -s KILL 60 "$G" --no-cache debug --run "$D/set_fn.gx" \
  -c 'set f = g' -c 'print f' -c 'set n = 3' -c 'eval f(3)'
