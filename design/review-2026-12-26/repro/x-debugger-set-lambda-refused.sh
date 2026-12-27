#!/usr/bin/env bash
# `set h = |x| x + 100` is refused with "a value is an expression": a lambda is one
# command:  ./x-debugger-set-lambda-refused.sh      (GRAPHIX=path/to/graphix to override)
# expected: h is set, as it is when the same lambda is bound by an eval first
# observed: "error: a value is an expression"; then, through a binding, "h <- |x| x + 100" and 1 becomes 101
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D
printf 'let mut h = |x: i64| -> i64 x + 1;\nlet v = h(1);\nv\n' > "$D/p.gx"
timeout -s KILL 30 "$G" --no-cache --no-netidx debug --run "$D/p.gx" -c 'set h = |x| x + 100' -c 'print v' \
  -c 'let good = |x| x + 100' -c 'set h = good' -c '0' -c 'print v'
