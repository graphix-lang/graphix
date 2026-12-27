#!/usr/bin/env bash
# `break n == 3.0` and `break n == "hello"` over an i64 are accepted and can never be met
# command:  ./x-debugger-break-never-met.sh      (GRAPHIX=path/to/graphix to override)
# expected: refused, as `eval n == 3.0`, `eval n == "hello"` and `set n = 3.0` are
# observed: both breaks are set, n passes 3, and the wait gives up
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D
printf 'let clk = sys::time::timer(duration:100.ms, 6);\nlet mut n: i64 = 0;\nn <- clk ~ n + 1;\nn\n' > "$D/p.gx"
timeout -s KILL 40 "$G" --no-cache --no-netidx debug --held --run "$D/p.gx" -c 'eval n == 3.0' -c 'set n = 3.0' \
  -c 'break n == 3.0' -c 'break n == "hello"' -c continue -c 'wait 3' -c 'print n' | grep -v '^\['
