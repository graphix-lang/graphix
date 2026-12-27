#!/usr/bin/env bash
# A write made while a program is held before its first cycle is answered "it lands when it runs", and is lost
# command:  ./x-debugger-write-before-first-cycle-lost.sh      (GRAPHIX=path/to/graphix to override)
# expected: x = 5 once the program runs (cycle 1 gives x its 0, the write lands after it), d = 10
# observed: x = 0, d = 0, for `set x = 5` and for `x <- 5`: the write is delivered in the first cycle, and the
#           `let` publishes its initializer over it later in that cycle
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D
printf 'let mut x = 0;\nlet d = x * 2;\n"x=[x] d=[d]"\n' > "$D/p.gx"
for w in 'set x = 5' 'x <- 5'; do
  echo "--- $w"
  timeout -s KILL 30 "$G" --no-cache --no-netidx debug --held --run "$D/p.gx" -c "$w" -c continue -c '0' -c '0' -c 'print x' -c 'print d'
done
