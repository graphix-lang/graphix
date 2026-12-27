#!/usr/bin/env bash
# Two writes a session makes to a held program land in the wrong order: `set x = 1` then `x <- 2` leaves x at 1
# command:  ./x-debugger-held-writes-out-of-order.sh      (GRAPHIX=path/to/graphix to override)
# expected: 0, 1, 2 held or not, and x = 2 at the end
# observed: not held 0, 1, 2; held 0, 2, 1 and x = 1
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D
printf 'let mut x = 0;\nx\n' > "$D/p.gx"
echo "--- not held"; timeout -s KILL 30 "$G" --no-cache --no-netidx debug --run "$D/p.gx" -c 'set x = 1' -c 'x <- 2' -c '0' -c '0' -c 'print x'
echo "--- held"; timeout -s KILL 30 "$G" --no-cache --no-netidx debug --run "$D/p.gx" -c pause -c 'set x = 1' -c 'x <- 2' -c continue -c '0' -c '0' -c 'print x'
