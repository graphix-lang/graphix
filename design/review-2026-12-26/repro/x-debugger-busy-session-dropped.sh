#!/usr/bin/env bash
# A session that watches a busy program is disconnected when its break holds the program
# command:  ./x-debugger-busy-session-dropped.sh      (GRAPHIX=path/to/graphix to override)
# expected: every run ends in "break 9: held after cycle 200000: .." and `print n`, exit 0
# observed: in about half the runs "Error: the debugger closed the connection", exit 1: the break is met and the
#           program is held, and the session that set it is never told
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D
cat > "$D/p.gx" <<'GX'
let mut n = 0;
n <- n + 1;
let a = n + 1; let b = n + 2; let c = n + 3; let d = n + 4;
let e = n + 5; let f = n + 6; let g = n + 7; let h = n + 8;
a
GX
for i in 1 2 3 4 5 6; do
  timeout -s KILL 40 "$G" --no-cache --no-netidx --debug="$D/$i.sock" "$D/p.gx" > /dev/null 2>&1 &
  while [ ! -S "$D/$i.sock" ]; do sleep 0.05; done
  timeout -s KILL 30 "$G" debug "$D/$i.sock" -c 'watch a' -c 'watch b' -c 'watch c' -c 'watch d' -c 'watch e' \
    -c 'watch f' -c 'watch g' -c 'watch h' -c 'break n == 200000' -c 'wait 25' -c 'print n' > "$D/out" 2>&1
  echo "run $i: exit $?: $(grep -v 'watch [0-9]*, cycle\|^watch' "$D/out" | cut -c1-90 | tail -1)"
  timeout -s KILL 10 "$G" debug "$D/$i.sock" -c info | head -1
  kill -KILL %1 2>/dev/null; wait 2>/dev/null
done
