#!/usr/bin/env bash
# The debugger's `info` reports 0 fused blocks for a program restored from its
# image, and counts blocks that are gone.
#
# Command:  GRAPHIX=<path to graphix> bash t-image-info-fused-count.sh
#
# Expected: `info` counts the fused blocks the program holds: 1 for this
#           program, on the first run and on every later (cached) one, and 1
#           again once the three evals are replaced.
# Observed: cached run: 0, then 3 after the evals; --no-cache: 1, then 4.
set -u
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d "${TMPDIR:-/tmp}/t-image-info.XXXXXX")
trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D/xdg
cat > "$D/a.gx" <<'GX'
let f = |x: i64, y: i64| x * y + 3;
let a = array::map([1, 2, 3], |x| f(x, 2));
a
GX
timeout -s KILL 60 "$G" --warm "$D/a.gx"
for v in "" --no-cache; do
  echo "== ${v:-cached}"
  timeout -s KILL 60 "$G" $v debug --run "$D/a.gx" \
    -c info \
    -c 'array::map([1,2],|x| x * 2 + 1)' \
    -c 'array::map([1,2],|x| x * 3 + 1)' \
    -c 'array::map([1,2],|x| x * 4 + 1)' \
    -c '1' \
    -c info | grep 'fused blocks'
done
