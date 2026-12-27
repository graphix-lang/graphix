#!/usr/bin/env bash
# The debugger quotes a cached program's code as the compiler prints it, not
# as its file holds it, and quotes the rest of the line for a lowered `let`.
#
# Command:  GRAPHIX=<path to graphix> bash t-image-debug-text.sh
#
# Expected: the same quoted source on a cached run as with --no-cache:
#             let h = 0xff
#             let k = 0xff
#             let clock = sys::time::timer(duration:0.05s, 2)
# Observed on the cached run:
#             let h = 255
#             let k = 0xff; log <- array::push(log, k); k
#             let clock = sys::time::timer(duration:50.ms, 2)
set -u
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d "${TMPDIR:-/tmp}/t-image-text.XXXXXX")
trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D/xdg
cat > "$D/w.gx" <<'GX'
let clock = sys::time::timer(duration:0.05s, 2);
let mut log = [];
let o = on clock {
  let k = 0xff; log <- array::push(log, k); k
};
let h = 0xff;
(o, h)
GX
timeout -s KILL 60 "$G" --warm "$D/w.gx"
for v in "" --no-cache; do
  echo "== ${v:-cached}"
  timeout -s KILL 60 "$G" $v debug --run "$D/w.gx" -c 'why h' -c 'why k' | grep 'let '
done
