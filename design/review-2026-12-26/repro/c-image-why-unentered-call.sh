#!/usr/bin/env bash
# `why` over a binding inside a call the program has not reached yet says that
# nothing binds it, when the program was started from its session image.
#
# Command:  GRAPHIX=<path to graphix> bash c-image-why-unentered-call.sh
#
# Expected: the same answer on a cached run as with --no-cache: total reads
#           size, size reads path, path is the argument `k ~ "ab"`, and k has no
#           value because the select holds arm 1 (`List).
# Observed on the cached run (every start after the first):
#             total: i64 has no value    #r.. w.gx:6:7, never written
#               nothing in the program's nodes binds it
set -u
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d "${TMPDIR:-/tmp}/c-image-why.XXXXXX")
trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME=$D/xdg
cat > "$D/w.gx" <<'GX'
let mut mode: [`List, `Edit] = `List;
let load = |path: string| {
  let mut tries = 0;
  tries <- path ~ tries + 1;
  let size = str::len(path);
  let total = size + 1;
  total + tries
};
let view = select mode { `List => 0, k@ `Edit => load(k ~ "ab") };
view
GX
timeout -s KILL 60 "$G" --warm "$D/w.gx"
for v in --no-cache ""; do
  echo "== ${v:-cached}"
  timeout -s KILL 60 "$G" $v debug --run "$D/w.gx" -c 'why total' | grep -v '^\[out\]'
done
