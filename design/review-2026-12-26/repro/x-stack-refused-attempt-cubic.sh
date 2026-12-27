#!/bin/bash
# Fusion is cubic in the depth of a chain of calls whose last function cannot fuse: every level builds the
# kernels below it again, and Caches::note_entry / unnote_entry walk a kernel's whole callee tree each time.
# Run: bash x-stack-refused-attempt-cubic.sh [graphix binary]
# Expected: time about as `fuses` (the same chain, the last function pure) or as --no-fusion.
# Observed (0ea245d8e, debug build, ms, --expand): refused 200: ~530, 400: ~2200, 800: ~13300;
#   fuses 200: ~180, 400: ~220, 800: ~320; refused with --no-fusion ~200 at 800.
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -r "$D"' EXIT
ms() { local s=$(date +%s%N); timeout -s KILL 120 "$@" >/dev/null 2>&1; echo "exit=$? $(( ($(date +%s%N) - s) / 1000000 ))ms"; }
for n in 200 400 800; do
  python3 - "$n" "$D" <<'PY'
import sys
n, d = int(sys.argv[1]), sys.argv[2]
rest = "".join(f"let f{i} = |x: i64| f{i-1}(x) + 1;\n" for i in range(1, n)) + f"f{n-1}(1)\n"
open(f"{d}/refused.gx", "w").write("let f0 = |x: i64| uniq(x);\n" + rest)
open(f"{d}/fuses.gx", "w").write("let f0 = |x: i64| x + 1;\n" + rest)
PY
  for p in refused fuses; do echo "calls=$n $p $(ms "$G" --no-cache --expand "$D/$p.gx")"; done
  echo "calls=$n refused --no-fusion $(ms "$G" --no-cache --no-fusion --expand "$D/refused.gx")"
done
