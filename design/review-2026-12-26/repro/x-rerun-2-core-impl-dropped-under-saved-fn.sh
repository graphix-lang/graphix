#!/usr/bin/env bash
# A function saved from a block whose `impl Eq` (or Ord, or Display) is dropped
# with the block goes on running with the impl gone: `==` and printing fall back
# to the representation. A user trait's impl in the same place is kept for it.
# (t-env-a-04, at the core traits.)
#
# run:      bash x-rerun-2-core-impl-dropped-under-saved-fn.sh
#           (BIN=<dir of the graphix binary> to use another build)
# expected: Eq true true true, Display C-1 C-3 C-5, control true true true
# observed: Eq true false false, Display C-1 C(3) C(5), control true true true
#           (the same with --no-fusion)
BIN=${BIN:-/home/eric/tmp/review-2026-12-26/bin}
run() {
  timeout -s KILL 30 "$BIN/graphix" -n -i --no-cache "$@" 2>&1 \
    | grep -v -E 'Welcome|Press|^-:|^$' | tr '\n' ' '
  echo
}
for f in "" --no-fusion; do
echo "--- Eq $f"
run $f <<'GX'
let mut saved: fn(x: i64) -> bool = never()
{ type C = Abstract<i64>; impl Eq for C { let eq = |a, b| a.0 % 2 == b.0 % 2; let hash = |a| 0 }; let same = |x: i64| C(x) == C(x + 2); saved <- same; same(1) }
saved(3)
saved(5)
GX
echo "--- Display $f"
run $f <<'GX'
let mut saved: fn(x: i64) -> string = never()
{ type C = Abstract<i64>; impl Display for C { let fmt = |c| "C-[c.0]" }; let show = |x: i64| "[C(x)]"; saved <- show; show(1) }
saved(3)
saved(5)
GX
echo "--- control: a user trait $f"
run $f <<'GX'
let mut saved: fn(x: i64) -> bool = never()
{ trait Same { val same: fn(self, y: self) -> bool }; type C = Abstract<i64>; impl Same for C { let same = |a, b| a.0 % 2 == b.0 % 2 }; let same = |x: i64| Same::same(C(x), C(x + 2)); saved <- same; same(1) }
saved(3)
saved(5)
GX
done
