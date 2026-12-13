#!/bin/bash
# A `seq` lowers to calls written `core::filter`, `core::once`, `core::uniq`
# (`core::queue` for a `seqq`), resolved from the seq's own scope: a module the
# program names `core`, or an import under that name, captures them.
#
# Command:
#   bash design/review-2026-12-12/repro/x-scoping-seq-lowering-captured-by-core.sh
#   (GRAPHIX=/path/to/graphix to pick the binary)
#
# Expected: all three programs print r=3: a `seq` is syntax, and what a
#   program names `core` has no say in it.
# Observed (debug build at 35c244f57):
#   case 1 (module m declares `mod core;`): refused,
#           "core::filter not defined", at the seq.
#   case 2 (m::core happens to define filter, once and uniq): checks, runs,
#           and the seq calls them: with a `filter` that returns nothing the
#           seq never yields, and nothing is printed.
#   case 3 (`use str as core;` in the block): refused as case 1.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-12/bin/graphix}
D=$(mktemp -d)
mkdir -p "$D/m"
cat > "$D/m/mod.gxi" <<'GX'
mod core;
val run: fn(t: i64) -> i64;
GX
cat > "$D/m/mod.gx" <<'GX'
let run = |t: i64| seq t { let a = t + 1; let b = a + 1; b }
GX
cat > "$D/main.gx" <<'GX'
mod m;
let r = m::run(1);
sys::exit(sys::time::after_idle(duration:300.ms, 0));
println("r=[r]")
GX

echo "--- case 1: a submodule named core"
cat > "$D/m/core.gxi" <<'GX'
val inc: fn(x: i64) -> i64;
GX
cat > "$D/m/core.gx" <<'GX'
let inc = |x| x + 1
GX
timeout -s KILL 30 "$G" --no-cache "$D/main.gx" 2>&1 | tail -3

echo "--- case 2: m::core defines the helpers' names"
cat > "$D/m/core.gxi" <<'GX'
val filter: fn(v: 'a, f: fn(v: 'a) -> bool) -> 'a;
val once: fn(v: 'a) -> 'a;
val uniq: fn(v: 'a) -> 'a;
GX
cat > "$D/m/core.gx" <<'GX'
let filter = |v, f| never();
let once = |v| v;
let uniq = |v| v
GX
timeout -s KILL 30 "$G" --no-cache "$D/main.gx" 2>&1 | tail -3
echo "(exit=${PIPESTATUS[0]}; nothing printed above: the seq never ran)"

echo "--- case 3: an import named core"
cat > "$D/block.gx" <<'GX'
let r = {
  use str as core;
  let t = 1;
  seq t { let a = t + 1; a + 1 }
};
sys::exit(sys::time::after_idle(duration:300.ms, 0));
println("r=[r]")
GX
timeout -s KILL 30 "$G" --no-cache "$D/block.gx" 2>&1 | tail -3
rm -rf "$D"
