#!/bin/bash
# A name a `use` of the list imports, read above the point where the import
# can be resolved, silently means what an outer scope or the prelude gives
# the name; below that point it means the import. No refusal, no warning.
#
# Command:
#   bash design/review-2026-12-12/repro/x-scoping-use-not-in-force-above.sh
#   (GRAPHIX=/path/to/graphix to pick the binary)
#
# Expected: a list's `use` is in force throughout it, so each pair below is
#   one meaning twice, or the first reader is refused as a type read above
#   its module is ("declare the module before the name's first use").
# Observed (debug build at 35c244f57), each program accepted by --check:
#   case 1: (1, 99)            `count` is core's above `use Show::count`
#   case 2: ("num", "other")   `Number as n` is core's Number above
#                              `use m::sub::Number`, m::sub's (a string) below
#   case 3: a=1 b=c::count     `count` is core's above `mod c;`, c's below
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-12/bin/graphix}
D=$(mktemp -d)
run() { timeout -s KILL 30 "$G" --no-cache "$1" 2>&1 | grep -v '^null$' | head -4; }

echo "--- case 1: a use through a trait the list declares"
cat > "$D/trait.gx" <<'GX'
trait Show { val count: fn(self) -> i64 };
impl Show for i64 { let count = |s| 99 };
let a = count(1);
use Show::count;
let b = count(1);
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(a, b)
GX
run "$D/trait.gx"

echo "--- case 2: a use through a submodule of a module the list declares"
mkdir -p "$D/m"
cat > "$D/m/mod.gxi" <<'GX'
mod sub;
val dummy: i64;
GX
echo 'let dummy = 1' > "$D/m/mod.gx"
cat > "$D/m/sub.gxi" <<'GX'
type Number = string;
val mk: fn(x: Number) -> Number;
GX
echo 'let mk = |x| x' > "$D/m/sub.gx"
cat > "$D/nested.gx" <<'GX'
mod m;
let x: [i64, string] = 1;
let t = select x { Number as n => "num", _ => "other" };
use m::sub::Number;
let u = select x { Number as n => "num", _ => "other" };
sys::exit(sys::time::after_idle(duration:100.ms, 0));
(t, u)
GX
run "$D/nested.gx"

echo "--- case 3: a value imported from a module declared below its reader"
cat > "$D/c.gxi" <<'GX'
val count: fn(x: i64) -> string;
GX
echo 'let count = |x| "c::count"' > "$D/c.gx"
cat > "$D/below.gx" <<'GX'
let a = count(1);
mod c;
use c::count;
let b = count(1);
sys::exit(sys::time::after_idle(duration:100.ms, 0));
println("a=[a] b=[b]")
GX
run "$D/below.gx"
rm -rf "$D"
