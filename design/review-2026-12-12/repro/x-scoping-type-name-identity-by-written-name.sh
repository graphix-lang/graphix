#!/bin/bash
# Two references to a type written with one name in one scope are taken for
# one type, whatever each resolved to. An interface writes `Number` (core's)
# and its implementation imports another `Number`: the check accepts the
# implementation, and a caller's i64 is handed to code compiled for a string.
#
# Command:
#   bash design/review-2026-12-12/repro/x-scoping-type-name-identity-by-written-name.sh
#   (GRAPHIX=/path/to/graphix to pick the binary)
#
# Expected: cases 1, 2 and 4 are refused at the check, as the module's own
#   `type Number = string` is ("a name is one type throughout a module") and
#   as the same lambda written one block deeper is ("the two Number are
#   different definitions"); case 3's `f(x)` is refused, `T does not
#   contain T`.
# Observed (debug build at 35c244f57):
#   case 1 (`use super::o::Number;` in m.gx): the check accepts; the run
#           aborts, "misaligned pointer dereference: address must be a
#           multiple of 0x8 but is 0x1" (the i64 1 read as a string).
#   case 2 (`use super::o::*;`): the same.
#   case 3 (REPL: `use a::T; let x: T = 7; use b::T; let f = |y: T| ..;
#           f(x)`): accepted; aborts the same way, address 0x7.
#   case 4 (a dynamic module's body against its sig): the load succeeds
#           (st=null), `m::g(1)` is a `string` holding 1, and the runtime
#           thread panics, "kernel param `v`: runtime I64(1) does not match
#           the compiled String slot" ("runtime did not respond").
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-12/bin/graphix}
D=$(mktemp -d)
cat > "$D/o.gxi" <<'GX'
type Number = string;
val nothing: i64;
GX
cat > "$D/o.gx" <<'GX'
let nothing = 0
GX
cat > "$D/m.gxi" <<'GX'
val g: fn(x: Number) -> string;
GX
cat > "$D/main.gx" <<'GX'
mod o;
mod m;
let r = m::g(1);
sys::exit(sys::time::after_idle(duration:200.ms, 0));
println("len=[str::len(r)]")
GX
run() {
    timeout -s KILL 30 "$G" --no-cache --check "$D/main.gx" > /dev/null 2>&1
    echo "check exit=$?"
    timeout -s KILL 30 "$G" --no-cache "$D/main.gx" 2>&1 | grep -v '^$' | head -3
}

echo "--- case 1: the implementation imports another Number"
cat > "$D/m.gx" <<'GX'
use super::o::Number;
let g = |x: Number| x
GX
run

echo "--- case 2: by a glob"
cat > "$D/m.gx" <<'GX'
use super::o::*;
let g = |x: Number| x
GX
run

echo "--- case 3: the REPL, a re-use between two annotations"
cat > "$D/a.gxi" <<'GX'
type T = i64;
val one: i64;
GX
echo 'let one = 1' > "$D/a.gx"
cat > "$D/b.gxi" <<'GX'
type T = string;
val one: string;
GX
echo 'let one = "one"' > "$D/b.gx"
GRAPHIX_MODPATH="$D" timeout -s KILL 30 "$G" --no-cache -n -i 2>&1 <<'GX' | grep -v '^$' | head -6
mod a;
mod b;
use a::T;
let x: T = 7;
use b::T;
let f = |y: T| str::len(y);
f(x)
GX

echo "--- case 4: a dynamic module's body against its sig"
cat > "$D/dyn.gx" <<'GX'
let st = mod m dynamic {
  sig { use core; val g: fn(x: Number) -> string };
  source "let st2 = mod inner dynamic { sig { type Number = string; val z: i64 }; source \"let z = 0\" }; use inner::Number; let g = |x: Number| x"
};
println("st=[st]");
let v = m::g(1);
println("v=[v]");
sys::exit(sys::time::after_idle(duration:500.ms, 0));
println("len=[str::len(v)]")
GX
timeout -s KILL 30 "$G" --no-cache "$D/dyn.gx" 2>&1 | grep -v '^$' | head -5
rm -rf "$D"
