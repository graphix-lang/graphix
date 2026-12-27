#!/bin/sh
# `why` cannot see past a module's interface: a `val`'s binding is bound by no node
#
#   sh x-node-contract-why-stops-at-interface.sh <graphix binary>
#
# `bare` and `faced` have the same source; `faced` has an interface, faced.gxi.
# expected: `why b` and `why f` both end at `raw`, which `never()` never gives a value,
#   as design/debugger.md 6 says ("walk what it reads back to where the blank starts").
# observed: `why b` does. `why f` stops at the interface's `v: i64 has no value`,
#   "nothing in the program's nodes binds it", though the module's `let v` does.
#   `why faced::v`, the same binding asked about directly, says nothing more.
G=$1
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME="$D/cache"
SRC='let raw: i64 = never(); let v = raw + 1'
echo "$SRC" > "$D/bare.gx"
echo "$SRC" > "$D/faced.gx"
echo 'val v: i64;' > "$D/faced.gxi"
cat > "$D/main.gx" <<'P'
mod bare;
mod faced;
let b = bare::v * 2;
let f = faced::v * 2;
null
P
timeout -s KILL 30 "$G" --no-cache --no-fusion debug --run "$D/main.gx" -c 'why b' -c 'why f' -c 'why faced::v'
