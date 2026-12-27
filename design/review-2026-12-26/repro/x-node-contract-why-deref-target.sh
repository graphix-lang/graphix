#!/bin/sh
# `why` over `*r` says every value is there when what the reference names has none
#
#   sh x-node-contract-why-deref-target.sh <graphix binary>
#
# expected: `why d` names `nv`, which `never()` never gives a value, as `why n`, the same
#   read made directly, does.
# observed: `why d` shows `r` with a value (the reference) and ends "everything it reads
#   has a value: the nothing starts in this expression".
G=$1
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
export XDG_CACHE_HOME="$D/cache"
cat > "$D/main.gx" <<'P'
let mut nv: i64 = never();
let r = &nv;
let n = nv + 1;
let d = *r + 1;
null
P
timeout -s KILL 30 "$G" --no-cache --no-fusion debug --run "$D/main.gx" -c 'why n' -c 'why d'
