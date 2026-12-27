#!/bin/bash
# In a REPL, an `impl Ord` for a type an earlier input declared is accepted
# while maps keyed by the type exist: their stored order is the old one, and
# keys they hold are no longer found
# run: GRAPHIX=/path/to/graphix XDG_CACHE_HOME=$(mktemp -d) bash x-traits-abstract-ord-after-map.sh
# expected: `m{K("D")}` is 4 before and after the impl, or the impl is refused
# observed: 4 before; after the impl, m{K("D")} is
# error:`MapKeyError("map key K(\"D\") not found") while m still prints the key
( cat <<'G'
type K = Abstract<string>
let m = {K("b") => 1, K("a") => 2, K("C") => 3, K("D") => 4, K("e") => 5}
m{K("D")}
impl Ord for K { let cmp = |a, b| Ord::cmp(str::to_lower(a.0), str::to_lower(b.0)) }
m
m{K("D")}
sys::exit(0)
G
) | timeout -s KILL 60 "${GRAPHIX:-graphix}" --no-cache
