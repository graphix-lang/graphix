#!/bin/bash
# An interface's `use sub::*` whose `sub` another of its globs brings is refused, though a block takes the same two lines.
# Command: GRAPHIX=<graphix> bash fix27-f-01-interface-glob-through-glob.sh
# Expected: both print 1. Observed on 1c39084dd and b30e3195f: 1 prints 1; 2 is refused, "use: no module `sub` in scope".
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT; mkdir "$D/m"
echo 'mod sub; type W = i64' > "$D/m.gx"; echo 'type V = i64' > "$D/m/sub.gx"
printf 'use super::m::*;\nuse sub::*;\nval f: fn(p: V) -> V\n' > "$D/i.gxi"; echo 'let f = |p: V| -> V p' > "$D/i.gx"
X='sys::exit(sys::time::after_idle(duration:100.ms, 0))'
echo "mod m; let r = { use m::*; use sub::*; let x: V = 1; x }; println(r); $X" > "$D/block.gx"
echo "mod m; mod i; println(i::f(1)); $X" > "$D/interface.gx"
for p in block interface; do echo "== $p"; "$G" --no-cache "$D/$p.gx" 2>&1 | tail -1; done
