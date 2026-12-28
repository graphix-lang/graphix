#!/bin/bash
# A lambda in an `on` or `seq` block reads another binding than the same lambda outside it, when the path of a glob
# `use` in it goes through a name that another `use` of its list brings.
# Command: GRAPHIX=<graphix> bash fix27-f-02-on-seq-lambda-use-path.sh
# Expected: the three forms of each case print inner.
# Observed on 1c39084dd and b30e3195f, in both engines: both print inner, outer, outer.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT; mkdir "$D/a" "$D/c"
echo 'mod a; let w = 1' > "$D/a.gx"; echo 'let v = "inner"' > "$D/a/a.gx"
echo 'mod b; let w = 3' > "$D/c.gx"; echo 'let v = "inner"' > "$D/c/b.gx"; echo 'let z = 4' > "$D/b.gx"
X='sys::exit(sys::time::after_idle(duration:200.ms, 0))'
run() { echo "== $1"; echo "mod a; mod b; mod c; let v = \"outer\"; let plain = array::map([1], |q| $2);
let on_ = { let f = |p| on p { array::map([p], |q| $2) }; f(1) };
let seq_ = seq 1 { array::map([1], |q| $2) }; println(\"plain [plain]\"); println(\"on [on_]\"); println(\"seq [seq_]\"); $X" > "$D/main.gx"
  "$G" --no-cache "$D/main.gx" 2>&1 | grep '^plain\|^on\|^seq\|rror'; }
run '1 a glob through an import that renames its own first segment' '{ use a::a; use a::*; v }'
run '2 a glob through a module another glob brings' '{ use c::*; use b::*; v }'
