#!/bin/bash
# In an interface, a type a glob of the module's own `mod` brings is read as the prelude's of that name.
# Command: GRAPHIX=<graphix> bash fix27-f-03-interface-type-through-own-glob.sh
# Expected: `glob` prints {opt: 3} as `import` does, and `null` is refused. Observed on 1c39084dd: `import` prints
# {opt: 3}; `glob` is refused, "type mismatch Option<i64> does not contain { opt: i64 }"; `null` prints null.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT; mkdir -p "$D/s/ui"
echo "type Option<'a> = {opt: 'a}" > "$D/s/ui/mod.gx"
echo 'mod s; println(s::r); sys::exit(sys::time::after_idle(duration:100.ms, 0))' > "$D/main.gx"
run() { echo "== $1"; printf 'mod ui;\nuse %s;\nval r: Option<i64>;\n' "$2" > "$D/s/mod.gxi"; echo "let r = $3" > "$D/s/mod.gx"
  timeout -s KILL 20 "$G" --no-cache "$D/main.gx" 2>&1 | tail -1; }
run import 'ui::Option' '{opt: 3}'
run glob 'ui::*' '{opt: 3}'
run null 'ui::*' 'null'
