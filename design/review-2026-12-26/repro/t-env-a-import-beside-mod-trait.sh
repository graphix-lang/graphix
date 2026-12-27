#!/bin/bash
# An import of a name the same list declares as a `mod` or a `trait` is not refused: one name then
# means two things in one list.
# Command: bash design/review-2026-12-26/repro/t-env-a-import-beside-mod-trait.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: 1-3 refused at the `use`, as the control (a type and an import) is: "already defined in
#   this scope; use `as` to rename".
# Observed at 0ea245d8e: 1 ("tr 1", "own 1"): `Show::show` is the import's above the trait and the
#   file's own below it; 2 and 3 read the file's own module, whichever comes first, and the import
#   does nothing ("unused import `foo`").
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT; mkdir "$D/bar"
echo 'trait Show { val show: fn(self) -> string }; impl Show for i64 { let show = |x| "tr [x]" }; type T = i64' > "$D/tr.gx"
echo 'let x = "own foo"' > "$D/foo.gx"; echo 'mod foo' > "$D/bar/mod.gx"; echo 'let x = "bar::foo"' > "$D/bar/foo.gx"
run() { echo "== $1"; echo "$2" > "$D/main.gx"
  timeout -s KILL 5 "$G" --no-cache "$D/main.gx" 2>&1 | grep -v '^ *$' | tail -1; }
run '1 a trait' 'mod tr; let f = |x: i64| -> string Show::show(x); use tr::Show; trait Show { val show: fn(self) -> string }; impl Show for i64 { let show = |x| "own [x]" }; (f(1), Show::show(1))'
run '2 a module below' 'mod bar; use bar::foo; mod foo; foo::x'
run '3 a module above' 'mod bar; mod foo; use bar::foo; foo::x'
run 'control: a type' 'mod tr; use tr::T; type T = string; let t: T = "s"; t'
