#!/bin/bash
# A `use` whose first segment the same list brings in from a module it declares installs through the
# outer package of that name.
# Command: bash design/review-2026-12-26/repro/x-scoping-use-prefix-takes-package.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: every program prints "ui::list::len": `use ui::list` names the program's module, so
#   `list::..` below it does.
# Observed at 0ea245d8e: the first two print 2 (the `list` package's `len`), with the warning "unused
#   import `list`" on the first; the third is refused, "`len` is ambiguous: both `/list` and
#   `/ui/list` provide it". The two controls, which say the same thing, print "ui::list::len".
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
mkdir "$D/ui"; echo 'mod list;' > "$D/ui/mod.gx"
echo 'let len = |x| "ui::list::len"' > "$D/ui/list.gx"
run() { echo "== $1"; printf '%s\n' "$2" > "$D/main.gx"
  timeout -s KILL 5 "$G" --no-cache "$D/main.gx" 2>&1 | grep -v '^ *$' | tail -3; }
run 'import, then a path through it' 'mod ui; use ui::list; use list::len; len([<1, 2>])'
run 'glob, then a path through it'   'mod ui; use ui::*; use list::len; len([<1, 2>])'
run 'import, then a glob through it' 'mod ui; use ui::list; use list::*; len([<1, 2>])'
run 'control: no second use'         'mod ui; use ui::list; list::len([<1, 2>])'
run 'control: the path in full'      'mod ui; use ui::{list, list::len}; len([<1, 2>])'
