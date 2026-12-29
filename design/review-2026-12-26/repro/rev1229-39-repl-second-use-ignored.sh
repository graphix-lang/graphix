#!/bin/sh
# In the REPL a lambda inside an on/seqq block whose list imports one name twice
# reads the FIRST import; the same lambda outside the block reads the second.
# command: GRAPHIX=/path/to/gx sh repl-second-use-ignored-in-on.sh
# expected: 50 on all three lines (the REPL compiles with ReplaceImports: a later
#   `use` of a name replaces the earlier one)
# head 4429f6c87: 50, 1, 1
# base ee2c0d2c3: 50, 50, 50
D=$(mktemp -d "$(dirname "$0")/replXXXXXX"); trap 'rm -rf "$D"' EXIT
echo 'let x = 1; let v = 11' > "$D/a.gx"
echo 'let x = 50; let v = 60' > "$D/b.gx"
cat > "$D/in" <<'I'
mod a
mod b
{ let f = |q| { use a::x; use b::x; x }; f(0) }
on 1 { let f = |q| { use a::x; use b::x; x }; f(0) }
let s = seqq 1 { let f = |q| { use a::x; use b::x; x }; f(0) }
s
I
GRAPHIX_MODPATH="$D" "$GRAPHIX" --no-cache --no-init --no-netidx < "$D/in" 2>&1 | grep -v '^$'
