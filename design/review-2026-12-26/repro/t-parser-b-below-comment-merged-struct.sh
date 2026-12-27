#!/bin/sh
# A comment below the last member of a union in a struct field parses, and the
# formatter refuses the file when that struct merges with another member of the
# union around it.
# Command: sh t-parser-b-below-comment-merged-struct.sh
# Expected: the comment is kept, or refused by the parser as the same comment is
#   in a union written directly inside a union.
# Observed: --check accepts it; fmt prints "formatter bug: the formatted text
#   lost or moved a comment or an attribute" and leaves the file unformatted.
#   The control, the same comment above the member, formats.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d)
printf 'type A = [{b: [`X, `Y\n// c\n]}, {b: `Z}];\n1\n' > "$D/a.gx"
printf 'type A = [{b: [`X,\n// c\n`Y]}, {b: `Z}];\n1\n' > "$D/control.gx"
for f in a control; do
  echo "== $f"
  timeout -s KILL 30 "$G" --no-cache --check "$D/$f.gx"; echo "check exit=$?"
  timeout -s KILL 30 "$G" fmt --stdout "$D/$f.gx"; echo "fmt exit=$?"
done
rm -r "$D"
