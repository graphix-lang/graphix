#!/bin/sh
# A comment between `use` and a top-level group of paths parses, and the
# formatter refuses the file.
# Command: sh t-parser-b-use-comment-above-group.sh
# Expected: the program is formatted with its comment kept (or the parser
#   refuses the comment where it stands, naming a place for it).
# Observed: --check accepts it; fmt prints "formatter bug: the formatted text
#   lost or moved a comment or an attribute" and leaves the file unformatted.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d)
printf 'use\n// both\n{array::map, str::join};\n1\n' > "$D/a.gx"
timeout -s KILL 30 "$G" --no-cache --check "$D/a.gx"; echo "check exit=$?"
timeout -s KILL 30 "$G" fmt --stdout "$D/a.gx"; echo "fmt exit=$?"
rm -r "$D"
