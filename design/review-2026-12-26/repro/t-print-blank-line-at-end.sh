#!/bin/sh
# A file whose last item spans lines and ends in `;` is formatted with a blank
# line at its end.
# Command: sh t-print-blank-line-at-end.sh
# Expected: the text ends "};\n", as a one-line last item's does ("x;\n").
# Observed: it ends "};\n\n" (the last line cat -A prints is a lone `$`), and
#   fmt --check calls the same file without the blank line unformatted.
#   book/src/examples/tui/tabs_navigation.gx carries such a line.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d)
printf 'let f = |x| {\n    // twice\n    let y = x + x;\n    y\n};\n' > "$D/a.gx"
timeout -s KILL 30 "$G" fmt --stdout "$D/a.gx" | cat -A
timeout -s KILL 30 "$G" fmt --check "$D/a.gx"; echo "check of the file without it: exit=$?"
rm -r "$D"
