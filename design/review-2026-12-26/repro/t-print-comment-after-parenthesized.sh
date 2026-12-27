#!/bin/sh
# A comment after the lone expression in grouping parentheses parses, and the
# formatter refuses the whole file.
# Command: sh t-print-comment-after-parenthesized.sh
# Expected: each program formats with its comment kept (the same comment after
#   the last element of a tuple, an argument list or a block does: `tuple`).
# Observed: --check accepts all; fmt prints "formatter bug: the formatted text
#   lost or moved a comment or an attribute", exit 1, for every one but `tuple`.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d)
printf 'let ok = (\n    1 == 1\n    && 2 == 2 // both\n);\nok\n' > "$D/eol.gx"
printf 'let ok = (\n    1 == 1\n    // below\n);\nok\n' > "$D/below.gx"
printf 'let s = {f: 1};\nlet f = (\n    s // the source\n).f;\nf\n' > "$D/postfix.gx"
printf 'let t = (\n    1,\n    2 // two\n);\nt\n' > "$D/tuple.gx"
for f in eol below postfix tuple; do
  echo "== $f"
  timeout -s KILL 30 "$G" --no-cache --check "$D/$f.gx"; echo "check exit=$?"
  timeout -s KILL 30 "$G" fmt --stdout "$D/$f.gx"; echo "fmt exit=$?"
done
rm -r "$D"
