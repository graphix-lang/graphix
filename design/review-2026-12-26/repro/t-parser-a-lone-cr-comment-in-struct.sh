#!/bin/sh
# In a file whose lines end in a lone "\r", a comment after the first
# shorthand field of a struct makes the parser refuse the struct: struct_head
# reads the comment to the next "\n", not to the end of its line.
# Command: sh t-parser-a-lone-cr-comment-in-struct.sh
# Expected: all four programs check; "\r", "\n" and "\r\n" each end a line
#   (pin a_lone_carriage_return_ends_a_line), and `above` shows that a comment
#   elsewhere in the same struct is read to its "\r".
# Observed: `lf`, `crlf` and `above` check; `cr` is refused at 2:13,
#   "Unexpected `/`, Expected `}`".
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d)
printf 'let x = 1;\nlet s = { x // c\n};\ns.x' > "$D/lf.gx"
printf 'let x = 1;\r\nlet s = { x // c\r\n};\r\ns.x' > "$D/crlf.gx"
printf 'let x = 1;\rlet s = {\r// c\rx };\rs.x' > "$D/above.gx"
printf 'let x = 1;\rlet s = { x // c\r};\rs.x' > "$D/cr.gx"
for f in lf crlf above cr; do
  echo "== $f"
  timeout -s KILL 30 "$G" --no-cache --check "$D/$f.gx"
  echo "exit=$?"
done
rm -r "$D"
