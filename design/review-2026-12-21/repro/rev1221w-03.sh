#!/bin/bash
# rev1221w-03: shapes the let-extract walk still misses, the parameter reaching the
# binding by a write. Each line checks; its let-extract mutant is refused by rule
# ("the type of the operand of ? or $ is not known here") and reported as a flip.
# usage: rev1221w-03.sh path/to/graphix-fuzz
d=$(mktemp -d); i=0
while IFS= read -r p; do
    i=$((i + 1)); echo "$p" > "$d/$i.gx"
    echo "$i: $("$1" typemorph "$d/$i.gx" 2>&1 | grep -E '^TYPEFLIP|no flips')"
done <<'PROGRAMS'
{ let a = ["a"]; array::map(a, |s| |x| { let mut st = never(); st <- x; st$ }) }
{ let a = ["a"]; array::map(a, |s| |x| { let mut st = never(); st <- (x, 1); st.0$ }) }
PROGRAMS
rm -r "$d"
