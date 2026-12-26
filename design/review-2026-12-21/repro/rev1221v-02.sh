#!/bin/bash
# rev1221v-02: shapes `reads_param_type` still misses. Each line checks; the
# let-extract mutant of each is refused by language rule ("the type of the
# operand of ? or $ is not known here"), and typemorph reports a TYPEFLIP.
# usage: rev1221v-02.sh path/to/graphix-fuzz
d=$(mktemp -d); i=0
while IFS= read -r p; do
    i=$((i + 1)); echo "$p" > "$d/$i.gx"
    echo "$i: $("$1" typemorph "$d/$i.gx" 2>&1 | grep -E '^TYPEFLIP|no flips' | cut -d' ' -f1,3-)"
done <<'PROGRAMS'
{ let a = ["a"]; array::map(a, |s| |x| { let g = |q: i64| x; g(0)$ }) }
{ let a = ["a"]; array::map(a, |s| |x| { let t = (x, 1); t.0$ }) }
{ let a = ["a"]; array::map(a, |s| |x| { let t = {v: x}; t.v$ }) }
{ let a = ["a"]; array::map(a, |s| |x| { let t = [x]; t[0]$$ }) }
{ let a = ["a"]; array::map(a, |s| |x| { let g = |q: i64| (q, x); g(0).1$ }) }
PROGRAMS
rm -r "$d"
