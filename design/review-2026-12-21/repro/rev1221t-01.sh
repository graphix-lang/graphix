#!/bin/bash
# rev1221t-01.sh GRAPHIX: check time of arithmetic over an alias nested 200, 400 and 800 deep
# (`Type::union_parts`), and of a JSON read into one (`Type::may_be_error_past`).
for n in 200 400 800; do
    for e in "41; x + 1" 'json::read("41")$; x'; do
        f=$(mktemp --suffix=.gx)
        printf "type W<'a> = 'a; let x: %s = %s\n" "$(python3 -c "print('W<'*$n + 'i64' + '>'*$n)")" "$e" > "$f"
        echo "$n levels, $e"
        ( time "$1" --no-cache --check "$f" ) 2>&1 | grep -E 'real|rror'
        rm "$f"
    done
done
