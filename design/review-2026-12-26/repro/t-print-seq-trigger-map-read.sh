#!/bin/sh
# A seq, on or fresh trigger that reads a field, an index or a call off a
# parenthesized map access is refused by the formatter: the printer puts the
# whole trigger in parentheses instead of the map access.
# Command: sh t-print-seq-trigger-map-read.sh
# Expected: each program formats, its trigger as written.
# Observed: --check accepts all; fmt prints "formatter bug: the formatted text
#   says something else", exit 1, for all but `control`.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d)
M='let m = {"k" => {f: 1}};'
printf '%s\nlet r = seq (m{"k"}$).f { m; 2 };\nr\n' "$M" > "$D/seq.gx"
printf '%s\nlet r = on let v = (m{"k"}$).f { v + 1 };\nr\n' "$M" > "$D/on.gx"
printf '%s\nlet r = seq 1 ~ (m{"k"}$).f { m; 2 };\nr\n' "$M" > "$D/sample.gx"
printf 'let a = 1;\nlet r = seq a ~ &|x: i64| x { 1; 2 };\nr\n' > "$D/lambda.gx"
printf '%s\nlet r = seq (m{"k"}$.f) { m; 2 };\nr\n' "$M" > "$D/control.gx"
for f in seq on sample lambda control; do
  echo "== $f"
  timeout -s KILL 30 "$G" --no-cache --check "$D/$f.gx"; echo "check exit=$?"
  timeout -s KILL 30 "$G" fmt --stdout "$D/$f.gx"; echo "fmt exit=$?"
done
rm -r "$D"
