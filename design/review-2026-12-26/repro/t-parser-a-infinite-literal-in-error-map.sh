#!/bin/sh
# An out of range float literal inside a map in an `error:` literal parses to
# an infinity, where the same literal alone or in an array is refused.
# Command: sh t-parser-a-infinite-literal-in-error-map.sh
# Expected: both refused at the literal, "a float literal out of its type's
#   range" (pin an_infinite_float_literal_is_refused_wherever_it_sits).
# Observed: `array` is; `map` parses, and fmt then says "formatter bug: the
#   formatted text does not parse" at a printed `f64:inf`.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d)
printf 'error:[1e999]\n' > "$D/array.gx"
printf 'error:{1 => 1e999}\n' > "$D/map.gx"
for f in array map; do
  echo "== $f"
  timeout -s KILL 30 "$G" fmt --stdout "$D/$f.gx"
  echo "exit=$?"
done
rm -r "$D"
