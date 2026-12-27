#!/bin/sh
# Title: a call refused over two types of one name says only `type mismatch T
#        does not contain T`: the solver's refusals never carry the note that
#        tells the two definitions apart
#
# Command: sh design/review-2026-12-26/repro/x-rerun-4-same-name-note.sh [GRAPHIX]
#
# Expected: `.. does not contain T: the two T are different definitions, at ..
#   and ..`, which TypeMismatch::render writes where `apart` is set, and which
#   a module's val against its implementation says.
# Observed (0ea245d8e): `type mismatch T does not contain T` and nothing more.
G=${1:-${GRAPHIX_BIN_DIR:-/home/eric/tmp/review-2026-12-26/bin}/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
while IFS= read -r p; do
    printf '%s\n' "$p" > "$D/p.gx"
    echo "$p"
    timeout -s KILL 30 "$G" --no-cache --check "$D/p.gx" 2>&1 | tail -1
done <<'EOS'
type T = i64; let f = |x: T| x; let g = { type T = string; |x: T| f(x) }; g("a")
type T = i64; let f = |x: Array<T>| x; let g = { type T = string; |x: Array<T>| f(x) }; g(["a"])
type T = Abstract<i64>; let f = |x: T| x; let g = { type T = Abstract<string>; |x: T| f(x) }; 0
EOS
