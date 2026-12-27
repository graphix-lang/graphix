#!/bin/bash
# Title: the book and the skill say `let j = s.g` stays generic across statements; the check settles it to `_`
# Command: bash design/review-2026-12-26/repro/x-repl-field-function-not-generic.sh   (GRAPHIX=<binary> to pick one)
# Expected (book/src/shell.md, ide/skills/graphix-lang/SKILL.md): j(1), j(1.5) and app(j) all pass.
# Observed: j is fn(x: _) -> _ and all three are refused ("it holds the type of `s` .. settled when
#   its input ended"). A read of a generic name (`let k = id`) does stay generic: k(1) and app(k) pass.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
export XDG_CACHE_HOME=$(mktemp -d); trap 'rm -rf "$XDG_CACHE_HOME"' EXIT
session() {
  { sleep 2; while IFS= read -r l; do echo ">> $l" >&2; printf '%s\n' "$l"; sleep 0.5; done; } \
    | timeout -s KILL 60 "$G" --no-netidx --no-init 2>&1
}
session 2>&1 <<'S'
let s = {g: |x| x + x}
let j = s.g
j
j(1)
j(1.5)
let app = |f: fn(x: i64) -> i64| f(1)
app(j)
let id = |x| x
let k = id
k(1)
app(k)
S
