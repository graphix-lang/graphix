#!/bin/bash
# Title: an `impl Ord` that arrives (or changes) after a map was built makes the map lose its keys
# Command: bash design/review-2026-12-26/repro/x-repl-later-ord-breaks-map.sh   (GRAPHIX=<binary> to pick one)
# Expected: a key the map shows is found in it, before and after the impl, and the map equals the
#   same literal written again; or the late impl is refused.
# Observed: part 1 (a later REPL input): m{W(1)} is "one" before the impl; after it the lookups of
#   all three keys are MapKeyError and `m == {the same literal}` is false. Part 2 (a dynamic
#   module's reload reverses `cmp`): om{o::K(1)} is 1, then MapKeyError, while om still prints it.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
export XDG_CACHE_HOME=$(mktemp -d); trap 'rm -rf "$XDG_CACHE_HOME"' EXIT
session() {
  { sleep 2; while IFS= read -r l; do echo ">> $l" >&2; printf '%s\n' "$l"; sleep 0.6; done; } \
    | timeout -s KILL 60 "$G" --no-netidx --no-init 2>&1
}
echo "== part 1: the impl comes in a later input"
session 2>&1 <<'S'
type W = Abstract<i64>
let m = {W(1) => "one", W(2) => "two", W(3) => "three"}
m{W(1)}
impl Ord for W { let cmp = |x, y| select y.0 - x.0 { d if d < 0 => `Less, d if d > 0 => `Greater, _ => `Equal } }
m
m{W(1)}
m{W(2)}
m{W(3)}
m == {W(1) => "one", W(2) => "two", W(3) => "three"}
S
echo "== part 2: a dynamic module's reload changes the order"
session 2>&1 <<'S'
let mut src = "let v = 1; impl Ord for K { let cmp = |a, b| select a.0 - b.0 { d if d < 0 => `Less, d if d > 0 => `Greater, _ => `Equal } }"
let st = mod o dynamic { sig { use core::*; type K = Abstract<i64>; impl Ord for K; val v: i64 }; source src }
let om = {o::K(1) => 1, o::K(2) => 2, o::K(3) => 3, o::K(4) => 4}
om{o::K(1)}
src <- "let v = 2; impl Ord for K { let cmp = |a, b| select b.0 - a.0 { d if d < 0 => `Less, d if d > 0 => `Greater, _ => `Equal } }"
o::v
om
om{o::K(1)}
S
