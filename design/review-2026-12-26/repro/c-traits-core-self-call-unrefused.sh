#!/bin/bash
# Title: an Eq, Ord or Display method that calls its own trait's method on `self` passes the check
#   and recurses without end
# Command: bash design/review-2026-12-26/repro/c-traits-core-self-call-unrefused.sh   (GRAPHIX=<binary> to pick one)
# Expected: each is refused by --check like its operator spelling (the *_op controls: "dispatches back
#   to `Ord::cmp` and recurses forever; unwrap the payload with `a.0`").
# Observed: cmp_bare, eq_path, fmt_path and hash_pair pass --check; run (10 s each here), none prints a
#   value: they use CPU and memory until killed (cmp_bare and fmt_path reach the 6 GB cap in under a
#   minute and are OOM-killed). The *_op controls are refused; *_payload (the fix) prints.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
run() { # name, program
  printf '%s\n' "$2" > "$D/$1.gx"
  "$G" --no-cache --check "$D/$1.gx" >/dev/null 2>&1; c=$?
  o=$(timeout -s KILL 10 "$G" --no-cache "$D/$1.gx" 2>&1 | tail -1)
  printf '%-14s check=%s  %s\n' "$1" "$c" "${o:-(no output in 10 s)}"
}
W='type W = Abstract<i64>;'
run cmp_op      "$W impl Ord for W { let cmp = |a, b| select b < a { true => \`Less, false => \`Greater } }; W(1) < W(2)"
run cmp_bare    "$W impl Ord for W { let cmp = |a, b| cmp(b, a) }; W(1) < W(2)"
run cmp_payload "$W impl Ord for W { let cmp = |a, b| cmp(b.0, a.0) }; W(1) < W(2)"
run eq_op       "$W impl Eq for W { let eq = |a, b| b == a }; W(1) == W(2)"
run eq_path     "$W impl Eq for W { let eq = |a, b| Eq::eq(b, a) }; W(1) == W(2)"
run eq_payload  "$W impl Eq for W { let eq = |a, b| Eq::eq(b.0, a.0) }; W(1) == W(2)"
run fmt_op      "$W impl Display for W { let fmt = |w| \"[w]\" }; \"[W(1)]\""
run fmt_path    "$W impl Display for W { let fmt = |w| Display::fmt(w) }; \"[W(1)]\""
run fmt_payload "$W impl Display for W { let fmt = |w| Display::fmt(w.0) }; \"[W(1)]\""
E='let eq = |a, b| a.0 == b.0;'
run hash_pair    "$W impl Eq for W { $E let hash = |w| (w, 0) }; array::len(array::dedup([W(1), W(2)]))"
run hash_payload "$W impl Eq for W { $E let hash = |w| (w.0, 0) }; array::len(array::dedup([W(1), W(2)]))"
