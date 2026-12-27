#!/bin/bash
# Title: two packages that each implement Collection for their own union type of one shape cannot be
#   loaded together, and neither can a program with the type beside one of them
# Command: bash design/review-2026-12-26/repro/c-traits-ctor-impl-strangers-conflict.sh   (GRAPHIX=<binary> to pick one)
# Expected: design/traits.md section 4: "a conflict can only ever be between two impls in one package:
#   the author's own bug, never a load-time surprise between strangers".
# Observed: packages a and b each load alone (rc 0); together, and with a program that declares its
#   own `Opt`, they are refused: "conflicting implementation: Collection is already implemented for
#   Opt<'_>". `Abstract<..>` in both (the last case) loads.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
mkdir -p $D/a $D/b $D/c $D/d
OPT='type Opt<'"'a"'> = [`Some('"'a"'), `None];
impl Collection for Opt<'"'_"'> {
  let fold = |o, init, f| select o { `Some(x) => f(init, x), `None => init };
  let filter_map = |o, f| select o { `Some(x) => select f(x) { null as _ => `None, `Keep(y) => `Some(y) }, `None => `None };
  let flat_map = |o, f| select o { `Some(x) => f(x), `None => `None }
}'
ABS='type Opt<'"'a"'> = Abstract<[`Some('"'a"'), `None]>;
impl Collection for Opt<'"'_"'> {
  let fold = |o, init, f| select o.0 { `Some(x) => f(init, x), `None => init };
  let filter_map = |o, f| select o.0 { `Some(x) => select f(x) { null as _ => Opt(`None), `Keep(y) => Opt(`Some(y)) }, `None => Opt(`None) };
  let flat_map = |o, f| select o.0 { `Some(x) => f(x), `None => Opt(`None) }
}'
echo "$OPT" > $D/a/mod.gx; echo "$OPT" > $D/b/mod.gx; echo "$ABS" > $D/c/mod.gx; echo "$ABS" > $D/d/mod.gx
echo 1 > $D/one.gx
printf '%s;\nlet o: Opt<i64> = `Some(1); Collection::fold(o, 10, |acc, x| acc + x)\n' "$OPT" > $D/own.gx
run() { n=$1; shift; o=$(timeout -s KILL 30 "$G" --no-cache --check "$@" 2>&1); c=$?; printf '%-22s rc=%s  %s\n' "$n" $c "$(echo "$o" | tail -1)"; }
run "a"                --package a=$D/a $D/one.gx
run "b"                --package b=$D/b $D/one.gx
run "own program"      $D/own.gx
run "a and b"          --package a=$D/a --package b=$D/b $D/one.gx
run "own program and a" --package a=$D/a $D/own.gx
run "abstract c and d" --package c=$D/c --package d=$D/d $D/one.gx
