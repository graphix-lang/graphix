#!/bin/bash
# A `use` of a trait the file (or its .gxi) declares under a name core also has takes core's trait.
# Command: bash design/review-2026-12-26/repro/t-env-a-use-core-named-trait.sh
#   (GRAPHIX names the binary, default `graphix`)
# Expected: every program prints its own trait's answer, as the controls do: "mine 1", 99, 99.
# Observed at 0ea245d8e: 1 "show not defined"; 2 "C::total not defined"; 3 (the interface's
#   `use Collection as C`) "'a<'a#elem> does not implement Collection". The controls differ only in
#   the trait's name and pass.
G=${GRAPHIX:-graphix}; D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
run() { echo "== $1"; timeout -s KILL 5 "$G" --no-cache "$D/main.gx" 2>&1 | grep -v '^ *$' | tail -1; }
one() { echo "trait $1 { val show: fn(self) -> string }; impl $1 for i64 { let show = |x| \"mine [x]\" }; use $1::show; show(1)" > "$D/main.gx"; }
two() { echo "trait $1 { val total: fn(self) -> i64 }; impl $1 for i64 { let total = |s| 99 }; use $1 as C; C::total(1)" > "$D/main.gx"; }
three() {
  echo "trait $1 { val total: fn(self) -> i64 }; use $1 as C; impl $1 for i64; val g: fn<'a: C>(x: 'a) -> i64" > "$D/kd.gxi"
  echo "impl $1 for i64 { let total = |s| 99 }; let g = |x| $1::total(x)" > "$D/kd.gx"
  echo 'mod kd; kd::g(1)' > "$D/main.gx"; }
one Display;      run '1 use Display::show'
one Shown;        run '1 control: use Shown::show'
two Collection;   run '2 use Collection as C'
two Tally;        run '2 control: use Tally as C'
three Collection; run '3 .gxi: use Collection as C'
three Tally;      run '3 control, .gxi: use Tally as C'
