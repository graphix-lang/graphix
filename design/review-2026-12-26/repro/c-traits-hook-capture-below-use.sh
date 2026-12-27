#!/bin/bash
# Title: a core-trait method that captures a `let` answers wrong, for good, for every use above that `let`
# Command: bash design/review-2026-12-26/repro/c-traits-hook-capture-below-use.sh   (GRAPHIX=<binary> to pick one)
# Expected: P(1) == P(2) is false wherever the comparison stands (1 % 10 != 2 % 10), a map of three
#   distinct ranks holds 3 keys, "[P(1)]" prints P:1; or the program is refused.
# Observed: every program passes --check. With the use above the captured `let`, the comparison is
#   true, the map holds 1 key, the string is "P(1)" and the write is an error, and nothing corrects
#   them; the same statements with the use last print false, 3, "P:1", "10". The user-trait control
#   (above) prints false. Both engines agree (--no-fusion prints the same). In "submodule" the use is
#   in a file of its own, named by a `mod sub;` above the `let`.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
run() { # name, program
  printf '%s\n' "$2" > "$D/$1.gx"
  "$G" --no-cache --check "$D/$1.gx" >/dev/null 2>&1; c=$?
  printf '%-22s check=%s  %s\n' "$1" "$c" "$(timeout -s KILL 5 "$G" --no-cache "$D/$1.gx" 2>/dev/null | tr '\n' ' ')"
}
EQ='let scale = 10; impl Eq for P { let eq = |x, y| x.0 % scale == y.0 % scale };'
run eq_above   "type P = Abstract<i64>; let r = P(1) == P(2); $EQ r"
run eq_below   "type P = Abstract<i64>; $EQ let r = P(1) == P(2); r"
run user_above 'type P = Abstract<i64>; trait Same { val same: fn(self, o: self) -> bool }; let r = Same::same(P(1), P(2)); let scale = 10; impl Same for P { let same = |x, y| x.0 % scale == y.0 % scale }; r'
ORD='let rank = {"low" => 0, "mid" => 1, "high" => 2}; impl Ord for P { let cmp = |x, y| Ord::cmp(rank{x.0}$, rank{y.0}$) };'
M='let m = {P("low") => 1, P("high") => 2, P("mid") => 3};'
run map_above  "type P = Abstract<string>; $M $ORD map::len(m)"
run map_below  "type P = Abstract<string>; $ORD $M map::len(m)"
FMT='let pre = "P:"; impl Display for P { let fmt = |x| "[pre][x.0]" };'
run fmt_above  "type P = Abstract<i64>; let r = \"[P(1)]\"; $FMT r"
run fmt_below  "type P = Abstract<i64>; $FMT let r = \"[P(1)]\"; r"
CAST='let scale = 10; impl Cast for P { let to_value = |x| x.0 * scale };'
run cast_above "type P = Abstract<i64>; let r = json::write_str(P(1)); $CAST r"
run cast_below "type P = Abstract<i64>; $CAST let r = json::write_str(P(1)); r"
mkdir -p "$D/p"
echo 'type P; impl Eq for P; val mk: fn(x: i64) -> P; mod sub;' > "$D/p.gxi"
echo "type P = Abstract<i64>; let mk = |x| P(x); mod sub; ${EQ%;}" > "$D/p.gx"
echo 'use super::{mk}; let r = mk(1) == mk(2)' > "$D/p/sub.gx"
run submodule  'mod p; p::sub::r'
