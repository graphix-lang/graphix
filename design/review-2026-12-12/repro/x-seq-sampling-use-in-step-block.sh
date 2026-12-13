#!/bin/sh
# Title: a `use` written in a block of a seq step (or of a nested block of
#        an `on` block) is lowered as if it were in force only below its
#        statement, and the variable it imports is never snapshotted: the
#        step reads the import live, or reads an outer variable of the
#        same name in its place
#
# Command: sh design/review-2026-12-12/repro/x-seq-sampling-use-in-step-block.sh
#          (GRAPHIX=/path/to/graphix to pick the binary)
#
# The module m holds a counter c (1, 2, 3, .. one a cycle) and `x = c * 10`.
# Every seq below is started once, at cycle 0; its one step is entered at
# cycle 1 (m::x = 10) and waits in a select until cycle 4 (m::x = 40). By
# the snapshot rule (design/seq_blocks.md: every outer variable the seq's
# own text reads is sampled together at the step's entry) the step reads
# m::x as 10, however the read spells it.
#
#   case                                           expected   observed
#   qualified   m::x                               r=10       r=10
#   use_outside use m::x; seq go { .. x .. }       r=10       r=10
#   use_inside  { use m::x; x }                    r=10       r=40
#   glob_inside { use m::*; x }                    r=10       r=40
#   alias       { use m::x as q; q + 0 }           r=10       r=40
#   use_mod     { use m; m::x + 0 }                r=10       r=40
#
# And a `use` is in force throughout its block, above its statement as
# below. With an outer `let x = -1` beside the seq:
#
#   plain_block  { let y = x; use m::x; y }  (no seq)   r tracks m::x (0, 10, 20, ..)
#   use_below    the same block in a seq step      expected r=10
#                                                  observed r=-1, and
#                                                  "WARNING ... unused import `x`"
#   use_below_q  the same in a seqq                expected r=10, observed r=-1
#   use_below_on the same block nested in `on`     expected r tracks m::x at the
#                                                  event, observed r=-1
#
# Both engines agree (the lowering is shared): --no-fusion prints the same.
G=${GRAPHIX:-/home/eric/tmp/review-2026-12-12/bin/graphix}
D=$(mktemp -d)
trap 'rm -rf "$D"' EXIT
cat > "$D/m.gx" <<'EOF'
let c = 0;
select c { k if k < 12 => c <- k + 1, _ => never() };
let x = c * 10
EOF
case_() {
    cat > "$D/$1.gx" <<EOF
mod m;
let n = 0;
select n { k if k < 12 => n <- k + 1, _ => never() };
let go = once(n);
$2
println("r=[r]");
sys::exit(select n { 12 => 0, _ => never() })
EOF
    printf '%-13s %s\n' "$1" "$(timeout -s KILL 60 "$G" --no-cache "$D/$1.gx" 2>&1 | sed "s|$D/||g" | tr '\n' ' ' | cut -c1-230)"
}
case_ qualified 'let r = seq go { let a = select live(n) > 3 { true => m::x, false => never() }; a };'
case_ use_outside 'use m::x;
let r = seq go { let a = select live(n) > 3 { true => x, false => never() }; a };'
case_ use_inside 'let r = seq go { let a = select live(n) > 3 { true => { use m::x; x }, false => never() }; a };'
case_ glob_inside 'let r = seq go { let a = select live(n) > 3 { true => { use m::*; x }, false => never() }; a };'
case_ alias 'let r = seq go { let a = select live(n) > 3 { true => { use m::x as q; q + 0 }, false => never() }; a };'
case_ use_mod 'let r = seq go { let a = select live(n) > 3 { true => { use m; m::x + 0 }, false => never() }; a };'
case_ plain_block 'let x = -1;
let r = { let y = x; use m::x; y };'
case_ use_below 'let x = -1;
let r = seq go { let a = select live(n) > 3 { true => { let y = x; use m::x; y }, false => never() }; a };'
case_ use_below_q 'let x = -1;
let r = seqq go { let a = select live(n) > 3 { true => { let y = x; use m::x; y }, false => never() }; a };'
case_ use_below_on 'let x = -1;
let r = on n { let v = { let y = x; use m::x; y }; v };'
