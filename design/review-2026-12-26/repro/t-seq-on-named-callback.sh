#!/bin/bash
# An `on` block samples a function passed by name, so a loop over it never fuses.
#
# command: ./t-seq-on-named-callback.sh [graphix binary]
#
# `f` is a top-level function. `array::map(xs, f)` fuses in a plain expression,
# in a seq step and in a seqq step; in an `on` block the lowering passes the
# loop `#ons_f`, a cell set by `#onk ~! f`, so the callback is a run-time value
# and every element is a node-walked dynamic call.
#
# expected: all five programs check and build, and the two timings are close.
# observed: `on, f` is refused by #[native]: "lambda call site
#           `array::map(xs, f)` not discovered"; and 100 events over 20000
#           elements take about 0.5 s with `f`, 0.18 s with `|x| f(x)`
#           (0.15 s of either is startup): 15 times the cost an event.
G=${1:-/home/eric/tmp/review-2026-12-26/bin/graphix}
D=$(mktemp -d); trap 'rm -rf "$D"' EXIT
native() { # name block
  cat > "$D/n.gx" <<X
let xs = [1, 2, 3];
let f = |x: i64| x + 1;
let k = 1;
let mut o = [0];
$2;
sys::exit(sys::time::after_idle(duration:100.ms, 0));
o
X
  echo "== $1: $2"
  timeout -s KILL 30 "$G" --no-cache "$D/n.gx" 2>&1 | grep -v '^ *$' | tail -4
}
native "plain"          'o <- #[native] array::map(xs, f)'
native "seq, f"         'seq k { o <- #[native] array::map(xs, f) }'
native "seqq, f"        'seqq k { o <- #[native] array::map(xs, f) }'
native "on, |x| f(x)"   'on k { o <- #[native] array::map(xs, |x| f(x)) }'
native "on, f"          'on k { o <- #[native] array::map(xs, f) }'
for cb in '|x| f(x)' 'f'; do
  cat > "$D/t.gx" <<X
let mut step = 0;
step <- select step { n if n < 100 => n + 1, _ => never() };
let xs = array::init(20000, |i| i);
let f = |x: i64| x + 1;
let mut o = [0];
on step { o <- array::map(xs, $cb) };
let n = array::len(o);
select step { 100 => sys::exit(n ~ 0), _ => never() }
X
  s=$(date +%s%N); timeout -s KILL 60 "$G" --no-cache "$D/t.gx" > /dev/null 2>&1; e=$(date +%s%N)
  echo "== on, 100 events, callback $cb: $(( (e - s) / 1000000 )) ms"
done
