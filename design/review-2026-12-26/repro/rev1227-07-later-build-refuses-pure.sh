#!/bin/bash
# Title: a #[pure] function or core impl the build accepted is refused again by every later build
#        (next REPL input, dynamic module load, the statement after a package's `mod`), and at a run-time bind
# Command: GRAPHIX=.. ./later-build-refuses-pure.sh
# Expected: each program accepted once stays accepted: REPL prints 2, false, "still here"; dynamic loads give
#           `st null`; the package prints false; --no-fusion prints only the value.
# Observed on head: every later REPL input is refused (the session is dead), the loads give DynamicLoadError,
#           the package is refused, and --no-fusion prints a false #[pure] error beside the right value.
# Observed on base: the impl or function itself is refused, once; later REPL inputs run.
d=$(mktemp -d); trap 'rm -rf $d' EXIT; cut="cut -c1-150"
echo "== repl"; (printf 'type R = Abstract<i64>\nimpl Eq for R { let eq = |a, b| array::sum([a.0, 1]) == array::sum([b.0, 1]) }\n1 + 1\nR(1) == R(2)\n"still here"\n'; sleep 1) | timeout 20 $GRAPHIX 2>&1 | grep -E '^(error|[0-9]+$|true|false|")' | $cut
dyn() { echo "== dynamic load: $1"; printf '%s\nlet st = mod d dynamic { sig { val x: i64 }; source "let x = 41" };\nprintln("st [st]"); println("v [%s] [d::x]");\nsys::exit(sys::time::after_idle(duration:100.ms, 0))\n' "$2" "$3" > $d/p.gx; timeout 20 $GRAPHIX --no-cache $d/p.gx 2>&1 | tail -3 | $cut; }
dyn "user trait in Display" 'trait Score { val score: fn(self) -> i64 }; impl Score for i64 { let score = |x| x * 2 }; type T = Abstract<i64>; impl Display for T { let fmt = |t| "s=[Score::score(t.0 + 1)]" };' 'T(1)'
dyn "Collection::len in Display" 'type T = Abstract<Array<i64>>; impl Display for T { let fmt = |t| "n=[Collection::len(t.0)]" };' 'T([1])'
dyn "array::max in #[pure]" 'let clamp = #[pure] |x: i64, lo: i64| array::max([x, lo])$;' 'clamp(1, 3)'
echo "== package"; mkdir $d/pk; echo 'type R; impl Eq for R; val mk: fn(x: i64) -> R' > $d/pk/mod.gxi
echo 'type R = Abstract<i64>; let mk = |x| R(x); impl Eq for R { let eq = |a, b| array::sum([a.0, 1]) == array::sum([b.0, 1]) }' > $d/pk/mod.gx
echo 'println("[pk::mk(1) == pk::mk(2)]"); sys::exit(sys::time::after_idle(duration:50.ms, 0))' > $d/m.gx
timeout 20 $GRAPHIX --no-cache --package pk=$d/pk $d/m.gx 2>&1 | tail -1 | $cut
echo "== --no-fusion"; printf 'let m = #[pure] |r: i64| array::sum([r, 1]);\nprintln("[m(1)]"); sys::exit(sys::time::after_idle(duration:50.ms, 0))\n' > $d/n.gx
timeout 20 $GRAPHIX --no-cache --no-fusion $d/n.gx 2>&1 | sed 's/.*\(#\[pure\]: this function is not\)/\1/' | $cut
