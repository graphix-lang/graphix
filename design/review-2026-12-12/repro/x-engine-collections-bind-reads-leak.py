#!/usr/bin/env python3
# The registries only Bind::delete clears (CompileCtx::forget_binding) leak for
# every other kind of binding. CompileCtx::bind_reads keeps an entry for every
# select-pattern bind (and catch binder) of every instance built at run time,
# and connect_targets one for every formal (or pattern bind) a `<-` writes;
# nothing removes them when the instance is deleted: memory grows without bound.
#
# Commands (each about 100 s on the debug binary; rows named after the binary run alone):
#   timeout -s KILL 170 python3 design/review-2026-12-12/repro/x-engine-collections-bind-reads-leak.py \
#       /home/eric/tmp/review-2026-12-12/bin/graphix rec-count rec-list fresh ctl-const ctl-let
#   timeout -s KILL 170 python3 design/review-2026-12-12/repro/x-engine-collections-bind-reads-leak.py \
#       /home/eric/tmp/review-2026-12-12/bin/graphix written-formal ctl-formal
#
# Each program counts n up to LIMIT, one cycle a step, and exits. The peak RSS
# of a run should not depend on LIMIT.
#
# Expected: every row's peak RSS flat across LIMIT, as the two controls are.
# Observed (debug build, KB):
#   rec-count   (default flags)  LIMIT=3000: ~89000   LIMIT=36000: ~148000   (+~1.8 KB a cycle)
#   rec-list    (--no-fusion)    LIMIT=2000: ~89000   LIMIT=32000: ~213000   (+~4.1 KB a cycle)
#   fresh       (default flags)  LIMIT=3000: ~84000   LIMIT=48000: ~98000    (+~0.3 KB a start)
#   ctl-const   (--no-fusion)    LIMIT=2000: ~80500   LIMIT=8000:  ~82600    (flat: the pattern bind's scrutinee reads nothing, so no entry is recorded)
#   ctl-let     (--no-fusion)    LIMIT=2000: ~81200   LIMIT=8000:  ~80600    (flat: a `let` is forgotten by Bind::delete)
#   written-formal (default)     LIMIT=3000: ~99800   LIMIT=24000: ~119000   (+~0.9 KB a cycle: connect_targets keeps each deleted slot's written formal)
#   ctl-formal  (default flags)  LIMIT=3000: ~90200   LIMIT=24000: ~90800    (flat: the same slots, the formal not written)
import os, resource, subprocess, sys, tempfile

HDR = """let n = 0;
select n { k if k < LIMIT => n <- k + 1, _ => never() };
sys::exit(select n { LIMIT => 0, _ => never() });
"""
PROGS = {
    # a recursion the node-walk runs (count is stateful), 40 <-> 6 deep: 34
    # activations die and are born every two cycles, one pattern bind each
    "rec-count": ([], [3000, 36000], """let rec f = |i: i64| -> i64 select i { 0 => 0, k => count(k) + f(k - 1) };
f(select n % 2 { 0 => 40, _ => 6 })
"""),
    # an ordinary list recursion in the node-walk, two pattern binds an activation
    "rec-list": (["--no-fusion"], [2000, 32000], """let l = list::init(select n % 2 { 0 => 40, _ => 6 }, |i| i + n);
let rec sum = |l: List<i64>| -> i64 select l { [<>] => 0, [<h, t..>] => h + sum(t) };
sum(l)
"""),
    # a fresh block: its instance is built again at each start, four binds
    "fresh": ([], [3000, 48000], """let r = fresh n { select (n, n + 1, n + 2, n + 3) { (0, _, _, _) => 0, (a, b, c, d) => a + b + c + d } };
r
"""),
    # control: the same recursion, its pattern bind over a constant scrutinee
    "ctl-const": (["--no-fusion"], [2000, 8000], """let rec f = |i: i64| -> i64 select i { 0 => 0, _ => select 1 { k => i + k - 1 + f(i - 1) } };
f(select n % 2 { 0 => 80, _ => 6 })
"""),
    # control: the same recursion with a let in place of the pattern bind
    "ctl-let": (["--no-fusion"], [2000, 8000], """let rec f = |i: i64| -> i64 select i { 0 => 0, _ => { let j = i - 1; i + f(j) } };
f(select n % 2 { 0 => 40, _ => 6 })
"""),
    # a `<-` to a callback's formal: 58 slots die and are born every two cycles
    "written-formal": ([], [3000, 24000], """let xs = array::init(select n % 2 { 0 => 60, _ => 2 }, |i| i + n);
array::fold(array::map(xs, |x| { x <- once(x) + 100; count(x) }), 0, |a, v| a + v)
"""),
    "ctl-formal": ([], [3000, 24000], """let xs = array::init(select n % 2 { 0 => 60, _ => 2 }, |i| i + n);
array::fold(array::map(xs, |x| { once(x) + 100; count(x) }), 0, |a, v| a + v)
"""),
}

def peak_rss_kb(graphix, flags, src):
    with tempfile.NamedTemporaryFile("w", suffix=".gx", delete=False) as f:
        f.write(src)
    try:
        code = (
            "import resource,subprocess,sys;"
            "p=subprocess.run(sys.argv[1:],stdout=subprocess.DEVNULL,stderr=subprocess.DEVNULL);"
            "print(resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss, p.returncode)"
        )
        out = subprocess.run(
            [sys.executable, "-c", code, graphix, "--no-cache", *flags, f.name],
            capture_output=True, text=True, timeout=160,
        ).stdout.split()
        return int(out[0]), int(out[1])
    finally:
        os.unlink(f.name)

def main():
    graphix = sys.argv[1] if len(sys.argv) > 1 else "graphix"
    rows = sys.argv[2:] or list(PROGS)
    for name in rows:
        flags, limits, body = PROGS[name]
        row = []
        for lim in limits:
            kb, rc = peak_rss_kb(graphix, flags, (HDR + body).replace("LIMIT", str(lim)))
            row.append(f"LIMIT={lim}: {kb} KB (exit {rc})")
        print(f"{name:10} {' '.join(flags):12} " + "   ".join(row), flush=True)

main()
