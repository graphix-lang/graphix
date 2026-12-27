#!/usr/bin/env python3
# A delivery inside a forked branch costs the square of the variable's readers
#
# Command: python3 c-branch-fork-readers-quadratic.py [graphix binary]
# Expected: twice the elements take twice the time in every mode, and the
#           default (auto) is no slower than GRAPHIX_PAR=off.
# Observed (debug build at 0ea245d8e, 20 cycles, wall seconds):
#               elements   off    auto   force on one thread
#                 20000    3.0     3.9      19.7
#                 40000    6.4    13.1      66.7
#   With the captures moved to a pure map ("control": the same work, but no
#   slot of the stateful map reads a captured binding):
#                 20000    2.9     1.6       5.6
#                 40000    5.8     3.1      11.5
# `rows` is called twice a cycle, so the calls fork; each binds four values
# every slot of the map reads, and `count` gives each slot an instance (a
# reader) of its own.
import os, subprocess, sys, tempfile, time

B = sys.argv[1] if len(sys.argv) > 1 else "/home/eric/tmp/review-2026-12-26/bin/graphix"
READS = "let ys = array::map(xs, |x: i64| count(sel) + x + width + offset * scale);"
CONTROL = """let zs = array::map(xs, |x: i64| x + sel + width + offset * scale);
  let ys = array::map(zs, |x: i64| count(x) + x);"""

def prog(n, body):
    return f"""let xs = array::init({n}, |i| i);
let mut tick = 0;
tick <- select tick {{ t if t < 20 => t + 1, _ => never() }};
let rows = |k: i64| {{
  let sel = k * 2;
  let width = k + 80;
  let offset = k * 3;
  let scale = k + 1;
  {body}
  array::len(ys)
}};
let a = rows(tick + 1);
let b = rows(tick + 2);
let r = a + b;
sys::exit(select tick {{ 20 => r ~ 0, _ => never() }});
r
"""

with tempfile.TemporaryDirectory() as d:
    p = os.path.join(d, "p.gx")
    for name, body in (("captures", READS), ("control", CONTROL)):
        for n in (20000, 40000):
            with open(p, "w") as f:
                f.write(prog(n, body))
            for mode, extra in (("off", {}), ("auto", {}), ("force", {"GRAPHIX_EVAL_THREADS": "1"})):
                t = time.monotonic()
                r = subprocess.run(
                    ["timeout", "-s", "KILL", "150", B, "--no-cache", p],
                    env={**os.environ, "GRAPHIX_PAR": mode, **extra},
                    stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
                last = r.stdout.strip().splitlines()[-1:] 
                print(f"{name:9} n={n} {mode:5} exit={r.returncode} {time.monotonic()-t:6.1f}s last={last}", flush=True)
