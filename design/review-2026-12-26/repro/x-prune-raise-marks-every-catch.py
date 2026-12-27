#!/usr/bin/env python3
# A raise under a seq visits every catch the seq's step runs: N catches that each raise cost N^2
#
# Command: timeout -s KILL 170 python3 design/review-2026-12-26/repro/x-prune-raise-marks-every-catch.py [graphix binary]
# Expected: a step that maps N elements through a function with a `catch` of its own costs in
#           proportion to N when every element raises, as the same map does outside a seq, and as
#           it does in the seq when one element in 100 raises.
# Observed (debug build at 0ea245d8e, GRAPHIX_PAR=off, seconds):
#            N  seq, all raise  seq, 1 in 100  no seq, all raise
#         4000            1.31           1.01               0.94
#         8000            2.81           1.84               1.70
#        16000            7.36           3.60               3.30
#        32000           21.49           7.08               6.42
#           What the seq adds when every element raises is about 1, 4 and 15 s: N^2.
#           `ErrorHandler::raise` and `ErrorHandler::handled` each walk a clone of the seq
#           machine's `pollers` list, and every nested catch is in that list.
import os, subprocess, sys, tempfile, time
B = sys.argv[1] if len(sys.argv) > 1 else "/home/eric/tmp/review-2026-12-26/bin/graphix"
def prog(n, every, seq):
    head = "seq t {" if seq else "{ let z = t;"
    return f"""let t = 1;
let mut c = 0;
let f = |x: i64| -> i64 {{
  let mut d = 0;
  catch(e) d <- e ~ 1;
  c <- d ~ d;
  let y = select x % {every} {{ 0 => error(`Bad(x))?, _ => x }};
  y + x
}};
let r = {head} let a = array::map(array::init({n}, |i| i), |x| f(x)); array::len(a) }};
sys::exit(sys::time::after_idle(duration:50.ms, any(r, c)) ~ 0)
"""
def secs(*a):
    with tempfile.TemporaryDirectory() as d:
        p = os.path.join(d, "p.gx")
        open(p, "w").write(prog(*a))
        t = time.time()
        r = subprocess.run(["timeout", "-s", "KILL", "60", B, "--no-cache", p],
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, env={**os.environ, "GRAPHIX_PAR": "off"})
        return f"{time.time() - t:6.2f}" + ("" if r.returncode == 0 else f" rc={r.returncode}")
print("       N  seq, all raise  seq, 1 in 100  no seq, all raise")
for n in (4000, 8000, 16000, 32000):
    print(f"{n:8}  {secs(n, 1, True):>14}  {secs(n, 100, True):>13}  {secs(n, 1, False):>17}")
