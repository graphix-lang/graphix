#!/usr/bin/env python3
# Title: `==` over arrays of place references costs the square of their number
# Command: timeout -s KILL 170 python3 x-refs-eq-place-refs-quadratic.py [graphix binary]
# Each program compares two arrays of N references in each of 20 cycles. In
# `place` they are `&a[i]`, in `bind` they are `&v` of a slot's own `let`.
# Expected: both grow with N, as `bind` does.
# Observed (0ea245d8e, debug build), seconds for the whole run:
#   N          4000   8000   16000  32000
#   bind       0.25   0.34   0.51   0.91
#   place      0.36   0.81   2.51   8.96
# From 16000 to 32000 `place` takes 3.6 times as long, about 0.4 s a cycle.
import subprocess, sys, tempfile, time

G = sys.argv[1] if len(sys.argv) > 1 else "/home/eric/tmp/review-2026-12-26/bin/graphix"
MAKE = {"bind": "{ let v = i; &v }", "place": "&a[i]"}


def prog(n, make):
    return f"""let mut n = 0;
let a = array::init({n}, |i| i);
let refs = array::init({n}, |i| {make});
let held = array::map(refs, |r| r);
n <- select n {{ x if x < 20 => x + 1, _ => never() }};
sys::exit(select n {{ 20 => 0, _ => never() }});
let v = (n ~ refs) == held;
select n {{ 20 => v, _ => never() }}
"""


for n in (4000, 8000, 16000, 32000):
    for name, make in MAKE.items():
        with tempfile.NamedTemporaryFile("w", suffix=".gx") as f:
            f.write(prog(n, make))
            f.flush()
            t = time.time()
            p = subprocess.run(["timeout", "-s", "KILL", "60", G, "--no-cache", f.name], capture_output=True, text=True)
            print(f"{name:6} N={n:6} {time.time() - t:6.2f}s rc={p.returncode} {p.stdout.strip()}", flush=True)
