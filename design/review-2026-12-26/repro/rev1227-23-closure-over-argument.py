#!/usr/bin/env python3
# A recursion that hands a closure over its own argument to the next call builds in the square of its depth.
# Run: python3 rev1227-23-closure-over-argument.py <graphix>
# Expected: about linear in the depth.
# Observed with --no-fusion, depths 1000 and 2000: 02006be5a 2.7 s and 9 to 11 s; b30e3195f 1.1 s and 2.3 to 3.5 s.
import subprocess, sys, tempfile, time
for n in (500, 1000, 2000):
    src = f"""let rec sum = |n: i64, k: fn(x: i64) -> i64| -> i64 select n {{ 0 => k(0), n => sum(n - 1, |x| k(x + n)) }};
let r = sum({n}, |x| x);
sys::exit(sys::time::after_idle(duration:50.ms, r ~ 0));
r
"""
    with tempfile.NamedTemporaryFile("w", suffix=".gx") as f:
        f.write(src); f.flush(); t = time.time()
        p = subprocess.run([sys.argv[1], "--no-cache", "--no-fusion", f.name], capture_output=True, text=True)
        print(n, f"{time.time() - t:.2f} s", p.stdout.strip()[-20:])
