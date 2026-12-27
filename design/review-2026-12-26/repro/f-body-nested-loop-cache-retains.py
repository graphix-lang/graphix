#!/usr/bin/env python3
"""A fused loop nested in a loop keeps every slot's result: O(1) scratch becomes O(outer x inner).

Command:  timeout -s KILL 170 python3 f-body-nested-loop-cache-retains.py <graphix binary>

Expected: a 400x400 matrix product whose inner sum goes through a temporary
          array (`fold(init(n, ..), ..)`) stands, once computed, at about the
          memory of the same product summed without the temporary: the
          temporaries are dead when their sum is taken.
Observed (debug binary at 0ea245d8e):
          no temporary          resident once idle:  115 MB
          temporary array       resident once idle: 1144 MB
          temporary, no cache   resident once idle:   99 MB
          The second keeps all 160000 temporaries (400 elements of 16 bytes
          each) in the per-slot result caches `claim_loop_cache` claims, for as
          long as the kernel lives. The third is the same shape of loop in a
          region whose one input the inner loop reads, where `can_cache_loop`
          refuses the cache: its temporaries are freed as they die.
"""
import subprocess, sys, tempfile, os

N = 400
TAIL = """
let idle = sys::time::after_idle(duration:500.ms, r ~ 0);
let status = sys::fs::read_all(idle ~ "/proc/self/status")$;
let rss = array::find(str::split(#pat: "\\n", status), |l| str::starts_with(#pfx: "VmRSS", l));
sys::exit(rss ~ 0);
(r, rss)
"""
MUL = """let mut n = %d;
let idx = array::init(n, |k| k);
let a = array::init(n, |i| array::init(n, |j| i + j));
let b = array::init(n, |i| array::init(n, |j| i - j));
let c = array::init(n, |i| array::init(n, |j| %s));
let r = array::fold(c, 0, |s, row| s + row[7]$);""" 
PROGS = [
    ("no temporary", MUL % (N, "array::fold(idx, 0, |s, k| s + a[i]$[k]$ * b[k]$[j]$)")),
    ("temporary array", MUL % (N, "array::fold(array::init(n, |k| a[i]$[k]$ * b[k]$[j]$), 0, |s, x| s + x)")),
    ("temporary, no cache", """let mut n = %d;
let r = array::fold(array::init(n * n, |i| i), 0, |s, i|
    s + array::fold(array::init(n, |k| i + k + n), 0, |t, x| t + x + n));""" % N),
]
for name, prog in PROGS:
    with tempfile.NamedTemporaryFile("w", suffix=".gx", delete=False) as f:
        f.write(prog + TAIL)
    out = subprocess.run([sys.argv[1], "--no-cache", f.name], capture_output=True, text=True, timeout=50)
    os.unlink(f.name)
    print(f"{name:20}", out.stdout.strip() or out.stderr.strip()[-600:])
