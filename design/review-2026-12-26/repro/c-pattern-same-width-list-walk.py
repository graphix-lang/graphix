#!/usr/bin/env python3
# c-pattern: walking a list of a union of two structs with one field count is
# quadratic in a body that node-walks; with another field count it is linear.
#
# Command: timeout -s KILL 170 python3 c-pattern-same-width-list-walk.py <graphix binary>
# Expected: both unions take about the same time and grow linearly.
# Observed (debug binary): same width 0.32 / 0.68 / 1.89 s for 1000 / 2000 / 4000,
#   other width 0.21 / 0.27 / 0.44 s. The `clock ~` keeps the body from fusing;
#   with --no-fusion a plain `n + h.a` body took 1.96 / 6.65 / 24.3 s for
#   4000 / 8000 / 16000 against 0.47 / 0.69 / 1.17 s.
import os, subprocess, sys, tempfile, time
G = sys.argv[1]
def prog(n, t2):
    return f'''type T = [{{a: i64, k: i64}}, {t2}];
let mk = |i: i64| -> T {{a: 1, k: i}};
let xs: List<T> = list::init({n}, mk);
let clock = 1;
let rec f = |xs: List<T>, n: i64| -> i64 select xs {{ [<>] => n, [<h, t..>] => f(t, n + (clock ~ h.a)) }};
let r = f(xs, 0);
sys::exit(r ~ 0);
r'''
with tempfile.TemporaryDirectory() as d:
    f = os.path.join(d, 'walk.gx')
    for t2, name in (("{a: i64, z: i64}", "same width"), ("{a: i64, y: i64, z: i64}", "other width")):
        for n in (1000, 2000, 4000):
            open(f, 'w').write(prog(n, t2))
            s = time.time()
            subprocess.run(['timeout', '-s', 'KILL', '25', G, '--no-cache', f], capture_output=True)
            print(name, n, round(time.time() - s, 2), flush=True)
