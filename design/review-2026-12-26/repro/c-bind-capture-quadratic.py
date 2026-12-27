#!/usr/bin/env python3
# Checking a function that captures an unannotated binding (`let a = 7; let f = |x| x + a`) walks every open
# cell and every binding of the enclosing scopes (open_outer_capture -> collect_open_negative_cells_with):
# the check is quadratic in the number of such functions.
# Command:  python3 design/review-2026-12-26/repro/c-bind-capture-quadratic.py [graphix binary]
# Expected: about linear in N, as with the bindings annotated (`let a7: i64 = 7`).
# Observed (0ea245d8e, debug build, seconds, load about 4):
#   let a = 7            400:0.35  800:0.93  1600:3.15  3200:11.97
#   let a: i64 = 7       400:0.18  800:0.24  1600:0.36  3200:0.77
#   let a = select       400:0.39  800:1.08  1600:3.66  3200:13.49
#   let a: i64 = select  400:0.20  800:0.29  1600:0.56  3200:1.38
import os, subprocess, sys, tempfile, time
G = sys.argv[1] if len(sys.argv) > 1 else '/home/eric/tmp/review-2026-12-26/bin/graphix'

def prog(n, ann, rhs):
    return 'let b = true;\n' + ''.join(
        f'let a{k}{ann} = {rhs.replace("K", str(k))};\nlet f{k} = |x| x + a{k};\nlet r{k} = f{k}(1);\n'
        for k in range(n)) + 'r0'

def check(src):
    with tempfile.TemporaryDirectory() as d:
        p = os.path.join(d, 'p.gx')
        open(p, 'w').write(src)
        best = 1e9
        for _ in range(2):
            s = time.time()
            r = subprocess.run(['timeout', '-s', 'KILL', '120', G, '--no-cache', '--check', p],
                               capture_output=True, text=True)
            assert r.returncode == 0, r.stderr
            best = min(best, time.time() - s)
        return best

for name, rhs in (('7', 'K'), ('select', 'select b { true => K, false => 0 }')):
    for ann in ('', ': i64'):
        print(f'let a{ann} = {name}'.ljust(21),
              '  '.join(f'{n}:{check(prog(n, ann, rhs)):.2f}' for n in (400, 800, 1600, 3200)), flush=True)
