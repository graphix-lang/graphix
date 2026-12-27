#!/usr/bin/env python3
# frozen_slot walks a function body's cells again for every cell: the check is cubic in a chain of lets.
# Command:  python3 x-perf-compile-frozen-slot-cubic.py <graphix binary>
# Expected: every row about linear in N, as with a declared return type.
# Observed (debug binary, seconds over startup):
#   lets in a function, no annotation     N=100 0.04  200 0.24  400 1.7 (x7)
#   the same, `-> i64` declared           N=100 0.01  200 0.02  400 0.02
#   seq in a function, `let mut v = 0`    N=50  0.17  100 1.04  200 7.5 (x7)
#   the same, `let mut v: i64 = 0`        N=50  0.01  100 0.02  200 0.05
import subprocess, sys, tempfile, time, os
G = sys.argv[1]
def lets(n, ret=''):
    b = ';\n'.join(f'let x{i} = x{i-1} * 3 + {i}' for i in range(1, n))
    return f'let f = |x0: i64|{ret} {{\n{b};\nx{n-1} }};\nf(1)'
def seq(n, ann=''):
    b = ';\n'.join(f'let s{i} = v + {i};\nv <- s{i}' for i in range(n))
    return f'let f = |x: i64| {{\nlet mut v{ann} = 0;\nseq x {{\n{b};\nv }}\n}};\nf(1)'
def timed(src):
    with tempfile.NamedTemporaryFile('w', suffix='.gx', delete=False) as f: f.write(src)
    t = time.time()
    r = subprocess.run(['timeout', '-s', 'KILL', '120', G, '--no-cache', '--check', f.name], capture_output=True)
    os.unlink(f.name)
    assert r.returncode == 0, (r.returncode, r.stderr[-300:])
    return time.time() - t
base = min(timed('1') for _ in range(3))
for name, gen, ns in [('lets', lets, (100, 200, 400)), ('lets, -> i64', lambda n: lets(n, ' -> i64'), (100, 200, 400)),
                      ('seq', seq, (50, 100, 200)), ('seq, v: i64', lambda n: seq(n, ': i64'), (50, 100, 200))]:
    print(f'{name:14s}', '  '.join(f'{n}: {timed(gen(n)) - base:.2f}' for n in ns), flush=True)
