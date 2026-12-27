#!/usr/bin/env python3
# An inferred function's scheme keeps the bounded cells of every call it makes:
# the check doubles for each one-line function that calls the one before it twice.
# Command:  python3 x-perf-compile-inferred-scheme-exponential.py <graphix binary>
# Expected: flat, as with the parameter's type or bound declared.
# Observed (debug binary, seconds over startup):
#   |x| f(x) + f(x)                       12 fns 0.21  14 0.94  16 4.4  (20 fns: killed at 6 GB)
#   |x: i64| f(x) + f(x)                  0.01 at every size
#   'a: Number + Singleton |x: 'a| -> 'a  0.02 at every size
#   |x| f(x) + x  (one call each)         250 fns 0.53  500 2.0  1000 8.4
import subprocess, sys, tempfile, time, os
G = sys.argv[1]
def dag(n, h='|x|'):
    return f'let f0 = {h} x + x;\n' + ''.join(f'let f{i} = {h} f{i-1}(x) + f{i-1}(x);\n' for i in range(1, n)) + f'f{n-1}(1)'
def chain(n):
    return 'let f0 = |x| x + x;\n' + ''.join(f'let f{i} = |x| f{i-1}(x) + x;\n' for i in range(1, n)) + f'f{n-1}(1)'
def timed(src):
    with tempfile.NamedTemporaryFile('w', suffix='.gx', delete=False) as f: f.write(src)
    t = time.time()
    r = subprocess.run(['timeout', '-s', 'KILL', '120', G, '--no-cache', '--check', f.name], capture_output=True)
    os.unlink(f.name)
    assert r.returncode == 0, (r.returncode, r.stderr[-300:])
    return time.time() - t
base = min(timed('1') for _ in range(3))
for name, gen, ns in [('|x|', dag, (12, 14, 16)), ('|x: i64|', lambda n: dag(n, '|x: i64|'), (12, 14, 16)),
                      ("'a: Number + Singleton", lambda n: dag(n, "'a: Number + Singleton |x: 'a| -> 'a"), (12, 14, 16)),
                      ('one call each, |x|', chain, (250, 500, 1000))]:
    print(f'{name:24s}', '  '.join(f'{n}: {timed(gen(n)) - base:.2f}' for n in ns), flush=True)
