# Refusing one nested type under another costs 4x to 40x more with each level of nesting.
# Command:  python3 t-sub-distribute-exponential.py [accepted]
# Expected: every level about the same as level 1 (the check of a 15 line program is instant)
# Observed (debug build, start-up included):
#   refused:   n=4 0.15 s, n=5 0.19 s, n=6 1.23 s, n=7 47.95 s
#   accepted:  n=5 0.19 s, n=6 0.31 s, n=7 1.08 s, n=8 5.94 s (one member refuses, the other holds)
import subprocess, sys, tempfile, time
B = '/home/eric/tmp/review-2026-12-26/bin/graphix'

def refused(n):
    # a pair of trees where either side may be missing, against a leaf with one tag too many
    out = ['type S0 = [`A, `B];', 'type P0 = [`A, `B, `C];']
    for i in range(1, n + 1):
        out.append(f'type S{i} = [(S{i-1}, `Z), (`Z, S{i-1}), (S{i-1}, S{i-1})];')
        out.append(f'type P{i} = (P{i-1}, P{i-1});')
    return '\n'.join(out) + f'\nlet f = |x: P{n}| -> S{n} x; 0\n'

def accepted(n):
    # nested records tagged by a field, in a union whose other member (Z) holds the value
    out = ['type S0 = {x: i64};', 'type P0 = {x: string};', 'type Z0 = {x: [string, null]};']
    for i in range(1, n + 1):
        out.append(f'type S{i} = [{{a: [S{i-1}, null], b: `X, c: [i64, null]}}, '
                   f'{{a: [S{i-1}, null], b: `Y, c: [i64, null]}}];')
        out.append(f'type P{i} = {{a: [P{i-1}, null], b: [`X, `Y], c: [i64, null]}};')
        out.append(f'type Z{i} = {{a: [Z{i-1}, null], b: [`X, `Y], c: [i64, null]}};')
    return '\n'.join(out) + f'\nlet f = |x: (P{n}, i64)| -> [(S{n}, i64), (Z{n}, i64)] x; 0\n'

gen, last = (accepted, 8) if 'accepted' in sys.argv else (refused, 7)
for n in range(3, last + 1):
    with tempfile.NamedTemporaryFile('w', suffix='.gx') as f:
        f.write(gen(n)); f.flush()
        t = time.time()
        r = subprocess.run(['timeout', '-s', 'KILL', '100', B, '--no-cache', '--check', f.name],
                           capture_output=True)
        print(f'n={n} exit={r.returncode} {time.time() - t:.2f} s', flush=True)
