#!/usr/bin/env python3
"""cost.py OUT.tsv EXAMPLES_DIR NAME=BIN [NAME=BIN..]

The cost of `--check --no-cache` under several binaries: user-mode
instructions (perf stat, all threads) and wall time, each the median of
RUNS runs (2 for an input a binary takes over 2 s on; 3 for each example),
pinned to CPUs 8-15. The wall time includes this script's wrapper.
Inputs: the empty program (the standard library's own check); generated
programs of 25 to 200 blocks (the generator of graphix-bounds-spike/cost.py:
six definitions a block, each block using the one before); N copies of
`let fN = |r| r.id; let rN = fN({id: 1});`; and every example under
EXAMPLES_DIR. A cell is empty where the binary refuses the input or runs
past 300 s. Each probe is capped at 8G.
"""
import os, subprocess, sys, tempfile, time, statistics, glob

out, exdir = sys.argv[1:3]
bins = [a.split('=', 1) for a in sys.argv[3:]]
RUNS = int(os.environ.get('RUNS', '7'))

def block(i):
    p = f'r{i - 1}' if i else '1'
    return f'''type Shape{i} = [`Circle(f64), `Rect(f64, f64), `Tag(string)];
let area{i} = |s: Shape{i}| select s {{ `Circle(r) => r * r, `Rect(w, h) => w * h, `Tag(_) => 0.0 }};
let rows{i} = [{{id: {p}, name: "n{i}", shape: `Circle(1.5)}}, {{id: {i}, name: "m{i}", shape: `Rect(2.0, 3.0)}}];
let total{i} = array::fold(array::map(rows{i}, |r| area{i}(r.shape)), 0.0, |acc, x| acc + x);
let pick{i} = |o: [i64, null], d| select o {{ null as _ => d, n => n + d }};
let r{i} = pick{i}(array::len(rows{i}), {i}) + array::fold(array::map(rows{i}, |r| r.id), 0, |a, b| a + b);
'''

def run(binary, path):
    t = time.time()
    r = subprocess.run(['systemd-run', '--user', '--scope', '-q', '--collect', '-p', 'MemoryMax=8G', '-p', 'MemorySwapMax=0',
                        'taskset', '-c', '8-15', 'timeout', '-s', 'KILL', '300',
                        'perf', 'stat', '-x,', '-e', 'instructions:u', binary, '--no-cache', '--check', path],
                       capture_output=True, text=True, errors='replace', cwd=os.path.dirname(path) or '.')
    wall = time.time() - t
    ins = None
    for l in r.stderr.splitlines():
        f = l.split(',')
        if len(f) > 2 and f[2].startswith('instructions'):
            try: ins = int(f[0])
            except ValueError: pass
    return r.returncode, ins, wall

def measure(binary, path, runs):
    first = run(binary, path)
    if first[0] != 0 or first[1] is None:
        return None
    rs = [first] + [run(binary, path) for _ in range((2 if first[2] > 2 else runs) - 1)]
    if any(rc != 0 or ins is None for rc, ins, _ in rs):
        return None
    return statistics.median(i for _, i, _ in rs), statistics.median(w for _, _, w in rs)

tmp = tempfile.mkdtemp()
def gen(name, text):
    p = os.path.join(tmp, name + '.gx'); open(p, 'w').write(text); return p
inputs = [('empty', gen('empty', '0\n'), 1, RUNS)]
for n in (25, 50, 100, 200):
    text = ''.join(block(i) for i in range(n)) + f'r{n - 1}\n'
    inputs.append((f'generated-{n}', gen(f'g{n}', text), text.count('\n'), RUNS))
for n in (50, 100, 200, 400):
    text = ''.join(f'let f{i} = |r| r.id; let r{i} = f{i}({{id: 1}});\n' for i in range(n)) + '0\n'
    inputs.append((f'fieldread-{n}', gen(f'f{n}', text), n + 1, RUNS))
for p in sorted(glob.glob(os.path.join(exdir, '**', '*.gx'), recursive=True)):
    inputs.append(('example:' + os.path.relpath(p, exdir), p, open(p, errors='replace').read().count('\n'), 3))
with open(out, 'w') as f:
    f.write('\t'.join(['input', 'lines'] + [x for n, _ in bins for x in (n + '_instructions', n + '_wall_ms')]) + '\n')
    for name, path, lines, runs in inputs:
        cells = []
        for _, b in bins:
            x = measure(b, path, runs)
            cells += ['', ''] if x is None else [str(int(x[0])), f'{x[1] * 1000:.1f}']
        f.write('\t'.join([name, str(lines)] + cells) + '\n'); f.flush()
print('done', out)
