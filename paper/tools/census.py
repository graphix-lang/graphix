#!/usr/bin/env python3
"""census.py OUT.tsv NAME=BIN [NAME=BIN..] -- FILE.md [FILE.md..]

Run every line of every ```graphix,cases fence of the files through
`BIN --no-cache --check` for each binary. One TSV row per case: file, line,
what the file expects (ok/no), the text it expects of a refusal, then per
binary its verdict (ok, no, timeout) and the last line of what it printed.
Each probe is capped at 4G and 30 s.
"""
import re, subprocess, sys, tempfile, os, concurrent.futures as cf

def cases(path):
    inside = False
    for n, line in enumerate(open(path, errors='replace'), 1):
        line = line.rstrip('\n')
        if line.lstrip().startswith('```'):
            inside = line.lstrip().startswith('```graphix,cases')
            continue
        if not inside or not line.strip():
            continue
        m = re.match(r'\s*(ok) (.*)$', line) or re.match(r'\s*(no) "((?:[^"\\]|\\.)*)" (.*)$', line)
        if m:
            yield path, n, m.group(1), (m.group(2) if m.group(1) == 'no' else ''), m.group(m.lastindex)

def probe(binary, prog):
    with tempfile.NamedTemporaryFile('w', suffix='.gx', delete=False) as f:
        f.write(prog + '\n'); tmp = f.name
    try:
        r = subprocess.run(['systemd-run', '--user', '--scope', '-q', '-p', 'MemoryMax=4G', '-p', 'MemorySwapMax=0',
                            'timeout', '30', binary, '--no-cache', '--check', tmp], capture_output=True, text=True, errors='replace')
    finally:
        os.unlink(tmp)
    lines = [l.strip() for l in (r.stdout + r.stderr).splitlines() if l.strip() and not l.startswith('WARNING')]
    leaf = lines[-1].replace(tmp, 'prog.gx').replace('\t', ' ')[:300] if lines else ''
    verdict = 'timeout' if r.returncode == 124 else ('ok' if r.returncode == 0 else 'no')
    return verdict, leaf

def main():
    out = sys.argv[1]
    sep = sys.argv.index('--')
    bins = [a.split('=', 1) for a in sys.argv[2:sep]]
    todo = [c for path in sys.argv[sep + 1:] for c in cases(path)]
    def one(c):
        row = [os.path.basename(c[0]), str(c[1]), c[2], c[3]]
        for _, b in bins:
            row += list(probe(b, c[4]))
        return row + [c[4]]
    with cf.ThreadPoolExecutor(12) as ex:
        rows = list(ex.map(one, todo))
    with open(out, 'w') as f:
        f.write('\t'.join(['file', 'line', 'expect', 'text'] + [x for n, _ in bins for x in (n, n + '_says')] + ['program']) + '\n')
        for r in rows:
            f.write('\t'.join(r) + '\n')
    print(out, len(rows), 'cases')

main()
