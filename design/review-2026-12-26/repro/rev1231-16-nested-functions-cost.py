#!/usr/bin/env python3
"""title: compiling functions written inside functions costs more: every lambda's free names are found by a walk that asks the environment
command: GRAPHIX=<binary or wrapper> python3 nested-functions-check-slow.py   (prints seconds of `--expand` at 40/80/120/160 levels, 4 locals a level)
expected: about linear, as on base
observed on head (b02fd936b): 0.34 0.73 1.96 4.69 s; on base (a09a539e8): 0.24 0.33 0.39 0.58 s
"""
import os,subprocess,time,tempfile
G=os.environ['GRAPHIX'].split()
def src(n):
    s='x'
    body=f'a{n-1}(x)'
    out='x + 1'
    for i in reversed(range(n)):
        out=f'{{ let b{i} = x + {i}; let c{i} = b{i} * 2; let d{i} = c{i} - b{i}; let f{i} = |x: i64| -> i64 {out}; f{i}(d{i}) + c{i} }}'
    return f'let f = |x: i64| -> i64 {out};\nlet r = f(1);\nprintln(r);\nsys::exit(r ~ 0)\n'
d=os.path.dirname(os.path.abspath(__file__))+'/gen'
for n in (40,80,120,160):
    p=f'{d}/nestfn{n}.gx'; open(p,'w').write(src(n)); b=9e9
    for _ in range(3):
        t=time.time(); r=subprocess.run(G+['--no-cache','--expand',p],stdout=subprocess.DEVNULL,stderr=subprocess.PIPE); b=min(b,time.time()-t)
    print(n,r.returncode,round(b,2),r.stderr[-200:].decode() if r.returncode else '')
