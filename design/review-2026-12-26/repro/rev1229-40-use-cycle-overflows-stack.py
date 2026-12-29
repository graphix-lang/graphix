#!/usr/bin/env python3
"""A long ring of `use`s that wait on each other aborts the compiler.
command: GRAPHIX=/path/to/gx python3 use-cycle-overflows-stack.py [N]   (default 400000)
expected: exit 1, "the first name of `use m1 as m0` is one `use m2 as m1` of this block brings, .."
head 4429f6c87: N=60000 exit 1 with that message; N=400000 "has overflowed its stack", killed by SIGABRT (134 in a shell, -6 here)
base ee2c0d2c3: N=2000 exit 1 with that message; its drain is quadratic, so larger N was not run"""
import os, subprocess, sys, tempfile
n = int(sys.argv[1]) if len(sys.argv) > 1 else 400000
a = ';\n'.join(f'use array as m{i}' for i in range(n))
b = ';\n'.join(f'use m{(i + 1) % n} as m{i}' for i in range(n))
with tempfile.TemporaryDirectory(dir=os.path.dirname(os.path.abspath(__file__))) as d:
    p = os.path.join(d, 'c.gx')
    open(p, 'w').write('{ ' + a + ';\n{ ' + b + ';\nm0::len([1]) } }')
    r = subprocess.run([os.environ['GRAPHIX'], '--check', p], capture_output=True, text=True)
    print(r.stderr[-300:]); print('exit', r.returncode)
