#!/usr/bin/env python3
"""Title: PackData's walk enumerates every path through mutually recursive types (no abstract type needed)
Command: GRAPHIX=/path/to/graphix python3 rev1228-16-pack-recursive-types-exponential.py [n ...]      (one line per n: seconds of --check)
n types, each a union naming all n; `pack::write_bytes` of the first.
Expected: flat. Base and gx-old: 0.07-0.11 s at every n.
Head: 4 0.06 s, 6 0.09 s, 7 0.17 s, 8 1.3 s, 9 12.7 s, 10 over 100 s (killed)."""
import os,subprocess,sys,tempfile,time
g=os.environ.get('GRAPHIX','graphix'); d=tempfile.mkdtemp()
for n in map(int,sys.argv[1:] or ['4','6','8','9','10']):
    p='\n'.join(f'type N{i} = ['+', '.join(f'`T{i}_{j}(N{j}, i64)' for j in range(n))+f', `Leaf{i}(i64)];' for i in range(n))
    f=f'{d}/p{n}.gx'; open(f,'w').write(p+'\nlet f = |x: N0| pack::write_bytes(x);\n0\n')
    t=time.time(); r=subprocess.run([g,'--check',f],capture_output=True); print(n,f'{time.time()-t:.2f}s exit {r.returncode}',flush=True)
