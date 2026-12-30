#!/usr/bin/env python3
# title: rev1230-15: check time doubles with each state built as a pair of the last one, when the first is written in an arm that tests it
# command: GRAPHIX=.. ./06-prebind-exponential.py
# expected (base): 0.2 s at every size.  head: 14 states 0.2 s, 18 states 2.2 s, 20 states 8.6 s, 22 states killed at the 30 s cap
import os,subprocess,tempfile,time
for n in (14,18,20,22):
    s='let f = |p| {\n'+''.join(f'let mut x{i} = `N;\n' for i in range(n))+f'let r = select (p, x0, x{n-1}) {{ (`Go(v), `N, `N) => {{ x0 <- `S(v); '+' '.join(f'x{i+1} <- `S((x{i}, x{i}));' for i in range(n-1))+' 0 }, _ => 1 };\nr };\nf(`Go(1))\n'
    p=os.path.join(tempfile.gettempdir(),f'prebind{n}.gx'); open(p,'w').write(s); t=time.time()
    r=subprocess.run([os.environ['GRAPHIX'],'--check',p],capture_output=True,text=True); print(n,'states: exit',r.returncode,'%.1f s'%(time.time()-t),flush=True)
