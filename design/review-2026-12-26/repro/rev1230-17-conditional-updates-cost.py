#!/usr/bin/env python3
# title: a chain of conditional `{s with ..}` over a tagged union costs up to 3x more to check (CR 29 dropped the cap on the total)
# command: GRAPHIX=.. ./f9-conditional-updates-cost.py [kinds] [updates]     (default 100 8)
# expected: no slower than base; observed (loaded machine): 40 kinds 1.8 s head / 0.9 s base, 100: 8.4 / 3.2, 200: 36 / 11.7
import os,subprocess,sys,tempfile,time
kinds=int(sys.argv[1]) if len(sys.argv)>1 else 100; ups=int(sys.argv[2]) if len(sys.argv)>2 else 8
ms=["{k: `K%d, %s}"%(k,', '.join('f%d: null'%j for j in range(8))) for k in range(kinds)]
s="let c: bool = never();\nlet s0: [%s] = never();\n"%', '.join(ms)
for i in range(ups): s+="let s%d = select c { true => {s%d with f%d: %d}, false => s%d };\n"%(i+1,i,i%8,i,i)
f=os.path.join(tempfile.gettempdir(),'f9.gx'); open(f,'w').write(s+"s%d.f0"%ups)
t=time.time(); r=subprocess.run([os.environ['GRAPHIX'],'--no-cache','--check',f],capture_output=True,text=True)
print(kinds,ups,'rc',r.returncode,'%.2fs'%(time.time()-t))
