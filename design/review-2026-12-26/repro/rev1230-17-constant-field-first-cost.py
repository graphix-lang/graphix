#!/usr/bin/env python3
# title: rev1230-17 half fixed: conditional updates over kinds named by `type`, with another tag field sorted before the discriminator
# command: GRAPHIX=.. ./07-with-kinds-by-name-cost.py     (6 updates, 150 kinds)
# expected: as fast as without the field.  head: 0.6 s without `a`, 12.7 s with it.  base: 12.6 s, 13.3 s
import os,subprocess,tempfile,time
F=', '.join('f%d: null'%j for j in range(8))
for nm,pre in (('k first',''),('a: `Z before k','a: `Z, ')):
    s=''.join('type A%d = {%sk: `K%d, %s};\n'%(i,pre,i,F) for i in range(150))+'let c: bool = never();\nlet s0: ['+', '.join('A%d'%i for i in range(150))+'] = never();\n'
    for i in range(6): s+='let s%d = select c { true => {s%d with f%d: %d}, false => s%d };\n'%(i+1,i,i%4,i,i)
    p=os.path.join(tempfile.gettempdir(),'withkinds.gx'); open(p,'w').write(s+'s6.f0'); t=time.time()
    r=subprocess.run([os.environ['GRAPHIX'],'--check',p],capture_output=True,text=True); print(nm,'exit',r.returncode,'%.1f s'%(time.time()-t),flush=True)
