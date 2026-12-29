#!/usr/bin/env python3
# title: `{s with ..}` over 257 kinds of record: the order of the writes still decides whether it checks (CR 29 half fixed)
# command: GRAPHIX=.. ./f8-with-257-kinds-order.py   (writes two programs that differ only in statement order, --check each)
# expected: one verdict; observed on head and on base: 40-record kind first `ok`, last `refused` (older)
import os,subprocess,tempfile
prims=["i64","string","bool","null","f64","bytes","u64"]
big=[(a,b) for a in prims for b in prims][:40]
ws=[('B',a,b) for a,b in big]+[('K%d'%k,'i64','i64') for k in range(256)]
fa='['+', '.join(prims)+']'
tgt=['{k: `B, a: %s, b: %s, c: i64}'%(fa,fa)]+['{k: `%s, a: i64, b: i64, c: i64}'%w[0] for w in ws[40:]]
for name,order in (('big-first',ws),('big-last',ws[::-1])):
    s='let mut s = never();\n'+''.join('let v%d: {k: `%s, a: %s, b: %s, c: null} = never(); s <- v%d;\n'%(i,*w,i) for i,w in enumerate(order))
    s+='let t: ['+', '.join(tgt)+'] = {s with c: 1};\nt\n'
    f=os.path.join(tempfile.gettempdir(),'f8-%s.gx'%name); open(f,'w').write(s)
    r=subprocess.run([os.environ['GRAPHIX'],'--no-cache','--check',f],capture_output=True,text=True)
    print(name,'ok' if r.returncode==0 else 'refused')
