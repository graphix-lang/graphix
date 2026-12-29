#!/usr/bin/env python3
# title: a read that goes round many state variables checks in cubic time (CR 35's memo evicts its cyclic answers)
# command: GRAPHIX=.. ./f11-read-loop-cost.py [n]      (n pairs of variables, 4 n writes `x <- once(opt::or_default(y, z))`; default 32)
# expected: near base's cost; observed, instructions of --check less 0.88 G of startup:
#   n    8     16     32
#   base 0.08  0.29   1.08 G
#   head 0.55  4.00  31.74 G   (x8 a doubling; base x3.7)
import os,subprocess,sys,tempfile,time
n=int(sys.argv[1]) if len(sys.argv)>1 else 32; fn='opt::or_default'
s='let v = json::read("7")$;\n'+''.join('let mut a%d = v; let mut b%d = v;\n'%(i,i) for i in range(n))
for i in range(n):
    j=(i+1)%n
    s+='a%d <- once(%s(a%d, b%d)); a%d <- once(%s(b%d, a%d)); b%d <- once(%s(a%d, b%d)); b%d <- once(%s(b%d, a%d));\n'%(i,fn,j,j,i,fn,j,j,i,fn,j,j,i,fn,j,j)
f=os.path.join(tempfile.gettempdir(),'f11.gx'); open(f,'w').write(s+'let r: [i64, null] = a0;\nr')
t=time.time(); r=subprocess.run([os.environ['GRAPHIX'],'--no-cache','--check',f],capture_output=True,text=True)
print(n,'rc',r.returncode,'%.2fs'%(time.time()-t))
