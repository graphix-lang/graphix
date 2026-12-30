# title: which declaration reads a stored record changes past seven nested records: one that drops a record's field at depth k beats one that drops two fields below it
# command: GRAPHIX=<binary> python3 depth-tail.py
# observed 92dc2ab17: from k=7 on it drops y at depth k (the shallower record) ; 3d48d1413: drops q, r below at every k ; a09a539e8: drops y at every k
import os,subprocess,tempfile
def nest(k,inner):
    for _ in range(k): inner='{n: %s}'%inner
    return inner
for k in (3,5,6,7,8,12):
    W=nest(k,'{a: i64, y: i64, m: {p: i64, q: i64, r: i64}}'); V=nest(k,'{a: 1, y: 2, m: {p: 3, q: 4, r: 5}}')
    S=nest(k,'{a: i64, m: {p: i64, q: i64, r: i64}}')   # drops y, one field of the shallower record
    D=nest(k,'{a: i64, y: i64, m: {p: i64}}')           # drops q and r, two of the deeper one
    p=os.path.join(tempfile.mkdtemp(),'depth.gx')
    open(p,'w').write('type W = %s; type S = %s; type D = %s;\nlet w: W = %s;\nlet r: Result<[S, D], pack::ReadError> = pack::read(pack::write_bytes(w)$);\nprintln("[select r$ { S as _ => "drops y at depth %d", D as _ => "drops q, r below" }]");\nsys::exit(sys::time::after_idle(duration:50.ms, 0))\n'%(W,S,D,V,k))
    r=subprocess.run([os.environ['GRAPHIX'],'--no-cache',p],capture_output=True,text=True,stdin=subprocess.DEVNULL)
    print(k,(r.stdout+r.stderr).strip()[:200])
