#!/usr/bin/env python3
# title: untyped helpers whose leaf reads an element, two fields, calls a parameter, updates a struct or maps still double per layer, and are slower than base
# command:  python3 rev1228-37-layered-helper-cost.py $GRAPHIX [depths] [width]     
# expected: flat in depth, as rev1227-25 asks ("Two calls with the same argument cells ... could share one copy")
# observed, CPU seconds at 11/12/13 layers:   head              base             b30e3195f (13)
#   s.a + s.b                         .83 3.11 12.16    .12 .23 .48      .53
#   a[0]$                             .82 3.08 11.92    -   -   .34      .35
#   g(1)                              .44 1.49  5.72    -   -   .58      .49
#   array::concat(x, y)               .96 3.64 14.34    -   -   .64      .41
import subprocess,sys,tempfile,os,resource
G=sys.argv[1]; D=[int(x) for x in (sys.argv[2] if len(sys.argv)>2 else "6,8,9,10,11,12,13").split(",")]; W=int(sys.argv[3]) if len(sys.argv)>3 else 2
SH={
 "s.a + s.b":("|x| x.a + x.b","x"),
 "a[0]$":("|x| x[0]$","x"),
 "g(1)":("|x| x(1)","x"),
 "g(y)":("|x, y| x(y)","x, y"),
 "array::map(x, y)":("|x, y| array::map(x, y)","x, y"),
 "array::concat(x, y)":("|x, y| array::concat(x, y)","x, y"),
 "opt::or_default(x, 0)":("|x| opt::or_default(x, 0)","x"),
 "{x with a: x.b}":("|x| {x with a: x.b}","x"),
 "tail [h, t..] => t":("|x| select x { [h, t..] => t, [] => [] }","x"),
 "'a: Any |x: Array<'a>| x[0]$":("'a: Any |x: Array<'a>| x[0]$","x"),
 "s.a (fixed)":("|x| x.a","x"),
}
def cpu(src):
    with tempfile.NamedTemporaryFile("w",suffix=".gx",delete=False,dir=None) as f: f.write(src)
    a=resource.getrusage(resource.RUSAGE_CHILDREN); r=subprocess.run([G,"--check",f.name],capture_output=True,text=True)
    b=resource.getrusage(resource.RUSAGE_CHILDREN); os.unlink(f.name)
    return r.returncode,b.ru_utime-a.ru_utime+b.ru_stime-a.ru_stime
for k,(l,v) in SH.items():
    out=[]
    for n in D:
        s=f"let f0 = {l};\n"+"".join(f"let f{i} = |{v}| {{ "+" ".join(f"let a{j} = f{i-1}({v});" for j in range(W))+" a0 };\n" for i in range(1,n+1))+"0"
        rc,t=cpu(s); out.append(f"{n}: {t:.2f}" if rc==0 else f"{n}: exit {rc}")
        if rc: break
    print(f"{k:32}","  ".join(out),flush=True)
