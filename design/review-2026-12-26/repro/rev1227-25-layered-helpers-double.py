#!/usr/bin/env python3
# title: the check still doubles per layer for untyped helpers that call the one below twice, in most shapes but `x + x` and `x == x`
# command:  python3 layered-helpers-still-double.py $GRAPHIX [depths]
# expected: flat in depth, as x-perf-compile-01 asks ("for arithmetic, for a comparison, and with an unread let")
# columns:  CPU seconds of --check at each depth, startup included
# observed, 11 and 13 layers (release builds, machine loaded):
#   x + x        base 0.34 1.00   head 0.02 0.02
#   x == x       base 0.15 1.50   head 0.02 0.02
#   x == y       base 0.29 3.02   head 0.28 3.21   (15 layers: 52 s or killed at 60 s on head, killed on base)
#   array::map   base 0.23 2.31   head 0.27 2.61
#   s.a          base 0.16 0.71   head 0.11 0.54
#   select       base 0.30 1.39   head 0.22 1.18
#   declared leaf base 0.24 1.12  head 0.11 0.41
import subprocess,sys,tempfile,os,resource
G=sys.argv[1]; D=[int(x) for x in (sys.argv[2] if len(sys.argv)>2 else "8,11,13").split(",")]
SH={
 "x + x (the repro)":("let f0 = |x| x + x;","let f{i} = |x| f{p}(x) + f{p}(x);","f{n}(1)"),
 "x == x (the repro)":("let f0 = |x| x == x;","let f{i} = |x| f{p}(x) && f{p}(x);","f{n}(1)"),
 "x == y":("let f0 = |x, y| x == y;","let f{i} = |x, y| f{p}(x, y) && f{p}(x, y);","f{n}(1, 2)"),
 "x < y, swapped":("let f0 = |x, y| x < y;","let f{i} = |x, y| f{p}(x, y) || f{p}(y, x);","f{n}(1, 2)"),
 "x == 1":("let f0 = |x| x == 1;","let f{i} = |x| f{p}(x) && f{p}(x);","f{n}(1)"),
 "s.a":("let f0 = |s| s.a;","let f{i} = |s| f{p}(s) + f{p}(s);","f{n}({{a: 1}})"),
 "select on a literal":("let f0 = |x| select x {{ 0 => 1, n => n }};","let f{i} = |x| f{p}(x) + f{p}(x);","f{n}(1)"),
 "max(x, y)":("let f0 = |x, y| max(x, y);","let f{i} = |x, y| max(f{p}(x, y), f{p}(y, x));","f{n}(1, 2)"),
 "array::map":("let f0 = |a| array::map(a, |x| x);","let f{i} = |a| array::concat(f{p}(a), f{p}(a));","f{n}([1])"),
 "array::sort":("let f0 = |a| array::sort(a);","let f{i} = |a| array::concat(f{p}(a), f{p}(a));","f{n}([1])"),
 "declared leaf 'a: Number + Singleton":("let f0 = 'a: Number + Singleton |x: 'a| x + x;","let f{i} = |x| f{p}(x) + f{p}(x);","f{n}(1)"),
 "null or value":("let f0 = |s| select s {{ null as _ => null, v => v }};","let f{i} = |s| {{ let a = f{p}(s); let b = f{p}(s); select a {{ null as _ => b, v => v }} }};","f{n}(1)"),
}
def cpu(src):
    with tempfile.NamedTemporaryFile("w",suffix=".gx",delete=False) as f: f.write(src)
    a=resource.getrusage(resource.RUSAGE_CHILDREN); r=subprocess.run([G,"--check",f.name],capture_output=True,text=True)
    b=resource.getrusage(resource.RUSAGE_CHILDREN); os.unlink(f.name)
    return ("" if r.returncode==0 else f"exit {r.returncode} ")+f"{b.ru_utime-a.ru_utime:.2f}"
for k,(a,b,c) in SH.items():
    print(f"{k:38}","  ".join(f"{n}: {cpu(chr(10).join([a.format()]+[b.format(i=i,p=i-1) for i in range(1,n+1)]+[c.format(n=n)]))}" for n in D),flush=True)
