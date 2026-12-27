#!/usr/bin/env python3
# title: a function that hands one untyped parameter to n helper calls checks in time n^3 (Pass 2 of contract_passthrough)
# command:  python3 one-parameter-many-calls-cubic.py $GRAPHIX [sizes]
# expected: linear, as on base (0.02 s to 0.05 s at every size)
# columns:  CPU seconds of --check, startup included
# observed, n = 100 200 400 800, [g(x), g(x), ..]:  base 0.02 0.02 0.04 0.09   head 0.04 0.15 1.06 8.22
import subprocess,sys,tempfile,os,resource
G=sys.argv[1]; N=[int(x) for x in (sys.argv[2] if len(sys.argv)>2 else "100,200,400,800").split(",")]
SH={
 "[g(x), g(x), ..]":lambda n:"let g = |x| x;\nlet f = |x| ["+", ".join(["g(x)"]*n)+"];\nf(1)",
 "let v0 = g(x); let v1 = g(x); ..":lambda n:"let g = |x| x * x;\nlet f = |x| {\n"+"".join(f"let v{i} = g(x);\n" for i in range(n))+"v0 };\nf(1)",
 "rows: label(theme, `r0`), ..":lambda n:"let label = |t, s| select s == \"\" { true => t.dim, false => t.fg };\nlet view = |theme| ["+", ".join(f'label(theme, "r{i}")' for i in range(n))+"];\nview({fg: 1, dim: 2})",
 "select k { 0 => g(x), .. }":lambda n:"let g = |x| x;\nlet f = |k, x| select k {\n"+",\n".join(f"{i} => g(x)" for i in range(n))+",\n_ => x };\nf(1, 2)",
}
def cpu(src):
    with tempfile.NamedTemporaryFile("w",suffix=".gx",delete=False) as f: f.write(src)
    a=resource.getrusage(resource.RUSAGE_CHILDREN); r=subprocess.run([G,"--check",f.name],capture_output=True,text=True)
    b=resource.getrusage(resource.RUSAGE_CHILDREN); os.unlink(f.name)
    return ("" if r.returncode==0 else f"exit {r.returncode} ")+f"{b.ru_utime-a.ru_utime:.2f}"
for k,g in SH.items(): print(f"{k:34}","  ".join(f"{n}: {cpu(g(n))}" for n in N),flush=True)
