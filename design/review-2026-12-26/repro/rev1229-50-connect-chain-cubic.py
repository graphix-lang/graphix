# title: the cubic walk rev1229-50 names now runs for a chain of plain `<-` writes, which base records in linear time
# command: GRAPHIX=.. python3 connect_chain.py
# expected: about linear, as on base
# observed on head (instructions of --expand): N=100 1.18 G, 200 2.48 G, 400 12.5 G, 800 99.5 G
# observed on base: 1.00 G, 1.12 G, 1.36 G, 1.85 G
import os,subprocess,sys
here=os.path.dirname(os.path.abspath(__file__)); F="fn(x: i64) -> i64"
for N in (100,200,400,800):
    s=f"let k = 1;\n"+"".join(f"let mut g{i}: {F} = |x| x;\n" for i in range(N))
    s+="let f = |k: i64| {\n"+f"let mut t0: {F} = |x| x;\n"+"".join(f"let mut t{i}: {F} = |x| x;\n" for i in range(1,N))
    s+="".join(f"t{i} <- k ~ t{i-1};\n" for i in range(1,N))+"".join(f"g{i} <- k ~ t{i};\n" for i in range(N))+"k };\nlet r = f(k);\nprintln(r)\n"
    f=f"{here}/g/cc-{N}.gx"; open(f,"w").write(s)
    p=subprocess.run(["perf","stat","-x,","-e","instructions:u",os.environ["GRAPHIX"],"--no-cache","--expand",f],capture_output=True,text=True)
    print(N,p.returncode,[l.split(",")[0] for l in p.stderr.splitlines() if "instructions" in l],p.stderr[:200] if p.returncode else '')
