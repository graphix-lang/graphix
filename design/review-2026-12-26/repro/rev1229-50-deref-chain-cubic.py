# title: recording what a write through a reference reads is cubic in a chain of function variables
# command: GRAPHIX=.. python3 deref-chain-cubic.py
# expected: about linear, as on base
# observed on head (instructions of --expand): N=100 1.26 G, 200 3.23 G, 400 18.5 G
# observed on base: 0.97 G, 1.05 G, 1.22 G
import os, subprocess
here = os.path.dirname(os.path.abspath(__file__)); F = "fn(x: i64) -> i64"
for N in (100, 200, 400):
    s = f"let k = 1;\nlet mut v0: {F} = |x| x;\n"
    s += "".join(f"let mut v{i}: {F} = |x| v{i-1}(x) + 1; let r{i} = &mut v{i}; *r{i} <- k ~ v{i-1};\n" for i in range(1, N))
    s += f"let r = v{N-1}(1);\nprintln(r)\n"
    f = f"{here}/deref-chain-{N}.gx"; open(f, "w").write(s)
    p = subprocess.run(["perf", "stat", "-x,", "-e", "instructions:u", os.environ["GRAPHIX"], "--no-cache", "--expand", f], capture_output=True, text=True)
    print(N, p.returncode, [l.split(",")[0] for l in p.stderr.splitlines() if "instructions" in l]); os.unlink(f)
