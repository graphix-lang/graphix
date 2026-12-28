#!/usr/bin/env python3
# Title: the D101 walk is exponential in the depth of generic type aliases that use the one below twice
# Command: rev1228-10-capture-walk-exponential.py $GRAPHIX
# Expected: all about 0.1 s (CLAUDE.md: the check must stay instant)
# Observed on head: capture: depth 18 1 s, 20 3-4 s, 22 17 s; without the captured `let` 0.07 s. depth 10 x 400 statements: 1.6 s.
# Observed on base: 0.05-0.1 s everywhere
import subprocess, sys, tempfile, time
def prog(n, m, cap):
    k = "k" if cap else "10"
    s = "type A0<'x> = {x: 'x};\n" + "".join(f"type A{i}<'x> = {{l: A{i-1}<'x>, r: [A{i-1}<'x>, null]}};\n" for i in range(1, n))
    s += "type P = Abstract<i64>;\n" + "".join(f"let v{j} = |a: A{n-1}<i64>| 1;\n" for j in range(m))
    return s + f"let k = 10;\nimpl Eq for P {{ let eq = |a, b| a.0 % {k} == b.0 % {k} }};\n1"
for n, m in ((14, 1), (18, 1), (20, 1), (22, 1), (10, 400)):
    row = []
    for cap in (False, True):
        with tempfile.NamedTemporaryFile("w", suffix=".gx") as f:
            f.write(prog(n, m, cap)); f.flush(); t = time.time()
            subprocess.run([sys.argv[1], "--check", f.name], capture_output=True); row.append(f"{time.time() - t:.2f}")
    print("depth", n, "statements", m, "no capture / capture", *row)
