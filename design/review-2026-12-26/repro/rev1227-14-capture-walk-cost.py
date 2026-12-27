#!/usr/bin/env python3
# The capture check walks the helpers behind every call, once per call, with no memo.
# Run: python3 rev1227-14-capture-walk-cost.py <graphix>
# Expected: the second column (an impl that captures a `let`) close to the first (one that does not).
# Observed on 02006be5a: 400 helpers, 800 calls, 4 types: 0.10 s against 0.96 s. On b30e3195f: 0.08 and 0.12.
import subprocess, sys, tempfile, time
def prog(n, m, k, cap):
    l = [f"type P{t} = Abstract<i64>;" for t in range(k)] + ["let h0 = |x: i64| x + 1;"]
    l += [f"let h{i} = |x: i64| -> i64 h{i-1}(x) + {i};" for i in range(1, n)]
    l += [f"let r{j} = h{n-1}({j});" for j in range(m)]
    for t in range(k):
        l.append(f"let scale{t} = 10;")
        l.append(f"impl Eq for P{t} {{ let eq = |x, y| x.0 {f'% scale{t}' if cap else ''} == y.0 }};")
    return "\n".join(l + ["P0(1) == P0(2)"])
for n, m, k in ((100, 200, 1), (200, 400, 8), (400, 800, 4)):
    row = []
    for cap in (False, True):
        with tempfile.NamedTemporaryFile("w", suffix=".gx") as f:
            f.write(prog(n, m, k, cap)); f.flush(); t = time.time()
            subprocess.run([sys.argv[1], "--check", f.name], capture_output=True)
            row.append(f"{time.time() - t:.2f}")
    print(n, m, k, *row)
