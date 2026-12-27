# Title: x-typecheck-patterns-07 still reproduces: a select whose arms each test two nullable fields costs 4x per arm, then +3 s per arm
# Command: timeout -s KILL 170 python3 x-rerun-1-select-independent-nullable-arms.py
# Expected: flat (0.14 s, all startup), as with one field per arm
# Observed (debug build): 2 fields per arm n=6 0.16 s, 8 0.33 s, 9 0.9 s, 10 3.4 s, 12 9 s, 14 16 s, 18 33 s; 1 field per arm 0.14 s at every n
import os, subprocess, time
B = os.environ.get("GX", "/home/eric/tmp/review-2026-12-26/bin/graphix")
W = os.environ.get("WORK", "/home/eric/tmp/review-2026-12-26/work/x-rerun-1")
def prog(n, k):
    s = "type S = {" + ", ".join(f"f{i:02d}: [i64, null]" for i in range(n * k)) + "};\n"
    s += "let f = |s: S| select s {\n"
    for i in range(n):
        s += "    {" + ", ".join(f"f{i*k+j:02d}: null" for j in range(k)) + f", ..}} => {i},\n"
    return s + "    _ => -1\n};\nf\n"
for k, ns in ((1, (6, 12, 18)), (2, (6, 8, 9, 10, 11, 12, 14))):
    for n in ns:
        p = os.path.join(W, "arms.gx")
        open(p, "w").write(prog(n, k))
        t = time.monotonic()
        r = subprocess.run(["timeout", "-s", "KILL", "60", B, "--no-cache", "--check", p], capture_output=True)
        print(f"{k} field(s) per arm, {n} arms: exit={r.returncode} {time.monotonic()-t:.2f} s", flush=True)
