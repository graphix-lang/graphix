#!/usr/bin/env python3
"""Title: refusing a value whose type is a union of lookalike members costs
       arms^depth to word, for a message of a few hundred bytes
Command: python3 design/review-2026-12-26/repro/t-typ-print-lookalike-members-exp.py [GRAPHIX]
Expected: the check answers as fast as it does with no refusal (0.1 to 0.2 s).
Observed (0ea245d8e): two arms, n lines: n=18 0.23 s, 20 0.46 s, 22 1.42 s,
  24 5.2 s; eight arms: n=7 0.23 s, 8 0.9 s, 9 6 s, 10 48 s. The message is
  300 to 420 bytes. With no refusal n=24 (two arms) checks in 0.15 s.
"""
import os, subprocess, sys, tempfile, time

G = sys.argv[1] if len(sys.argv) > 1 else os.path.join(
    os.environ.get("GRAPHIX_BIN_DIR", "/home/eric/tmp/review-2026-12-26/bin"), "graphix")

def check(arms, n, tail):
    parts = ", ".join(
        f"{'_' if i == arms - 1 else i} => ({i}, id(x))" for i in range(arms))
    src = ('let c = 0;\nlet id = |v| v;\nlet x = "s";\n'
           + f"let x = select c {{ {parts} }};\n" * n + tail)
    with tempfile.TemporaryDirectory() as d:
        p = os.path.join(d, "p.gx")
        open(p, "w").write(src)
        t = time.time()
        r = subprocess.run(["timeout", "-s", "KILL", "60", G, "--no-cache", "--check", p],
                           capture_output=True)
        print(f"{arms} arms, {n:2} lines, {tail.strip()!r:20} {time.time() - t:6.2f} s "
              f"exit={r.returncode} {len(r.stdout + r.stderr)} bytes", flush=True)

for n in (18, 20, 22, 24):
    check(2, n, "let z: i64 = x; z\n")
check(2, 24, "x\n")
for n in (6, 7, 8, 9):
    check(8, n, "let z: i64 = x; z\n")
check(8, 9, "x\n")
