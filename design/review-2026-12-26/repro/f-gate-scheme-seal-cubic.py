#!/usr/bin/env python3
# Closing a generic function is cubic in the arithmetic its result is made of:
# `frozen_slot` (graphix-types/src/typ/scheme.rs, `compute_frozen`) walks, for
# each slot, every slot that feeds it, looking each up in a linear `seen` list.
#
# Command: timeout -s KILL 180 python3 f-gate-scheme-seal-cubic.py
#
# Both programs are one function of n lets, `let a5 = a4 * 2 + a3`. The slow one
# leaves its return type to inference, the other writes `-> i64`.
#
# Expected: the check of both grows about linearly with n (stdlib alone 0.14 s).
# Observed (debug binary, commit 0ea245d8e), `--check`:
#   n    inferred  -> i64
#   100    0.24 s  0.14 s
#   200    0.84 s  0.15 s
#   300    2.33 s  0.16 s
#   400    5.15 s  0.15 s
import os, subprocess, tempfile, time

GRAPHIX = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/graphix")

def program(n, ret):
    lets = " ".join(f"let a{i} = a{i-1} * 2 + a{max(i-2, 0)};" for i in range(1, n))
    return f"let g = |x: i64|{ret} {{ let a0 = x; {lets} a{n-1} }};\ng(7)"

with tempfile.TemporaryDirectory() as d:
    for n in (100, 200, 300, 400):
        took = []
        for ret in ("", " -> i64"):
            path = os.path.join(d, "p.gx")
            open(path, "w").write(program(n, ret))
            t = time.time()
            r = subprocess.run(["timeout", "-s", "KILL", "60", GRAPHIX, "--no-cache", "--check", path])
            took.append(f"{time.time() - t:.2f}s (exit {r.returncode})")
        print(f"n {n}: inferred {took[0]}, -> i64 {took[1]}", flush=True)
