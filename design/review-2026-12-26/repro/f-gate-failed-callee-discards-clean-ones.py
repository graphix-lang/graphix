#!/usr/bin/env python3
# A region attempt that fails in a callee throws away every clean callee it had
# emitted, and each enclosing level emits them all again.
#
# Command: timeout -s KILL 180 python3 f-gate-failed-callee-discards-clean-ones.py
#
# Each program is `d` functions, each calling the next one down and 8 pure
# helpers of its own. `impure` has `count(x)` in the innermost function, `pure`
# has `x` there: no other difference, and the same number of functions.
#
# Expected: the Clif phase runs about once a function in both, since every
#   helper's body is the same whichever region reaches it.
# Observed (debug binary, commit 0ea245d8e): `pure` emits each function about
#   once at every depth; `impure` emits them again at every level, so its Clif
#   count grows with the square of the depth (ui_16: 2336 bodies for 144
#   functions; pure: 145), and the build time grows with it.
import os, re, subprocess, sys, tempfile, time

GRAPHIX = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/graphix")
HELPERS = 8

def program(depth, leaf):
    s = ""
    for i in range(depth):
        for j in range(HELPERS):
            s += (f"let p{i}_{j} = |x: i64, s: string| -> string {{ let a = x * {j} + 1; "
                  "let b = select a { n if n > 10 => n - 1, n => n + 1 }; let c = [a, b, x]; "
                  "let t = array::fold(c, 0, |acc, v| acc + v); \"[s] [a] [b] [t]\" };\n")
        inner = f"l{i-1}(x + 1)" if i else f"\"[{leaf}]\""
        s += (f"let l{i} = |x: i64| -> string {{ "
              + "".join(f"let h{j} = p{i}_{j}(x, \"a\"); " for j in range(HELPERS))
              + f"let n = {inner}; \"" + "".join(f"[h{j}]" for j in range(HELPERS)) + "[n]\" };\n")
    return s + f"l{depth-1}(1)"

def clif_calls(err):
    # one line, in the program's own compile: the packages emit nothing
    line = next(l for l in err.splitlines() if "phase=Clif " in l)
    return sum(int(n) for n in re.findall(r"\b(?:task_)?calls=(\d+)", line))

with tempfile.TemporaryDirectory() as d:
    for depth in (4, 8, 16, 32):
        for name, leaf in (("pure", "x"), ("impure", "count(x)")):
            path = os.path.join(d, f"{name}_{depth}.gx")
            open(path, "w").write(program(depth, leaf))
            t = time.time()
            r = subprocess.run(["timeout", "-s", "KILL", "120", GRAPHIX, "--no-cache", "--expand", path],
                               capture_output=True, text=True)
            took = time.time() - t
            p = subprocess.run(["timeout", "-s", "KILL", "120", GRAPHIX, "--no-cache", "--expand", path],
                               capture_output=True, text=True, env=dict(os.environ, GRAPHIX_PROFILE="1"))
            print(f"{name:6} depth {depth:2}: {depth * (HELPERS + 1):3} functions, "
                  f"{clif_calls(p.stderr)} Clif emissions, build {took:.2f}s, exit {r.returncode}", flush=True)
