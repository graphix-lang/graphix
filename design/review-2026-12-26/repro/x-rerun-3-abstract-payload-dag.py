# A select that opens an abstract type over a value sharing its parts checks in time 2^n
# in the depth of the sharing. (a variant of t-cast-06: another walk of the same shape)
#
# `select::empty` memoizes the products it judges, but records nothing while it is
# under an abstract type's representation, so a shared payload is walked as a tree.
#
# Run:      python3 x-rerun-3-abstract-payload-dag.py [path to graphix]
# Expected: every row about the time of an empty program (0.14 s in the debug build
#           at 0ea245d8e), as the rows that match the bare tuple are
# Observed: W((a, b)): n=20 0.18 s, 22 0.29 s, 24 0.74 s, 26 2.56 s
#           (a, b):    0.13-0.15 s at every n
import os, subprocess, sys, tempfile, time
BIN = sys.argv[1] if len(sys.argv) > 1 else "/home/eric/tmp/review-2026-12-26/bin/graphix"
SEL = {
    "W((a, b)) => 1": "type W<'a> = Abstract<'a>;\nlet w = W(x);\nselect w { W((a, b)) => 1 }\n",
    "(a, b) => 1   ": "select x { (a, b) => 1 }\n",
}
with tempfile.TemporaryDirectory() as d:
    for name, tail in SEL.items():
        for n in (16, 20, 22, 24, 26):
            p = os.path.join(d, "p.gx")
            with open(p, "w") as f:
                f.write("let x = 1;\n" + "let x = (x, x);\n" * n + tail)
            t = time.monotonic()
            r = subprocess.run(["timeout", "-s", "KILL", "60", BIN, "--no-cache", "--check", p],
                               capture_output=True)
            print(f"{name}  n={n}: {time.monotonic() - t:.2f} s, exit {r.returncode}", flush=True)
