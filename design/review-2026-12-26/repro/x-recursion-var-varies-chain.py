# A recursion through a function bound at run time (a `fresh` block, a closure in a
# `let mut`) that reads an enclosing activation's variable costs depth^2 to build.
#
# Each run-time bind analyzes the new instance (`analyze_bound_callee`), and `walk_body`
# asks `analysis::var_varies` about every outer variable the body reads. `var_varies`
# follows `bind_reads` from there with no memo: k is a facet of n, n is bound to the
# caller's k - 1, and so on, through every enclosing activation up to the root call.
#
# Run:      python3 x-recursion-var-varies-chain.py [path to graphix]
# Expected: every row grows with the depth, as the controls do
# Observed: (0ea245d8e, debug build, --no-fusion; depths 1000 2000 4000 8000)
#           controls          0.4 s  0.5 s  0.8 s   1.3 s
#           fresh             0.6 s  1.4 s  4.4 s  16.7 s
#           let mut, reads k  0.5 s  1.0 s  2.7 s   9.7 s
import os, subprocess, sys, tempfile, time

BIN = sys.argv[1] if len(sys.argv) > 1 else "/home/eric/tmp/review-2026-12-26/bin/graphix"


def run(depth, arm):
    src = f"""let rec f = |n: i64| -> i64 select n {{ 0 => 0, k => {arm} }};
let r = f({depth});
sys::exit(sys::time::after_idle(duration:100.ms, r) ~ 0);
r
"""
    with tempfile.TemporaryDirectory() as d:
        p = os.path.join(d, "p.gx")
        with open(p, "w") as h:
            h.write(src)
        t = time.time()
        r = subprocess.run(
            ["timeout", "-s", "KILL", "90", BIN, "--no-cache", "--no-fusion", p],
            capture_output=True, text=True,
        )
        assert r.returncode or r.stdout.strip() == str(depth), r.stdout
        return f"{time.time() - t:.1f} s" + ("" if r.returncode == 0 else f" (exit {r.returncode})")


for name, arm in [
    ("control: on     ", "on k { count(k) + f(k - 1) }"),
    ("control: let    ", "{ let g = |j: i64| -> i64 count(j) + f(k - 1); g(k) }"),
    ("control: let mut, reads its own j", "{ let mut g = |j: i64| -> i64 count(j) + f(j - 1); g(k) }"),
    ("fresh           ", "fresh k { count(k) + f(k - 1) }"),
    ("let mut, reads k", "{ let mut g = |j: i64| -> i64 count(j) + f(k - 1); g(k) }"),
]:
    print(name, *(f"{d}: {run(d, arm)}" for d in (1000, 2000, 4000, 8000)), sep="  ", flush=True)
