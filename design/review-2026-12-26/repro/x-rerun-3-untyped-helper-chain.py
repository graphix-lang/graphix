# A chain of helpers with an untyped parameter, each calling the one before it twice,
# checks in time 2^n in its length. (a variant of t-tvar-b-04, whose parameter is typed)
#
# Each call copies the callee's variables, and the parameter keeps every copy as a bound:
#   let g0 = |x| x;
#   let g1 = |x| { g0(x); g0(x) };   // fn(x: '_1 within '_2 & '_3) -> '_3
#   let g2 = |x| { g1(x); g1(x) };   // seven variables, then fifteen, ..
# `Solving::contract_passthrough` drops a cell between exactly one below and one above, so
# it keeps '_2, which the signature does not name and nothing asks anything of.
#
# Run:      python3 x-rerun-3-untyped-helper-chain.py [path to graphix]
# Expected: every row about the time of an empty program (0.14 s in the debug build at
#           0ea245d8e), as the rows with a written parameter type are
# Observed: sum of two    n=10 0.19 s, 12 0.30 s, 14 0.82 s, 16 3.45 s (18: 15 s)
#           one dropped   n=14 0.37 s, 16 1.24 s, 18 5.59 s
#           four in a tuple n=6 0.18 s, 7 0.30 s, 8 0.92 s (four local lets: 8 2.9 s)
#           with `x: i64` or a declared variable: 0.13-0.15 s at every n
import os, subprocess, sys, tempfile, time
BIN = sys.argv[1] if len(sys.argv) > 1 else "/home/eric/tmp/review-2026-12-26/bin/graphix"
DECL = "'a: Number + Singleton |x: 'a| -> 'a"
SHAPES = {
    # name: (parameter, body over the helper before it, depths)
    "sum of two, x untyped ": ("|x|", "g{p}(x) + g{p}(x)", (8, 10, 12, 14, 16)),
    "one dropped, x untyped": ("|x|", "{{ g{p}(x); g{p}(x) }}", (8, 12, 14, 16, 18)),
    "four in a tuple       ": ("|x|", "(g{p}(x), g{p}(x), g{p}(x), g{p}(x))", (4, 5, 6, 7, 8)),
    "sum of two, x: i64    ": ("|x: i64|", "g{p}(x) + g{p}(x)", (8, 16, 18)),
    "sum of two, declared  ": (DECL, "g{p}(x) + g{p}(x)", (8, 16, 18)),
}
with tempfile.TemporaryDirectory() as d:
    for name, (param, body, depths) in SHAPES.items():
        for n in depths:
            p = os.path.join(d, "p.gx")
            with open(p, "w") as f:
                f.write(f"let g0 = {param} x;\n")
                for i in range(1, n + 1):
                    f.write(f"let g{i} = {param} {body.format(p=i - 1)};\n")
                f.write("0\n")
            t = time.monotonic()
            r = subprocess.run(["timeout", "-s", "KILL", "60", BIN, "--no-cache", "--check", p],
                               capture_output=True)
            print(f"{name}  n={n}: {time.monotonic() - t:.2f} s, exit {r.returncode}", flush=True)
