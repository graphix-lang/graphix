# A recursion that wraps its function argument (`f(n - 1, |x| g(x) + 1)`) costs about
# depth^2.5 to build, whether or not the wrapped function is ever called.
#
# Every bind and every call site elaborated in it takes `CallSite::fn_arg_identity`,
# whose `fn_def_fingerprint` walks the whole chain of functions the argument captures,
# searching its cycle stack linearly at each link. With fusion on, `BoundKey` lists the
# same chain again (`collect_captured_callees`), so no depth finds another's kernels.
#
# Run:      python3 x-recursion-closure-chain-cubic.py [path to graphix]
# Expected: the `wrapped` row grows with the depth, as `not captured` does
# Observed: (0ea245d8e, debug build, --no-fusion)
#           not captured  1000 0.4 s   2000 0.5 s   4000 0.7 s   8000 0.8 s
#           wrapped       1000 0.6 s   2000 1.3 s   4000 5.3 s   8000 27.9 s
#           called too, fusion on:  1000 1.4 s, 2000 3.5 s, 4000 13.0 s
import os, subprocess, sys, tempfile, time

BIN = sys.argv[1] if len(sys.argv) > 1 else "/home/eric/tmp/review-2026-12-26/bin/graphix"


def run(depth, arg, base, flags):
    src = f"""let rec f = |n: i64, g: fn(x: i64) -> i64| -> i64 select n {{
    0 => {base},
    _ => f(n - 1, {arg})
}};
let r = f({depth}, |x: i64| x);
sys::exit(sys::time::after_idle(duration:200.ms, r) ~ 0);
r
"""
    with tempfile.TemporaryDirectory() as d:
        p = os.path.join(d, "p.gx")
        with open(p, "w") as h:
            h.write(src)
        t = time.time()
        r = subprocess.run(
            ["timeout", "-s", "KILL", "90", BIN, "--no-cache", *flags, p],
            capture_output=True, text=True,
        )
        return f"{time.time() - t:.1f} s" + ("" if r.returncode == 0 else f" (exit {r.returncode})")


for name, arg, base, flags, depths in [
    ("not captured", "|x: i64| x + 1", "0", ["--no-fusion"], (1000, 2000, 4000, 8000)),
    ("wrapped", "|x: i64| g(x) + 1", "0", ["--no-fusion"], (1000, 2000, 4000, 8000)),
    ("wrapped and called, fused", "|x: i64| g(x) + 1", "g(0)", [], (1000, 2000, 4000)),
]:
    print(name, *(f"{d}: {run(d, arg, base, flags)}" for d in depths), sep="  ", flush=True)
