# A function handed to a higher-order call costs 2^depth to build, where depth is how
# many layers of helper functions lie under it: no recursion, one call site.
#
# `CallSite::fn_arg_identity` takes `fn_def_fingerprint` of the argument, which walks every
# function it captures, transitively, and keeps no result, so a helper two others use is
# walked once for each path that reaches it.
#
# Run:      python3 x-recursion-fingerprint-exponential.py [path to graphix]
# Expected: `passed` costs what `not passed` does
# Observed: (0ea245d8e, debug build, --no-fusion) not passed 0.3 s at every depth;
#           passed 20: 0.6 s  22: 1.4 s  24: 5.2 s  26: 19.0 s
import os, subprocess, sys, tempfile, time

BIN = sys.argv[1] if len(sys.argv) > 1 else "/home/eric/tmp/review-2026-12-26/bin/graphix"


def run(depth, passed):
    src = ["let a0 = |x: i64| -> i64 x + 1;", "let b0 = |x: i64| -> i64 x + 2;"]
    for i in range(1, depth + 1):
        for name in "ab":
            src.append(
                f"let {name}{i} = |x: i64| -> i64 select x {{ 0 => a{i-1}(x), _ => b{i-1}(x) }};"
            )
    src += [
        "let app = |g: fn(x: i64) -> i64, x: i64| -> i64 x;",
        f"let r = app({f'a{depth}' if passed else '|x: i64| x'}, 3);",
        "sys::exit(sys::time::after_idle(duration:100.ms, r) ~ 0);",
        "r",
    ]
    with tempfile.TemporaryDirectory() as d:
        p = os.path.join(d, "p.gx")
        with open(p, "w") as h:
            h.write("\n".join(src))
        t = time.time()
        r = subprocess.run(
            ["timeout", "-s", "KILL", "60", BIN, "--no-cache", "--no-fusion", p],
            capture_output=True, text=True,
        )
        return f"{time.time() - t:.1f} s" + ("" if r.returncode == 0 else f" (exit {r.returncode})")


for name, passed in [("not passed", False), ("passed", True)]:
    print(name, *(f"{d}: {run(d, passed)}" for d in (20, 22, 24, 26)), sep="  ", flush=True)
