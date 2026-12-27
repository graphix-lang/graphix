# A call to an inner generic that uses the enclosing function's variable loses
# the copies the check fixed, and its instance is solved a second time.
#
# DefTable::unskolemize / unskolemized_memo rewrite every row of a definition's
# table but not the slot addresses that key `copies`, so once the inner scheme's
# graph is rewritten (it holds the enclosing `'a`) call_copies answers with
# addresses no signature holds and InstanceTypes::copied returns None.
#
# An instance built from its copies enters the InstanceCheck phase once, one that
# is solved again enters it twice (GXLambda::new, then its check), so
# GRAPHIX_PROFILE=1 counts them.
#
# Run:      python3 c-lambda-a-stale-call-copies.py [path to graphix]
# Expected: the two programs, which differ only in `(y, 1)` and `(y, x)`, enter
#           InstanceCheck equally often.
# Observed: (0ea245d8e, debug)
#           g ignores x: 2 calls to f + 800 to g: InstanceCheck entered 806 times, 10 ms
#           g uses x:    2 calls to f + 800 to g: InstanceCheck entered 1606 times, 95 ms
import os
import re
import subprocess
import sys
import tempfile

BIN = sys.argv[1] if len(sys.argv) > 1 else "graphix"
N = 400


def profile(src):
    with tempfile.TemporaryDirectory() as d:
        f = os.path.join(d, "p.gx")
        with open(f, "w") as h:
            h.write(src)
        cmd = ["timeout", "-s", "KILL", "60", BIN, "--no-cache", "--expand", f]
        env = dict(os.environ, GRAPHIX_PROFILE="1")
        err = subprocess.run(cmd, capture_output=True, text=True, env=env).stderr
    calls = ns = 0
    for l in err.split("\n"):
        if l.startswith("PROFILE phase=InstanceCheck "):
            for k in ("calls", "task_calls"):
                calls += int(re.search(rf" {k}=(\d+)", l)[1])
            for k in ("self_ns", "task_ns"):
                ns += int(re.search(rf" {k}=(\d+)", l)[1])
    return calls, ns


def program(body):
    calls = ", ".join(f"g({i})" for i in range(N))
    return f"let f = |x: 'a| {{ let g = |y: 'b| {body}; (x, {calls}) }};\n(f(true), f(\"s\"))\n"


base = profile("1\n")
for name, body in [("g ignores x", "(y, 1)"), ("g uses x", "(y, x)")]:
    calls, ns = profile(program(body))
    print(f"{name}: InstanceCheck entered {calls - base[0]} times, {(ns - base[1]) / 1e6:.1f} ms")
