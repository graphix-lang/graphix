# The inferred type of a generic function doubles at each level of helpers.
#
# A generic function whose select calls the helper below it in each of its arms
# (no return type written) gets one copy of the helper's result type per arm:
#   g1: fn(y: 'b, ..) -> [('b1, i64), ('b2, i64)]   'b1 and 'b2 each only `above 'b`
# so ARMS^LEVELS members reach the last one's type, and `--check` compares them
# all. With the result written (`-> ('b, i64)`) the same file checks at once.
#
# Run:      python3 c-lambda-a-inferred-return-doubles.py [path to graphix]
#           (each check is killed after 60 s)
# Expected: every line takes about the time of an empty program (0.15 s in the
#           debug build at 0ea245d8e), as the `written` ones do.
# Observed: 2 arms:  10 levels 0.5 s, 12 levels 3.4 s, 13 levels 12 s,
#                    14 levels 45 s
#           8 arms:  3 levels 0.2 s, 4 levels 2.1 s, 5 levels (six one-line
#                    functions) killed at 60 s (run with --long)
#           written: 0.2 s at 2 x 16 and at 8 x 5
import os
import subprocess
import sys
import tempfile
import time

BIN = sys.argv[1] if len(sys.argv) > 1 else "graphix"


def program(arms, levels, written):
    p, r = ("y: 'b", " -> ('b, i64)") if written else ("y", "")
    out = [f"let g0 = |{p}, k: i64|{r} (y, k);"]
    for i in range(1, levels + 1):
        body = ", ".join(
            f"{j if j < arms - 1 else '_'} => g{i - 1}(y, k + {j})" for j in range(arms)
        )
        out.append(f"let g{i} = |{p}, k: i64|{r} select k {{ {body} }};")
    out.append(f'g{levels}("s", 1)')
    return "\n".join(out) + "\n"


def check(arms, levels, written):
    with tempfile.TemporaryDirectory() as d:
        f = os.path.join(d, "p.gx")
        with open(f, "w") as h:
            h.write(program(arms, levels, written))
        t = time.time()
        cmd = ["timeout", "-s", "KILL", "60", BIN, "--no-cache", "--check", f]
        rc = subprocess.run(cmd, capture_output=True).returncode
        kind = "written " if written else "inferred"
        print(f"{kind} {arms} arms {levels:2} levels: {time.time() - t:5.1f}s exit={rc}", flush=True)


for arms, levels in [(2, 10), (2, 12), (2, 13), (2, 14), (8, 3), (8, 4)]:
    check(arms, levels, False)
for arms, levels in [(2, 16), (8, 5)]:
    check(arms, levels, True)
if "--long" in sys.argv:
    check(8, 5, False)
