#!/usr/bin/env python3
# t-scheme: every lambda defined inside an instance of a generic function keeps
#   its own copy of the whole of that instance's variable map (OuterKnown::zonk),
#   so an instance's memory is quadratic in the lambdas the function holds
# command:  python3 t-scheme-nested-known-copies.py [path to graphix]
# expected: memory linear in the number of local lambdas, as with `x: i64, y: i64`
# observed (debug build, 20 calls, peak RSS): local lambdas 30 / 60 / 120:
#           generic 276 / 627 / 1838 MB, monomorphic 167 / 240 / 387 MB;
#           240 lambdas, 20 calls, generic: killed at a 6 GB limit;
#           one call, 200 / 400 / 800 lambdas: generic 338 / 969 / 3382 MB,
#           monomorphic 131 / 170 / 249 MB
import os, resource, subprocess, sys, tempfile
B = sys.argv[1] if len(sys.argv) > 1 else '/home/eric/tmp/review-2026-12-26/bin/graphix'
def prog(lambdas, generic, calls=20):
    x, y = ("'a: Any |x: 'a|", "|y|") if generic else ("|x: i64|", "|y: i64|")
    out = [f"let f = {x} {{"]
    for i in range(lambdas):
        out.append(f"  let g{i} = {y} {{ let a = (y, {i}); let b = [a, a];"
                   " let c = array::map(b, |q| (q.0, q.1 + 1)); (c, y, x) };")
    out.append("  (" + ", ".join(f"g{i}({i})" for i in range(lambdas)) + ")\n};")
    out += [f"let r{j} = f({j});" for j in range(calls)]
    return "\n".join(out + ["0\n"])
with tempfile.TemporaryDirectory() as d:
    for n, calls in ((30, 20), (60, 20), (120, 20), (200, 1), (400, 1), (800, 1)):
        for generic in (True, False):
            p = os.path.join(d, 'p.gx')
            open(p, 'w').write(prog(n, generic, calls))
            pid = os.fork()
            if pid == 0:
                r = subprocess.run(['timeout', '-s', 'KILL', '60', B, '--no-cache', '--expand', p],
                                   capture_output=True)
                mb = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss // 1024
                print(f"{n:4} lambdas  {calls:2} calls  {'generic' if generic else 'monomorphic':12} {mb} MB  rc {r.returncode}", flush=True)
                os._exit(0)
            os.waitpid(pid, 0)
