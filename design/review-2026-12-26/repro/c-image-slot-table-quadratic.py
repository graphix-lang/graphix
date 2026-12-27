#!/usr/bin/env python3
"""A collection's kernel table is written once per nested collection call.

`k` collection calls inside one collection callback share one table of at
least `k` entries in memory; the program image writes the whole table at each
of them, and a warm start decodes `k` copies.

Command:  GRAPHIX=<path to graphix> python3 c-image-slot-table-quadratic.py

Expected: image size and warm run time grow with the program, as they do for
          the same body in a plain function (`flat`).
Observed (debug build, `heap` is the image's instance section):
    k=100 flat heap     61398  warm 118 ms   nest heap    633523  warm 126 ms
    k=200 flat heap    122699  warm 112 ms   nest heap   2407024  warm 210 ms
    k=400 flat heap    251945  warm 118 ms   nest heap   9380655  warm 378 ms
    k=800 flat heap    508901  warm 163 ms   nest heap  37006423  warm 725 ms
"""
import os, re, shutil, subprocess, tempfile, time

G = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/graphix")


def program(k, nest):
    body = [
        f"  let v{i} = array::map(xs, |y| {{ let mut c = 0; c <- y ~ c + {i}; y * x + c }});"
        for i in range(k)
    ]
    body = "\n".join(body + ["  array::len(v0)"])
    call = f"array::map([1], |x| {{\n{body}\n}})" if nest else f"let f = |x: i64| {{\n{body}\n}};\n[f(1)]"
    return f"let xs = [1];\nsys::exit(sys::time::after_idle(duration:60.ms, 0));\n{call}\n"


d = tempfile.mkdtemp(prefix="c-image-slot.")
env = dict(os.environ, XDG_CACHE_HOME=d + "/xdg", RUST_LOG="info")
try:
    for k in (100, 200, 400, 800):
        row = [f"k={k}"]
        for nest in (False, True):
            f = f"{d}/{'nest' if nest else 'flat'}{k}.gx"
            open(f, "w").write(program(k, nest))
            r = subprocess.run([G, "--warm", f], env=env, capture_output=True, text=True, timeout=150)
            heap = re.findall(r"heap (\d+)", r.stderr + r.stdout)[-1]
            quiet = dict(env, RUST_LOG="error")
            best = 1e9
            for _ in range(3):
                t = time.time()
                subprocess.run([G, f], env=quiet, capture_output=True, timeout=150)
                best = min(best, time.time() - t)
            row.append(f"{'nest' if nest else 'flat'} heap {heap:>9}  warm {best * 1000:4.0f} ms")
        print("  ".join(row))
finally:
    shutil.rmtree(d)
