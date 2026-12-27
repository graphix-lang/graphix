#!/usr/bin/env python3
"""The constant text of an interpolation stops a compiled parallel loop from scaling.

Command:  timeout -s KILL 170 python3 f-nodes-constant-part-contention.py <graphix binary>

Both programs keep the elements of a 200000 element array whose interpolated
string is long enough, in one compiled `array::filter`. The strings are built
of the same four numbers; one has text between them.

Expected: the two scale alike with the cores the program is given.
Observed (debug binary at 0ea245d8e, 16 core Ryzen 9950X3D2; ns an element):
              cores        1      2      4      8     16
          no text        139     77     48     34     31
          text           189    135    102     92    144
          Every element clones and drops the kernel's one interned copy of each
          piece of text, so every worker writes the same reference counts.
"""
import os, subprocess, sys, tempfile, time

G = sys.argv[1]
N = 200000


def run(string, cycles, cores):
    src = f"""
let f = |x: i64| -> i64 #[native] {{
  let a = array::filter(array::init({N}, |i| i), |i| str::len({string}) > 6);
  array::len(a) + x
}};
let x = array::iter(array::init({cycles}, |i| i));
let r = f(x);
sys::exit(filter(r, |v| x == {cycles - 1}) ~ 0);
0
"""
    with tempfile.NamedTemporaryFile("w", suffix=".gx") as f:
        f.write(src)
        f.flush()
        best = 1e9
        for _ in range(4):
            t = time.time()
            subprocess.run(["taskset", "-c", f"0-{cores - 1}", "timeout", "-s", "KILL", "60",
                            G, "--no-cache", f.name],
                           env=dict(os.environ, GRAPHIX_PAR="off" if cores == 1 else "auto"),
                           stdout=subprocess.DEVNULL, check=True)
            best = min(best, time.time() - t)
        return best


for name, string in (("no text", '"[i][x][i][x]"'), ("text", '"a [i] bc [x] de [i] fg [x]"')):
    for cores in (1, 2, 4, 8, 16):
        if cores > os.cpu_count():
            continue
        ns = (run(string, 11, cores) - run(string, 1, cores)) / (N * 10) * 1e9
        print(f"{name:8} {cores:2} cores {ns:6.0f} ns an element", flush=True)
