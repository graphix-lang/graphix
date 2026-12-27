#!/usr/bin/env python3
"""An interpolation of n calls compiles to code quadratic in n.

Command:  timeout -s KILL 170 python3 f-nodes-held-parts-abort-quadratic.py <graphix binary>

`inline` interpolates n calls of a string function in one string; `named`
binds each call's result with `let` first and interpolates the names. Both
make the same n calls and the same string.

Expected: both build in time about linear in n: `emit_pending_abort` drops the
          named strings through one ladder of blocks every abort shares.
Observed (debug binary at 0ea245d8e): the held parts of `inline` are dropped
          by code of their own at each call's abort, so the Link phase (the
          machine code) takes four times as long for twice the parts:
              n      inline     named
             100      58 ms     15 ms
             200     226 ms     32 ms
             400     839 ms     49 ms
             800    3465 ms    115 ms
"""
import os, re, subprocess, sys, tempfile

G = sys.argv[1]


def link_ms(n, inline):
    if inline:
        body = '"' + " ".join(f"[g(x + {i})]" for i in range(n)) + '"'
        body = f"let r = {body}; r"
    else:
        body = "".join(f"let v{i} = g(x + {i}); " for i in range(n))
        body += '"' + " ".join(f"[v{i}]" for i in range(n)) + '"'
    src = f"""let g = |v: i64| -> string "<[v]>";
let f = |x: i64| -> string #[native] {{ {body} }};
let r = f(1);
sys::exit(sys::time::after_idle(duration:10.ms, 0));
str::len(r)
"""
    with tempfile.NamedTemporaryFile("w", suffix=".gx") as f:
        f.write(src)
        f.flush()
        out = subprocess.run(["timeout", "-s", "KILL", "60", G, "--no-cache", f.name],
                             env=dict(os.environ, GRAPHIX_PROFILE="1"),
                             capture_output=True, text=True, check=True)
    return sum(int(ns) for ns in re.findall(r"phase=Link .*? self_ns=(\d+)",
                                            out.stdout + out.stderr)) / 1e6


for n in (100, 200, 400, 800):
    print(f"n={n:4}  inline {link_ms(n, True):6.0f} ms   named {link_ms(n, False):6.0f} ms")
