#!/usr/bin/env python3
# f-select: a fused array, tuple or struct pattern over a union PART of the
# scrutinee (`select (c, i) { ([], _) => .. }` over `([Array<i64>, null], i64)`)
# walks the whole part to test it; the node-walk tests its shape.
#
# Command: timeout -s KILL 170 python3 f-select-nested-union-walks-value.py <graphix binary>
# Expected: fused time grows linearly with n, like --no-fusion, and is not above it.
# Observed (debug binary), fused then --no-fusion:
#   pair  n = 8000 / 16000 / 32000   0.55 1.68 6.32  | 0.18 0.19 0.23
#   tree  n = 1000 / 2000 / 4000     0.46 1.36 5.09  (0.14 0.15 0.16 fused when the
#         select is over the tree alone instead of `(tree, key)`)
import os, subprocess, sys, tempfile, time
G = sys.argv[1]
END = "sys::exit(sys::time::after_idle(duration:1.ms, 0));\nr\n"

def pair(n):
    return f'''let xs: Array<i64> = array::init({n}, |i| i);
let at = |c: [Array<i64>, null], i: i64| -> i64 select (c, i) {{
    (null, _) => 0,
    ([], _) => 1,
    (a, i) => a[i]$
}};
let r = array::fold(array::init({n}, |i| i), 0, |acc, i| acc + at(xs, i));
''' + END

def tree(scrut, null, node):
    return lambda n: f'''type Tree = [{{l: Tree, r: Tree, v: i64}}, null];
let rec build = |lo: i64, hi: i64| -> Tree select lo >= hi {{
    true => null,
    false => {{ let m = (lo + hi) / 2; {{l: build(lo, m), r: build(m + 1, hi), v: m}} }}
}};
let rec get = |t: Tree, k: i64| -> i64 select {scrut} {{
    {null} => 0,
    {node} => select k {{ k if k == v => v, k if k < v => get(l, k), k => get(r, k) }}
}};
let t = build(0, {n});
let r = array::fold(array::init({n}, |i| i), 0, |acc, i| acc + get(t, i));
''' + END

def run(src, *flags):
    with tempfile.NamedTemporaryFile("w", suffix=".gx", delete=False) as f:
        f.write(src)
    t = time.time()
    p = subprocess.run(["timeout", "-s", "KILL", "60", G, "--no-cache", *flags, f.name],
                       capture_output=True, text=True)
    os.unlink(f.name)
    return f"{time.time() - t:.2f}s" + ("" if p.returncode == 0 else f"(exit {p.returncode})")

for name, prog, ns in [
    ("pair", pair, (8000, 16000, 32000)),
    ("tree over (t, k)", tree("(t, k)", "(null, _)", "({l, r, v}, k)"), (1000, 2000, 4000)),
    ("tree over t", tree("t", "null", "{l, r, v}"), (1000, 2000, 4000)),
]:
    fused = [run(prog(n)) for n in ns]
    walk = [run(prog(n), "--no-fusion") for n in ns]
    print(f"{name:18} n={ns} fused {fused} node-walk {walk}")
