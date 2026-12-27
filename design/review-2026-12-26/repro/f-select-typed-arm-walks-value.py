#!/usr/bin/env python3
# f-select: a fused select arm with a written type (`Array<i64> as a`) walks the
# whole value to test it; the node-walk tests its outermost shape.
#
# Command: timeout -s KILL 170 python3 f-select-typed-arm-walks-value.py <graphix binary>
# Expected: fused time grows linearly with n, like --no-fusion, and is not above it.
# Observed (debug binary), n = 8000 / 16000 / 32000, fused then --no-fusion:
#   array   0.54 1.69 6.50   | 0.19 0.19 0.24
#   variant 0.54 1.75 6.45   | 0.17 0.19 0.22
#   list    0.48 1.55 6.15   | 0.66 1.27 2.49
#   tree lookup (n = 1000 / 2000 / 4000) 0.45 1.36 5.03; with the arm written
#   `{l, r, v} =>`, no type, 0.14 0.15 0.16.
import os, subprocess, sys, tempfile, time
G = sys.argv[1]
END = "sys::exit(sys::time::after_idle(duration:1.ms, 0));\nr\n"

def array(n):
    return f'''type Col = [Array<i64>, string];
let xs: Array<i64> = array::init({n}, |i| i);
let at = |c: Col, i: i64| -> i64 select c {{ string as s => str::len(s), Array<i64> as a => a[i]$ }};
let r = array::fold(array::init({n}, |i| i), 0, |acc, i| acc + at(xs, i));
''' + END

def variant(n):
    return f'''type V = [`Rows(Array<i64>), `Msg(string)];
let xs: Array<i64> = array::init({n}, |i| i);
let at = |c: V, i: i64| -> i64 select c {{
    `Msg(string) as `Msg(s) => str::len(s),
    `Rows(Array<i64>) as `Rows(a) => a[i]$
}};
let v = `Rows(xs);
let r = array::fold(array::init({n}, |i| i), 0, |acc, i| acc + at(v, i));
''' + END

def lst(n):
    return f'''type V = [List<i64>, string];
let xs: List<i64> = list::init({n}, |i| i);
let rec sum = |s: V, acc: i64| -> i64 select s {{
    string as _ => acc,
    List<i64> as l => select l {{ [<>] => acc, [<h, t..>] => sum(t, acc + h) }}
}};
let r = sum(xs, 0);
''' + END

def tree(arms):
    return lambda n: f'''type Tree = [{{l: Tree, r: Tree, v: i64}}, null];
let rec build = |lo: i64, hi: i64| -> Tree select lo >= hi {{
    true => null,
    false => {{ let m = (lo + hi) / 2; {{l: build(lo, m), r: build(m + 1, hi), v: m}} }}
}};
let rec get = |t: Tree, k: i64| -> i64 select t {{
    {arms} => select k {{ k if k == v => v, k if k < v => get(l, k), k => get(r, k) }}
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
    ("array", array, (8000, 16000, 32000)),
    ("variant", variant, (8000, 16000, 32000)),
    ("list", lst, (8000, 16000, 32000)),
    ("tree, typed arm", tree("null as _ => 0, {l: Tree, r: Tree, v: i64} as {l, r, v}"), (1000, 2000, 4000)),
    ("tree, untyped arm", tree("null => 0, {l, r, v}"), (1000, 2000, 4000)),
]:
    fused = [run(prog(n)) for n in ns]
    walk = [run(prog(n), "--no-fusion") for n in ns]
    print(f"{name:18} n={ns} fused {fused} node-walk {walk}")
