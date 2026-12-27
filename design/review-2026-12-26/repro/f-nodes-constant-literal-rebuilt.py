#!/usr/bin/env python3
"""A constant array, tuple, struct or tag literal is built again at every run of compiled code.

Command:  timeout -s KILL 170 python3 f-nodes-constant-literal-rebuilt.py <graphix binary>

Each program maps one expression over 5000 elements for 100 cycles, serially,
and prints the time an element takes over the same program run for one cycle.
A `literal` row writes a constant in the callback, the `captured` row below it
names the same constant bound outside the function.

Expected: the two rows of a pair cost about the same, as they do for a map
          literal, which `emit_map_new_node` interns once (`const_map`).
Observed (debug binary at 0ea245d8e, best of 3; ns an element):
          tag literal      127    tag captured      33
          array literal    167    array captured     ~0
          map literal       64    map captured       44
          style literal   1187    style captured    387
          tuple literal    273    tuple captured    116
"""
import os, subprocess, sys, tempfile, time

G = sys.argv[1]
N, C = 5000, 101
TABLE = "[0, 3, 2, 5, 0, 3, 5, 1, 4, 6, 2, 4]"
MAP = "{0 => 0, 1 => 3, 2 => 2, 3 => 5, 4 => 0, 5 => 3, 6 => 5, 7 => 1, 8 => 4, 9 => 6, 10 => 2, 11 => 4}"
STYLE = '{bg: "blue", bold: true, fg: "white", italic: false, pad: 2}'
T = "[`Red, `Green, `Blue]"
CASES = [
    ("tag literal", "", "select (i + x) % 3 { 0 => `Red, 1 => `Green, _ => `Blue }"),
    ("tag captured", f"let r: {T} = `Red; let g: {T} = `Green; let b: {T} = `Blue;",
     "select (i + x) % 3 { 0 => r, 1 => g, _ => b }"),
    ("array literal", "", TABLE + "[(i + x) % 12]$"),
    ("array captured", f"let t = {TABLE};", "t[(i + x) % 12]$"),
    ("map literal", "", MAP + "{(i + x) % 12}$"),
    ("map captured", f"let t = {MAP};", "t{(i + x) % 12}$"),
    ("style literal", "", f"{{style: {STYLE}, width: i + x}}"),
    ("style captured", f"let s = {STYLE};", "{style: s, width: i + x}"),
    ("tuple literal", "", "((1.0, 2.0, 3.0), i + x)"),
    ("tuple captured", "let t = (1.0, 2.0, 3.0);", "(t, i + x)"),
]


def run(outer, body, cycles):
    src = f"""{outer}
let f = |x: i64| -> i64 #[native] {{
  let a = array::init({N}, |i| {body});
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
        for _ in range(3):
            t = time.time()
            subprocess.run(["timeout", "-s", "KILL", "60", G, "--no-cache", f.name],
                           env=dict(os.environ, GRAPHIX_PAR="off"),
                           stdout=subprocess.DEVNULL, check=True)
            best = min(best, time.time() - t)
        return best


for name, outer, body in CASES:
    d = run(outer, body, C) - run(outer, body, 1)
    print(f"{name:16} {d / (N * (C - 1)) * 1e9:6.0f} ns an element")
