#!/usr/bin/env python3
# head_fits measures the first line of a `select` only where nothing wraps it:
# behind `$`, `?`, `.f` or a prefix operator it guesses. The guess lets the
# printer hug a line past the width, and makes it lay a body out twice at every
# level, so the time doubles with each level of nesting.
# Command: timeout -s KILL 120 python3 t-print-head-behind-postfix.py
# Expected: the call's layout fits 90 columns with `$` as it does without, and
#   the nested selects format in about 0.01 s with `$` as they do without.
# Observed: with `$` the first line is 93 columns; nested at --indent 2 the
#   time doubles a level (depth 14: 0.1 s, 16: 0.35 s, 18: 1.4 s, 20: 5.5 s).
#   A zero-argument lambda with a long return type grows too, until its
#   indentation passes the width.
import os, subprocess, time
G = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/graphix")

def fmt(src, *args, limit=30):
    t = time.time()
    try:
        out = subprocess.run([G, "fmt", *args], input=src, text=True,
                             capture_output=True, timeout=limit)
        return time.time() - t, out.stdout
    except subprocess.TimeoutExpired:
        return limit, "TIMEOUT"

a = "a" * 60
for suffix in ["", "$"]:
    _, out = fmt(f"some_function_name_long(select {a} {{ `Foo => 1, _ => 222222222222222 }}{suffix})\n")
    print(f"suffix {suffix!r}: widest line {max(map(len, out.splitlines()))}")

def nest(wrap, depth):
    src = "0"
    for _ in range(depth):
        src = wrap.replace("@", src)
    return f"let r = {src};\nr\n"

long = "a" * 95
shapes = {
    "select": f"select {long} {{ _ => @ }}",
    "select$": f"select {long} {{ _ => @ }}$",
    "|| -> T": f"{{ let z = || -> {long.upper()} {{ 1; @ }}; 1 }}",
}
for name, wrap in shapes.items():
    for depth in [12, 14, 16, 18, 20]:
        t, _ = fmt(nest(wrap, depth), "--indent", "2")
        print(f"{name:8} depth {depth}: {t:.2f} s", flush=True)
