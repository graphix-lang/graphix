#!/usr/bin/env python3
"""The split budget is not consulted for a nested product or a written test

timeout -s KILL 180 python3 t-narrow-a-split-budget.py

Times `graphix --check` on a select whose arms each test k of n two-valued
components, written three ways: over the tuple itself, over the tuple as one
part of a pair, and over a tuple with written type tests.

expected: the three grow alike, since SPLIT_BUDGET bounds what a remainder
  splits into
observed (debug build):
  bool tuple, 20 parts, 6 tested, 40 arms:  top level 0.2 s, in a pair 20 s
  variant tuple, 16 parts, 5 tested, 20 arms:  patterns 3.5 s, tests 27 s
"""
import os, random, subprocess, tempfile, time

B = "/home/eric/tmp/review-2026-12-26/bin/graphix"


def program(n, arms, k, mode):
    r = random.Random(1)
    vals, any_ = (("true", "false"), "bool")
    if mode in ("variant", "test"):
        vals, any_ = (("`A", "`B"), "[`A, `B]")
    ty = "(" + ", ".join([any_] * n) + ")"
    blank = any_ if mode == "test" else "_"
    out = []
    for i in range(arms):
        ix = set(r.sample(range(n), k))
        p = "(" + ", ".join(r.choice(vals) if j in ix else blank for j in range(n)) + ")"
        p = {"nested": f"({p}, _)", "test": f"{p} as _"}.get(mode, p)
        out.append(f"  {p} => {i},")
    if mode == "nested":
        ty = f"({ty}, i64)"
    return f"|x: {ty}| select x {{\n" + "\n".join(out) + "\n  _ => -1\n}\n"


path = os.path.join(tempfile.mkdtemp(), "p.gx")
for n, arms, k, mode in [
    (20, 10, 6, "flat"), (20, 20, 6, "flat"), (20, 40, 6, "flat"),
    (20, 10, 6, "nested"), (20, 20, 6, "nested"), (20, 40, 6, "nested"),
    (16, 10, 5, "variant"), (16, 20, 5, "variant"),
    (16, 10, 5, "test"), (16, 20, 5, "test"),
]:
    open(path, "w").write(program(n, arms, k, mode))
    t = time.time()
    p = subprocess.run(["timeout", "-s", "KILL", "60", B, "--no-cache", "--check", path],
                       capture_output=True)
    print(f"{mode:8} {n} parts {k} tested {arms:3} arms: {time.time() - t:6.2f} s, exit {p.returncode}", flush=True)
