#!/usr/bin/env python3
# The shared pure runner runs a cached builtin again for every element when any
# capture of the callback fires.
#
# command: python3 c-collection-runner-reruns-cached.py
# Both programs sort 200 arrays of 2,000 and compare each group's id with a cursor
# that moves 60 times. "shared" takes the PureRunner; "slots" adds a counter to the
# callback, which gives each element a node graph of its own.
# expected: the cursor's fire runs no sort (design/strict_fusion.md, the book's
#           functions/recursion.md: a cached builtin keeps its last result while its
#           own arguments stand stale), so both take about as long.
# observed (debug binary, GRAPHIX_PAR=off): shared 2.3 s at 60 moves, 8.4 s at 240;
#           slots 0.2 s and 0.3 s.
import os, subprocess, tempfile, time
BIN = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/graphix")
SRC = """
type Group = {{id: i64, members: Array<i64>}};
let mut cursor = 0;
cursor <- select cursor {{ k if k < {n} => k + 1, _ => never() }};
let groups: Array<Group> =
  array::init(200, |id| {{id, members: array::init(2000, |j| (j * 7919 + id) % 10007)}});
let view = array::map(groups, |g| {cb});
sys::exit(select cursor {{ {n} => 0, _ => never() }});
array::len(view)
"""
BODY = "(array::sort(g.members), g.id == cursor)"
CBS = {"shared": BODY, "slots": "{ let mut n = 0; n <- g ~ n + 1; " + BODY + " }"}
for n in (60, 240):
    for name, cb in CBS.items():
        with tempfile.NamedTemporaryFile("w", suffix=".gx") as f:
            f.write(SRC.format(n=n, cb=cb)); f.flush()
            t = time.time()
            p = subprocess.run(["timeout", "-s", "KILL", "60", BIN, "--no-cache", f.name],
                               env={**os.environ, "GRAPHIX_PAR": "off"},
                               stdout=subprocess.DEVNULL)
            print(f"{n} moves, {name}: exit {p.returncode}, {time.time() - t:.1f} s")
