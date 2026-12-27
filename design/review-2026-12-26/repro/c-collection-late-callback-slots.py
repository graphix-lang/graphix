#!/usr/bin/env python3
# A collection whose callback has no value when it first runs builds a node graph
# for every element and keeps them, though the callback that arrives is pure.
#
# command: python3 c-collection-late-callback-slots.py
# expected: about the same cost whether the callback is there at the start or 50 ms later.
# observed (debug binary, 100,000 elements):
#   map,  at the start:  95 MB, 0.5 s     map,  50 ms late: 633 MB, 5.7 s
#   fold, at the start:  92 MB, 0.7 s     fold, 50 ms late: 884 MB, 9.9 s
import os, resource, subprocess, sys, tempfile, time
BIN = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/graphix")
SRC = """
let a = array::init(100000, |j| "row [j]");
let mode = {mode};
let pat = "9+";
{rest}
sys::exit(sys::time::after_idle(duration:300.ms, 0));
"done [r]"
"""
MODES = {"at the start": 'cast<i64>("1")$', "50 ms late": "sys::time::after_idle(duration:50.ms, 1)"}
OPS = {
    "map": """let f = select mode { 1 => |s: string| re::is_match(#pat, s)$, _ => |s: string| false };
let r = array::len(array::map(a, f));""",
    "fold": """let f = select mode {
  1 => |n: i64, s: string| select re::is_match(#pat, s)$ { true => n + 1, false => n },
  _ => |n: i64, s: string| n
};
let r = array::fold(a, 0, f);""",
}
if len(sys.argv) == 3:
    t = time.time()
    p = subprocess.run(["timeout", "-s", "KILL", "60", BIN, "--no-cache", sys.argv[1]],
                       stdout=subprocess.DEVNULL)
    mb = resource.getrusage(resource.RUSAGE_CHILDREN).ru_maxrss // 1024
    print(f"{sys.argv[2]}: exit {p.returncode}, {mb} MB, {time.time() - t:.1f} s")
else:
    for op, rest in OPS.items():
        for when, mode in MODES.items():
            with tempfile.NamedTemporaryFile("w", suffix=".gx") as f:
                f.write(SRC.format(mode=mode, rest=rest)); f.flush()
                subprocess.run([sys.executable, __file__, f.name, f"{op}, {when}"])
