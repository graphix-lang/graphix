#!/usr/bin/env python3
# Title: Unbounded memory leak of deleted ByRef cells (chainless &mut and live-binding mirror cells)
# Command: timeout -s KILL 60 python3 design/review-2026-12-12/repro/t-rep-byref-cell-cycle-leak.py
# Expected: Both chainless &mut self-cycles and mirror-cell cycles over live outer bindings collect like the named-binding control (flat peak RSS ~95 MB).
# Observed: Named-binding control stays ~95 MB, while chainless &mut leaks to ~287 MB and mirror-cell over live outer variable leaks to ~359 MB in 600 cycles.

import os
import subprocess
import sys
import tempfile

BIN_DIR = os.environ.get("GRAPHIX_BIN_DIR", "/tmp/review-2026-12-12/bin")
GRAPHIX = os.path.join(BIN_DIR, "graphix")

PROGRAMS = {
    "named_bind_control": """\
type SelfBind = {me: [&SelfBind, null], buf: Array<i64>};
let n = 0;
n <- select n { k if k < 600 => k + 1, _ => never() };
let src = select (n / 3) % 2 { 0 => [1, 2], _ => [] };
let out = array::map(src, |k| {
    let x: SelfBind = {me: null, buf: []};
    x <- {me: &x, buf: array::init(65536, |j| k + j)};
    k
});
let done = select n { 600 => 0, _ => never() };
sys::exit(done);
array::len(out)
""",
    "chainless_mut_leak": """\
type SelfCell = [null, {me: &mut SelfCell, buf: Array<i64>}];
let n = 0;
n <- select n { k if k < 600 => k + 1, _ => never() };
let src = select (n / 3) % 2 { 0 => [1, 2], _ => [] };
let out = array::map(src, |k| {
    let r: &mut SelfCell = &mut null;
    *r <- {me: r, buf: array::init(65536, |j| k + j)};
    k
});
let done = select n { 600 => 0, _ => never() };
sys::exit(done);
array::len(out)
""",
    "mirror_cell_leak": """\
type Node = {me: [&Node, null], buf: Array<i64>};
let x: Node = {me: null, buf: []};
let n = 0;
n <- select n { k if k < 600 => k + 1, _ => never() };
let src = select (n / 3) % 2 { 0 => [1, 2], _ => [] };
let out = array::map(src, |k| {
    let r = &x;
    x <- k ~ {me: r, buf: array::init(65536, |j| k + j)};
    k
});
x <- select (n / 3) % 2 { 1 => {me: null, buf: []}, _ => never() };
let done = select n { 600 => 0, _ => never() };
sys::exit(done);
array::len(out)
""",
}


def run_case(name: str, src: str) -> float:
    with tempfile.NamedTemporaryFile("w", suffix=".gx", delete=False) as f:
        f.write(src)
        path = f.name
    try:
        p = subprocess.Popen(
            [GRAPHIX, "--no-cache", path],
            stdout=subprocess.DEVNULL,
            stderr=subprocess.PIPE,
            text=True,
        )
        _, status, rusage = os.wait4(p.pid, 0)
        rc = os.waitstatus_to_exitcode(status)
        err = p.stderr.read().strip()
        rss_mb = rusage.ru_maxrss / 1024.0
        print(f"{name}: exit={rc} maxrss_mb={rss_mb:.1f}" + (f" stderr={err}" if err else ""))
        assert rc == 0, f"{name} failed with exit {rc}: {err}"
        return rss_mb
    finally:
        os.unlink(path)


def main() -> int:
    rss = {name: run_case(name, src) for name, src in PROGRAMS.items()}
    leaked = (
        rss["chainless_mut_leak"] > rss["named_bind_control"] + 100.0
        and rss["mirror_cell_leak"] > rss["named_bind_control"] + 100.0
    )
    print(f"LEAK_CONFIRMED={leaked}")
    return 0 if leaked else 1


if __name__ == "__main__":
    sys.exit(main())
