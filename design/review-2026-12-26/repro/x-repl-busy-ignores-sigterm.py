#!/usr/bin/env python3
# Title: a REPL waiting on a busy runtime hears neither SIGTERM nor SIGHUP
# Command: timeout -s KILL 100 python3 design/review-2026-12-26/repro/x-repl-busy-ignores-sigterm.py
# Expected: the process ends soon after the signal, as an idle REPL does.
# Observed: idle, it ends at once; with an input's cycle spinning it is still running 10 s after
#   either signal, and only SIGKILL ends it (closing the terminal leaves it spinning on a core).
import os, signal, subprocess, tempfile, time
G = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/real/graphix")
SPIN = "{ let rec f = |v: i64| -> i64 select v { i64:-1 => i64:0, _ => f(v + i64:1) }; f(i64:0) }"
def run(what, lines, sig, limit=10):
    with tempfile.TemporaryDirectory() as cache:
        p = subprocess.Popen(["prlimit", "--as=17179869184", "setpriv", "--pdeathsig", "KILL", G, "--no-netidx", "--no-init"],
            stdin=subprocess.PIPE, stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL, env={**os.environ, "XDG_CACHE_HOME": cache})
        time.sleep(2)
        for l in lines: p.stdin.write(l.encode() + b"\n"); p.stdin.flush(); time.sleep(0.7)
        t = time.time(); os.kill(p.pid, sig)
        try: p.wait(limit); print(f"{what}, {sig.name}: ended after {time.time()-t:.2f} s, code {p.returncode}")
        except subprocess.TimeoutExpired: print(f"{what}, {sig.name}: still running {limit} s later"); p.kill(); p.wait()
for sig in (signal.SIGTERM, signal.SIGHUP):
    run("idle after 1 + 1", ["1 + 1"], sig)
    run("a spinning cycle, then 1 + 1", [SPIN, "1 + 1"], sig)
    run("a spinning cycle alone", [SPIN], sig)
