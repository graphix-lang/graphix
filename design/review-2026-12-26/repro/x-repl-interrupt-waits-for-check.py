#!/usr/bin/env python3
# Title: Ctrl-\ does not free a REPL while an input is being checked: it waits for the check to end
# Command: timeout -s KILL 100 python3 design/review-2026-12-26/repro/x-repl-interrupt-waits-for-check.py
# Expected: the reset is said soon after the SIGQUIT (book, shell.md: "whether something is running
#   or not, it stops the runtime"), as it is when a cycle spins.
# Observed (debug build): "interrupted: the session was reset" about 6 s after the SIGQUIT, once the
#   check of the 10-field state machine has ended by itself; with 12 fields it is past 60 s.
import os, signal, subprocess, sys, tempfile, threading, time
G = os.environ.get("GRAPHIX", "/home/eric/tmp/review-2026-12-26/bin/real/graphix")
N = int(sys.argv[1]) if len(sys.argv) > 1 else 10
fields = ", ".join(f"f{i}: null" for i in range(N))
arms = ", ".join(f"`F{i}(x) => {{st with f{i}: x}}" for i in range(N))
fires = "; ".join(f"key <- `F{i}({i})" for i in range(N))
SLOW = f"{{ let mut key = never(); let mut st = {{{fields}}}; st <- select key {{{arms}}}; {fires}; st }}"
SPIN = "{ let rec f = |v: i64| -> i64 select v { i64:-1 => i64:0, _ => f(v + i64:1) }; f(i64:0) }"
def run(what, line, limit):
    with tempfile.TemporaryDirectory() as cache:
        p = subprocess.Popen(["prlimit", "--as=17179869184", "setpriv", "--pdeathsig", "KILL", G, "--no-netidx", "--no-init"],
            stdin=subprocess.PIPE, stdout=subprocess.PIPE, stderr=subprocess.STDOUT, env={**os.environ, "XDG_CACHE_HOME": cache})
        reset = threading.Event()
        def read():
            for l in iter(p.stdout.readline, b""):
                if b"session was reset" in l: reset.set()
        threading.Thread(target=read, daemon=True).start()
        time.sleep(2); p.stdin.write(line.encode() + b"\n"); p.stdin.flush(); time.sleep(1)
        t = time.time(); os.kill(p.pid, signal.SIGQUIT)
        ok = reset.wait(limit)
        print(f"{what}: " + (f"reset said {time.time()-t:.2f} s after SIGQUIT" if ok else f"no reset {limit} s after SIGQUIT"))
        p.kill(); p.wait()
run("a spinning cycle", SPIN, 20)
run(f"the check of a {N}-field state machine", SLOW, 40)
