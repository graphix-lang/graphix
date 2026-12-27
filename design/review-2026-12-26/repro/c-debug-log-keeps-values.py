#!/usr/bin/env python3
"""One debugger attach makes a program keep 256 cycles of every value it computes, for good.

Command: python3 c-debug-log-keeps-values.py
Expected: once the only session has left, holding no watch or break, the program goes back to
  the memory it ran in.
Observed: resident memory grows from about 150 MB to about 2.8 GB after the session that
  asked for one `info` has gone, and stays there; the run no session attached to stays at
  150 MB.
"""
import json, os, socket, subprocess, tempfile, time

G = os.environ.get("G", "/home/eric/tmp/review-2026-12-26/bin/graphix")
SRC = """let t = sys::time::timer(duration:0.05s, true);
let mut k = 0;
k <- t ~ k + 1;
let rows = array::init(50000, |i| {id: i, qty: i + k});
array::len(rows)
"""

def rss(sock):
    pids = subprocess.run(["pgrep", "-f", f"[-]-debug={sock}"], capture_output=True, text=True)
    most = 0
    for pid in pids.stdout.split():
        try:
            for l in open(f"/proc/{pid}/status"):
                if l.startswith("VmRSS"):
                    most = max(most, int(l.split()[1]) // 1024)
        except OSError:
            pass
    return most

for attach in (False, True):
    with tempfile.TemporaryDirectory() as d:
        sock, prog = f"{d}/s", f"{d}/p.gx"
        open(prog, "w").write(SRC)
        p = subprocess.Popen(
            ["timeout", "-s", "KILL", "70", G, "--no-cache", f"--debug={sock}", prog],
            stdout=subprocess.DEVNULL, stderr=subprocess.DEVNULL)
        try:
            while not os.path.exists(sock):
                time.sleep(0.05)
            time.sleep(5)
            print("attached once:" if attach else "never attached:", rss(sock), "MB", end="")
            if attach:
                s = socket.socket(socket.AF_UNIX)
                s.connect(sock)
                f = s.makefile("rb")
                f.readline()
                s.sendall(b'{"graphix_debug":1}\n{"id":1,"cmd":"info"}\n')
                f.readline()
                s.shutdown(socket.SHUT_RDWR)
                s.close()
            for _ in range(6):
                time.sleep(5)
                print(",", rss(sock), end="", flush=True)
            print()
        finally:
            subprocess.run(["pkill", "-KILL", "-f", f"[-]-debug={sock}"])
            p.wait()
